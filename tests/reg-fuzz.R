####  Regression Tests for bugs typically found via "fuzzing", e.g. OSS-Fuzz
####  -------------------------------------------------------
####  Strict tests, but only run from 'make check-all' ("once fixed should remain good")
###                                  ____________________
.pt <- proc.time()
tryCid <- function(expr) tryCatch(expr, error = identity)
assertErrV  <- function(...) tools::assertError  (..., verbose=TRUE)
assertWarnV <- function(...) tools::assertWarning(..., verbose=TRUE)
onWindows <- .Platform$OS.type == "windows"
onUnix    <- .Platform$OS.type == "unix"

### First dozen entries moved from ./tests-reg-tests-1e.R ----------------------

## malformed ALTREP serialized class metadata -- PR#19047
altrep <- rawToChar(serialize(1:3, NULL, ascii = TRUE))
marker <- "\n2\n13\n1\n13\n254\n"
pos <- gregexpr(marker, altrep, fixed = TRUE)[[1L]]
stopifnot(length(pos) == 1L, pos > 0L)
replacements <- c("\n2\n13\n1\n8357\n254\n",
                  "\n2\n14\n1\n13\n254\n",
                  "\n2\n13\n0\n254\n")
errs <- lapply(replacements, function(replacement) {
    serialized <- charToRaw(sub(marker, replacement, altrep, fixed = TRUE))
    tryCid(unserialize(serialized))
})
stopifnot(vapply(errs, inherits, NA, what = "error"),
          vapply(errs, function(e)
              grepl("invalid ALTREP serialized class", conditionMessage(e), fixed = TRUE),
              NA))
## an invalid type value indexed beyond Type2Table and seg.faulted


## x[i] <- v coercing and extending x with check.bounds on -- PR#19111
local({
    op <- options(check.bounds = TRUE)
    on.exit(options(op))
    x <- c(TRUE, FALSE)
    gctorture(TRUE)
    suppressWarnings(x[5] <- 1L)
    gctorture(FALSE)
    stopifnot(identical(x, c(1L, 0L, NA, NA, 1L)))
})
## gave garbage, an error or a segfault in R <= 4.6.2


## readLines() must free its line buffer on error, incl. after growth.
## Also exercise the cleanup under leak checkers.		-- PR#19208
local({
    tf <- tempfile()
    old <- options(warn = 2)
    for (mode in c("", "rt")) {
        ## A corrupt gzip stream fails while reading the first line.
        writeBin(as.raw(c(0x1f, 0x8b, 0x08, 0, 0, 0, 0, 0, 0, 3,
                          rep(0xaf, 40))), tf)
        con <- gzfile(tf, mode)
        stopifnot(inherits(tryCid(readLines(con)), "error"),
                  identical(isOpen(con), nzchar(mode)))
        close(con)
        ## Errors after growth, both during reading and after closing.
        line <- strrep("a", 8000)
        writeBin(c(charToRaw(line), as.raw(0), charToRaw("x\n")), tf)
        con <- file(tf, mode)
        stopifnot(inherits(tryCid(readLines(con)), "error"),
                  identical(isOpen(con), nzchar(mode)))
        close(con)
        writeChar(line, tf, eos = NULL)
        con <- file(tf, mode)
        stopifnot(inherits(tryCid(readLines(con)), "error"),
                  identical(isOpen(con), nzchar(mode)))
        close(con)
    }
    options(old)
    unlink(tf)
})
## leaked the buffer on errors in R <= 4.6.x


## grepRaw() with truncated TRE patterns -- PR#18995
for (p in c("[", "[[:alpha:", "[a-", "(", "(?", "(?#", "\\x", "\\x4", "\\x{4",
            "a{ 1i + 1d < ", "a{ 1i + 12"))
    tryCatch(grepRaw(p, "abc"), error = function(e) NULL)
## read past the end of the pattern in R <= 4.6.2 (visible under ASan)


## integer literals outside the int range -- PR#19050
stopifnot(identical(suppressWarnings(str2lang("4294967296L")), 4294967296),
          identical(suppressWarnings(str2lang("0x80000000L")), 2147483648),
          identical(str2lang("2147483647L"), 2147483647L))
## converted out-of-range doubles to int (undefined behaviour) in R <= 4.6.2


## gsub() when the first replacement is longer than the initial buffer:
## empty input, or a long match repeated by back-references	-- PR#19273
local({
    r <- strrep("b", 2000)
    for(perl in c(FALSE, TRUE))
        stopifnot(identical(gsub("", r, "", perl = perl), r),
                  identical(gsub("(.*)", "\\1\\1\\1", strrep("a", 4000),
                                 perl = perl), strrep("a", 12000)))
    w <- strrep("\u00e9", 2000)
    stopifnot(identical(gsub("", w, ""), w))
})
## overflowed a heap buffer, typically aborting, in R <= 4.6.2
proc.time() - .pt; .pt <- proc.time()


## corrupt .Random.seed must not be used as is -- PR#19276
rk <- RNGkind()
msgs <- character()
saveW <- function(w) { msgs <<- c(msgs, conditionMessage(w))
		       invokeRestart("muffleWarning") }
set.seed(1); s <- .Random.seed
.Random.seed <- integer(0)
withCallingHandlers(runif(1), warning = saveW)
stopifnot(length(.Random.seed) == 626L)
s[2] <- -1000000000L # Mersenne-Twister position before the state array
.Random.seed <- s
stopifnot(runif(1) >= 0, .Random.seed[2] > 0L)
s[1] <- 10303L # user-supplied normal generator, none loaded
.Random.seed <- s
withCallingHandlers(rnorm(1), warning = saveW)
stopifnot(.Random.seed[1] %% 10000L %/% 100L != 3L)
stopifnot(length(msgs) == 2L,
          grepl("length 0",         msgs[1]),
          grepl("normal generator", msgs[2]))
RNGkind("L'Ecuyer-CMRG"); set.seed(1); s <- .Random.seed
s[5:7] <- 0L # second component all zero: the generator degenerates
.Random.seed <- s
runif(1)
stopifnot(any(.Random.seed[5:7] != 0L))
do.call(RNGkind, as.list(rk)) # revert
## read before the state array, called a NULL function pointer, and kept
## a degenerate L'Ecuyer-CMRG state in R <= 4.6.2


## rasterImage() with zero-length 'angle' or 'interpolate' -- PR#19284
local({
    r <- as.raster(matrix(0, 1, 1))
    pdf(NULL); on.exit(dev.off())
    plot.new()
    lisE <- list(tryCid(rasterImage(r, 0, 0, 1, 1, interpolate = NULL)),
                 tryCid(rasterImage(r, 0, 0, 1, 1, interpolate = logical())),
                 tryCid(rasterImage(r, 0, 0, 1, 1, angle = NULL)),
                 tryCid(rasterImage(r, 0, 0, 1, 1, angle = numeric())))
    stopifnot(vapply(lisE, inherits, NA, what = "error"))
    stopifnot(identical(
        vapply(lisE, conditionMessage, ""),
        sprintf(gettext("invalid '%s' argument", domain="graphics"),
                rep(c('interpolate', 'angle'), each=2))))
})
## divided by zero (SIGFPE on x86_64), or read out of bounds, in R <= 4.6.2


## deparse() of a negative constant as the left operand of ^, [, [[ or $ -- PR#19278
x <- -2
e <- bquote(.(x)^2)
stopifnot(identical(deparse(e), "(-2)^2"),
          identical(eval(parse(text = deparse(e))[[1]]), eval(e)),
          identical(deparse(call("^", -2L, 2)), "(-2L)^2"),
          identical(deparse(call("[", -1, 1)), "(-1)[1]"),
          ## unchanged: no parens where none are needed
          identical(deparse(call("^", 2, -2)), "2^-2"),
          identical(deparse(call("*", -1, 2)), "-1 * 2"),
          identical(deparse(call("-", -1)), "--1"),
          identical(deparse(call(":", -1, 2)), "-1:2"),
          identical(deparse(call("^", NA_integer_, 2)), "NA_integer_^2"),
          identical(deparse(call("^", NA_real_, 2)), "NA_real_^2"))
## gave "-2^2", which re-parses as -(2^2), in R <= 4.6.2


## format(<POSIXlt>, usetz = TRUE) appended the zone past the output buffer -- PR#19291
x <- as.POSIXlt("2024-01-15 12:30:00", tz = "Europe/London")
f44 <- strrep("a", 2044)
stopifnot(identical(nchar(format(x, f44, usetz = TRUE)), 2048L))
tools::assertError(format(x, paste0(f44, "a"), usetz = TRUE))
y <- as.POSIXlt("2024-01-15 12:30:00", tz = "UTC")
y$zone <- strrep("Z", 5000)
tools::assertError(format(y, "%Y", usetz = TRUE))
## overflowed a stack buffer, typically aborting, in R <= 4.6.2


## runmed(*, na.action = "na.omit") when the first NA is not x[1] -- PR#19300
x <- c(1, 5, 2, NA, 8, 3, 9)
for(i in 1:11)
  for(alg in c("Stuetzle", "Turlach"))
    stopifnot(exprs = {
        identical(c(runmed(x, 3, endrule = "keep", algorithm = alg, na.action = "na.omit")),
                  c(1, 2, 5, NA, 3, 8, 9))
        identical(c(runmed(c(1, 2, NA, 4), 1, algorithm = alg, na.action = "na.omit")),
                  c(1, 2, NA, 4))
    })
## used an uninitialized value in place of the one before the first NA, in R <= 4.6.2


## plotmath number atoms: the string from asChar() was not protected -- PR#19310
local({
    op <- options(scipen = 999) # 1e300 gets 301 digits, a separately malloc'ed CHARSXP
    pdf(NULL); on.exit({ dev.off(); options(op) })
    x <- as.expression(rep(1e300, 200))
    gctorture(TRUE)
    w <- strwidth(x, "inches")
    gctorture(FALSE)
    stopifnot(length(w) == 200L, w > 0, w == w[1])
})
## read freed memory (visible under ASan or valgrind) in R <= 4.6.2

## memDecompress(<empty>, "gzip") must not read the gzip magic number -- PR#19332
## of a zero-length vector; it gives an error, as for other non-gzip input
local({
    E <- tryCid(memDecompress(raw(0), "gzip"))
    ## a zero-length ALTREP raw vector has a data pointer that cannot be read
    E2 <- tryCid(memDecompress(.Internal(wrap_meta(raw(0), 0L, 0L)), "gzip"))
    stopifnot(inherits(E, "error"), inherits(E2, "error"),
              identical(memDecompress(memCompress(raw(0), "gzip"), "gzip"),
                        raw(0)))
})
## segfaulted for the ALTREP vector, and for raw(0) when zero-length
## vectors are checked (e.g. under ASan at -O0), in R <= 4.6.2



## parse_Rd() with a user macro whose expansion ends by calling itself -- PR#19348
for (txt in c("\\newcommand{\\foo}{\\foo}\\foo", "\\newcommand{\\foo}{x\\foo}\\foo",
              "\\newcommand{\\foo}{\\bar}\\newcommand{\\bar}{\\foo}\\foo"))
    assertErrV(tools::parse_Rd(textConnection(txt), fragment = TRUE))
## never returned in R <= 4.6.2


## gregexpr() with strings that cannot be converted to wide characters -- PR#19301
local({
    n <- 30000 # 2n exceeds the default protect stack size
    x <- c(rep(rawToChar(as.raw(0xff)), n), intToUtf8(252))
    ## invalid UTF-8 fails conversion in any locale; the native "\xff"
    ## converts to U+007F in the C locale on Windows
    Encoding(x) <- "UTF-8"
    r <- suppressWarnings(gregexpr(".", x))
    stopifnot(identical(vapply(r, `[`, 0L, 1L), c(rep(-1L, n), 1L)))
})
## leaked two protect stack entries per such string, so this gave
## "protection stack overflow", in R <= 4.6.2

## readChar() on a raw vector holding 6-byte UTF-8 lead bytes
if (l10n_info()[["UTF-8"]]) {
    s <- readChar(as.raw(rep(0xff, 6 * 64)), 64L)
    invisible(gc())
    stopifnot(identical(nchar(s, "bytes"), 384L))
}
## wrote past its buffer where MB_CUR_MAX is 4 (macOS), seg.faulting, in R <= 4.6.2


## toupper() of UTF-8 with overlong forms, of NUL and of a surrogate
local({
    overlong <- list(c(0xc0, 0x80), c(0xe0, 0x80, 0x80),
                     c(0xf0, 0x8d, 0xbf, 0xb0), c(0xf8, 0x80, 0x8d, 0xbf, 0xb0))
    for (b in overlong) {
        x <- rawToChar(as.raw(c(0x61, b, 0x62)))
        Encoding(x) <- "UTF-8"
        assertErrV(toupper(x))
    }
})
## truncated the string at NUL, or returned an invalid surrogate (warning
## twice per surrogate on Linux), in R <= 4.6.2


## gc() accounting after releasing a long string that carries a hash value -- PR#19195
local({
    used <- function() gc()["Vcells", "used"]
    v0 <- used()
    errs <- lapply(1:8, function(i)
        tryCid(as.name(paste0(strrep("a", 20000), i))))
    stopifnot(vapply(errs, inherits, NA, what = "error"),
              abs(used() - v0) < 1e6)
})
## each rejected name was released as if its length were its hash value, so
## 'used' wrapped around and the vector heap limit stopped applying, in R <= 4.6.2



## 'next' as a call argument in a byte-compiled while()/repeat loop jumps back
## by longjmp, which skipped every check for interrupts and time limits
local({
    f <- compiler::cmpfun(function() {
        i <- 0L
        while((i <- i + 1L) <= 1e8L) invisible(next)
    })
    setTimeLimit(elapsed = 0.5, transient = TRUE)
    E <- tryCid(f())
    stopifnot(inherits(E, "error"),
              identical(conditionMessage(E),
                        gettext("reached elapsed time limit", domain="R")))
})
## ran all 1e8 iterations without checking in R <= 4.6.2


## parse_Rd() with an unterminated \Sexpr{}, [option] or second verbatim argument -- PR#19346
for (txt in c("\\Sexpr{x", "\\name{x}\n\\Sexpr{", "\\Sexpr[results=rd]{1 +",
              "\\Sexpr[results=rd", "\\link[pkg", "\\eqn{a}{b", "\\figure{a}{b",
              "\\name{x}\n\\description{Uses \\link[stats{lm} internally.}\n\\value{y}"))
    assertWarnV(tools::parse_Rd(textConnection(txt),
                                fragment = !startsWith(txt, "\\name")))
## never returned (some cases using unbounded memory) in R <= 4.6.2


## parse_Rd() with a backslash before a non-letter in an [option] -- PR#19346
for (txt in c("\\link[=foo\\_bar]{x}", "\\link[a\\1]{x}"))
    stopifnot(identical(paste(as.character(tools::parse_Rd(textConnection(txt),
                                                           fragment = TRUE)),
                              collapse = ""),
                        paste0(txt, "\n")))
## never returned in R <= 4.6.2


## invalid encodings in serialized data
wide <- if (.Platform$OS.type == "windows") "UTF-16LE" else
    paste0("UCS-4", if (.Platform$endian == "little") "LE" else "BE")
bad <- c(charToRaw(sprintf("A\n3\n6\n8\n%d\n%s16\n1\n9\n1\n",
			   nchar(wide), wide)), as.raw(0xff))
out <- suppressWarnings(unserialize(bad))
stopifnot(identical(charToRaw(out), as.raw(0xff)))
## error for bad ones
bad <- c(charToRaw("A\n3\n6\n8\n14\nUTF-8"), as.raw(0),
	 charToRaw("padding!254\n"))
assertErrV(unserialize(bad))
con <- rawConnection(bad)
assertErrV(infoRDS(con))
close(con)


## malformed serialized state of the base ALTREP classes
hdrlen <- length(serialize(NULL, NULL)) - 4L
item <- function(x) serialize(x, NULL)[-seq_len(hdrlen)]
altrepStream <- function(cls, type, state)
    c(serialize(NULL, NULL)[seq_len(hdrlen)],
      as.raw(c(0, 0, 0, 238)), # ALTREP_SXP
      item(pairlist(as.name(cls), as.name("base"), type)),
      item(state), item(NULL))
states <- list(wrap_integer = 1:5, wrap_integer = c(2L, 7L, 9L),
               wrap_integer = pairlist(1:3, 1L),
               deferred_string = 1:3, deferred_string = pairlist(1.5),
               mmap_integer = 1:3, mmap_integer = pairlist("x", 1, 13L))
types <- c(wrap_integer = 13L, deferred_string = 16L, mmap_integer = 13L)
errs <- Map(function(cls, state)
                tryCid(unserialize(altrepStream(cls, types[[cls]], state))),
            names(states), states)
stopifnot(vapply(errs, function(e) inherits(e, "error") &&
                 grepl("serialized state", conditionMessage(e)), NA))
x <- .Internal(wrap_meta(c(1L, 5L, 9L), 1L, 1L))
stopifnot(identical(unserialize(serialize(x, NULL)), x))
## built garbage objects or seg.faulted in R <= 4.6.2


## duplicated(), unique() and anyDuplicated() with marked encodings
## translated a long latin1 string repeatedly          -- PR#19329
setEnc <- `Encoding<-`
l1 <- setEnc("fa\xE7ile", "latin1") # short
u1 <- enc2utf8(l1)
long <- setEnc(strrep("\xE9", 5000), "latin1")
x <- c(long, rep(c("", "a", "b", l1), 500), u1, enc2utf8(long))
stopifnot(exprs = { # all these were true "forever":
    identical(unique(x), c(long, "", "a", "b", l1))
    identical(which(!duplicated(x)), 1:5)
    identical(which(!duplicated(x, fromLast = TRUE)), c(1998:2000, 2002:2003))
    identical(anyDuplicated(x), 6L)
    identical(anyDuplicated(x, fromLast = TRUE), 2001L)
    identical(duplicated(c(l1, u1, "a", "a"), incomparables = l1),
              c(FALSE, FALSE, FALSE, TRUE))
    identical(anyDuplicated(c(l1, "a", u1, "a"), incomparables = l1), 4L)
})
### Timing from `unique-latin1-translate-repro.R` (PR attachment 4082) --
## 1. A long latin1 string among many short ASCII strings.
p <- 200171L; n <- 2000L
long <- setEnc(paste0("\xE9", strrep("a", p-3), "#v"), "latin1")
short <- c("", vapply(32:126, function(i) rawToChar(as.raw(i)), ""))
n1 <- length(x <- c(long, rep(short, length.out = n)))
system.time(u <- unique(x)) # ~ 2 ms *after* patch; was ~ 1.3 sec
## 2. Strings that differ only in their first character all hash alike
rawtail <- rep(as.raw(0xe9), n)
lat <- vapply(c(letters, LETTERS),
              \(ch) rawToChar(c(charToRaw(ch), rawtail)), "", USE.NAMES = FALSE)
Encoding(lat) <- "latin1"
y <- rep(c(lat[1:26], enc2utf8(lat[27:52])), 200)
system.time(v <- unique(y)) # ~ 65 ms; was ~ 0.9 sec
stopifnot(length(u) == 97L, identical(nchar(u), c(p, 0:1, rep(1L, 94))),
          identical(nchar(v), rep(n1, 52)),
          identical(unique(substring(v, 2L,n1)),
                    setEnc(strrep("\xe9", n), "latin1")))
## times were around 1 sec each, in R <= 4.6.2


## gray() with zero-length alpha, as rgb(), hsv() and hcl() -- PR#19350
stopifnot(identical(grey(0.5, numeric()), character()),
          identical(grey(rep(0.5, 1e6), alpha = logical()), character()),
          identical(grey(0.5, numeric()), rgb(0.5, 0.5, 0.5, numeric())),
          identical(grey(c(0, 1), 0.5), c("#00000080", "#FFFFFF80")))
## read past the empty alpha vector and seg.faulted in R <= 4.6.2


## ppr() with a zero-length, negative or too large 'nterms' -- PR#19341
local({
    msg1 <- gettext("'nterms' must be a positive integer", domain = "R-stats")
    msg2 <- gettext("'max.terms' must be at least 'nterms'", domain = "R-stats")
    for(nt in list(NULL, integer(0), -1e6)) {
        E <- tryCid(ppr(dist ~ speed, data = cars, nterms = nt, max.terms = 2))
        stopifnot(inherits(E, "error"), identical(conditionMessage(E), msg1))
    }
    E <- tryCid(ppr(dist ~ speed, data = cars, nterms = 3, max.terms = 2))
    stopifnot(inherits(E, "error"), identical(conditionMessage(E), msg2))
    fit <- ppr(dist ~ speed, data = cars, nterms = 1, max.terms = 2)
    stopifnot(fit$mu == 1, fit$ml == 2) # valid input unchanged
})
## Fortran read an empty 'nterms' as a scalar, and a negative one made it prune
## terms past zero: both segfaulted; 'nterms > max.terms' gave a garbage fit;
## in R <= 4.6.2


## unserialize() of an attribute list with a non-symbol tag -- PR#19354
s <- serialize(structure(1:4, dim = c(2L, 2L)), NULL, xdr = TRUE)
tag <- c(as.raw(c(0,0,0,1, 0,4,0,9, 0,0,0,3)), charToRaw("dim"))
i <- grepRaw(tag, s, fixed = TRUE)
stopifnot(length(i) == 1L)
for (newtag in list(as.raw(c(0,0,0,0xfe)),            # NULL
                    as.raw(c(0,0,0,0x0d, 0,0,0,1, 0,0,0,7)))) # 7L
    assertErrV(unserialize(c(s[seq_len(i - 1L)], newtag, s[-seq_len(i + 14L)])))
s[i + 3L] <- as.raw(0xfe) # SYMSXP -> NILSXP, "dim" read as the value
assertErrV(unserialize(s))
## returned an object whose attributes() crashed R in R <= 4.6.2


## unserialize() of a 'dim' inconsistent with the length -- PR#19354
s <- serialize(structure(1:4, dim = c(2L, 2L)), NULL, xdr = TRUE)
i <- grepRaw(as.raw(c(0,0,0,0x0d, 0,0,0,2, 0,0,0,2, 0,0,0,2)), s, fixed = TRUE)
stopifnot(length(i) == 1L)
for (d in list(c(3L, 2L), c(NA, 2L), c(-2L, -2L))) {
    s[i + 8:15] <- writeBin(d, raw(), endian = "big")
    assertErrV(unserialize(s))
}
## gave a matrix whose print() crashed R in R <= 4.6.2


## unserialize() of a '...' list not ending in NULL -- PR#19354
s <- serialize(1:10, NULL) # an ALTREP: (info, state, attributes)
i <- grepRaw(as.raw(c(0,0,0,0xee)), s, fixed = TRUE)[1L]
s[i + 3L] <- as.raw(0x11) # ALTREP_SXP -> DOTSXP with CDR the state
assertErrV(unserialize(s))
stopifnot(identical(unserialize(serialize(quote(f(x, y = 2)), NULL)),
                    quote(f(x, y = 2))))
x <- .Internal(wrap_meta(c(1L, 5L, 9L), 1L, TRUE)) # state is a dotted pair
stopifnot(identical(unserialize(serialize(x, NULL)), x))
## returned a dotted pair whose names() crashed R in R <= 4.6.2


## byte-compiled complex assignment to a missing argument -- PR#19358
local({
    `set<-` <- function(x, value) c(x, value)
    f <- compiler::cmpfun(function(x) { set(x) <- 1; x })
    g <- compiler::cmpfun(function(x) { x[1] <- 1; x })
    stopifnot(inherits(tryCid(f()), "missingArgError"),
              inherits(tryCid(g()), "missingArgError"),
              identical(f(0), c(0, 1)), identical(g(0), 1))
})
## passed the empty symbol to the replacement function in R <= 4.6.2


## kmeans() with a 'trace' not of length one, which the Hartigan-Wong code
## reads and writes as a scalar; the other algorithms do not use 'trace'
local({
    x <- c(1, 2, 10, 11); cen <- c(1, 10)
    lisE <- lapply(list(NULL, logical(), c(FALSE, FALSE)),
                   function(tr) tryCid(kmeans(x, cen, trace = tr)))
    stopifnot(vapply(lisE, inherits, NA, what = "error"))
    stopifnot(identical(
        vapply(lisE, conditionMessage, ""),
        rep(sprintf(gettext("invalid value of %s", domain = "R-stats"), "'trace'"), 3)))
    stopifnot(identical(kmeans(x, cen, algorithm = "Lloyd", trace = NULL)$size,
                        c(2L, 2L)))
})
## segfaulted in R <= 4.6.2 builds not inlining DATAPTR(), otherwise gave a misleading error


## parse_Rd() reporting a syntax error at a long token
local({
    txt <- c("\\name{x}",
             paste0("\\description{\\link[{x}", strrep("a", 300L), "]{y}}"))
    assertWarnV(tools::parse_Rd(textConnection(txt)))
})
## overflowed a stack buffer, typically crashing R, in R <= 4.6.2


## unserialize() of a corrupt compact integer sequence state -- PR#19354
s <- serialize(1:10, NULL, xdr = TRUE)
i <- grepRaw(as.raw(c(0,0,0,0x0e, 0,0,0,3, 0x40,0x24)), s, fixed = TRUE)
stopifnot(length(i) == 1L)
setState <- function(st) # replace the REALSXP state c(10, 1, 1)
    c(s[seq_len(i + 3L)], writeBin(length(st), raw(), endian = "big"),
      writeBin(as.double(st), raw(), endian = "big"), s[-seq_len(i + 31L)])
stopifnot(identical(unserialize(setState(c(10, 1, 1))), 1:10),
          identical(unserialize(setState(c(5, 3, -1))), 3:-1))
for (st in list(c(-10, 1, 1), 10, c(10, 1), c(10, 1, 2), c(NaN, 1, 1),
                c(5, NA, 1), c(1e300, 1, 1), c(10, .Machine$integer.max, 1)))
    assertErrV(unserialize(setState(st)))
## gave negative lengths, integer overflow or out-of-bounds reads in R <= 4.6.2


## return() in a top-level loop compiled by the JIT -- PR#19359
local({
    oJIT <- compiler::enableJIT(3)
    on.exit(compiler::enableJIT(oJIT))
    r <- eval(quote({ for (i in 1:3) if (i == 2) return("x"); "fell through" }),
              globalenv())
    stopifnot(identical(r, "x"))
})
## acted like break (giving "fell through") in R <= 4.6.2


## parse_Rd() must free a grown token buffer when lexing the token fails
local({
    txt <- paste0("\\", strrep("a", 10001L))
    for (fragment in c(FALSE, TRUE))
        assertErrV(tools::parse_Rd(textConnection(txt), fragment = fragment))
    long <- strrep("a", 5000L)
    rd <- tools::parse_Rd(textConnection(c(
        "\\name{x}", paste0("\\alias{", long, "}"), paste0("\\title{", long, "}"),
        paste0("\\examples{", long, "}"), paste0("% ", long))))
    tags <- vapply(rd, attr, "", "Rd_tag")
    stopifnot(identical(unlist(rd[tags == "\\alias"]), long),
              identical(unlist(rd[tags == "\\title"]), long),
              identical(unlist(rd[tags == "\\examples"]), long),
              identical(unlist(rd[tags == "COMMENT"]), paste("%", long)))
})
## leaked the token buffer in R <= 4.6.2 (visible under LSan)


## TRE: nested bounded repetitions multiply when expanded
r <- tryCid(suppressWarnings(grepl("(?:a{2,101,})(?:a{2,101,}){100}{100}", "aaaa")))
stopifnot(inherits(r, "error"),
          ## the limit leaves room for the longest case-insensitive pattern
          !grepl(strrep("a", 65536L), "b", ignore.case = TRUE))
## allocated ~8.5 GB to compile the 36-byte pattern in R <= 4.6.2


## TRE: repetition counts above RE_DUP_MAX (255) are rejected -- PR#19331
x <- strrep("a", 300)
stopifnot(grepl("a{255,}", x), grepl("a{128,}a{128,}", x),
          grepl("a{256,}", x, perl = TRUE),
          inherits(tryCid(suppressWarnings(grepl("a{256,}", x))), "error"),
          inherits(tryCid(suppressWarnings(grepl("a{0,256}", x))), "error"))
## a{256,} was accepted in R <= 4.6.2, which checked only the maximum

## terms() of a term starting with the empty symbol -- PR#19362
tt <- terms(eval(call("~", call(":", quote(expr = ), quote(b)))))
stopifnot(identical(attr(tt, "term.labels"), ":b"))
## wrote one byte past the label buffer in R <= 4.6.2 (visible under ASan)


## model.matrix() of a factor with codes that its contrast matrix has no row for
local({
    o <- factor(c(1, 2, 3, 1, 2, 3), ordered = TRUE)
    g <- factor(rep(c("u", "v"), 3))
    h <- suppressWarnings(o * g) # codes up to 6, three levels
    z <- structure(0:2, levels = c("a", "b"), class = "factor")
    f <- factor(c("a", "b", "c"))
    attr(f, "contrasts") <- matrix(c(0, 1), 2L)
    x <- c(1, 2, 3)
    errs <- list(tryCid(model.matrix(~ h)), tryCid(model.matrix(~ z)),
                 tryCid(model.matrix(~ f)), tryCid(model.matrix(~ x:z)))
    stopifnot(vapply(errs, inherits, NA, what = "error"),
              grepl("codes outside the rows of its contrast matrix",
                    vapply(errs, conditionMessage, ""), fixed = TRUE))
    ## a factor array with three rows and no codes
    s <- structure(integer(), dim = c(3L, 1L, 0L), levels = c("a", "b"),
                   class = "factor")
    err <- tryCid(model.matrix(~ s, model.frame(~ s, na.action = na.pass)))
    stopifnot(inherits(err, "error"),
              grepl("fewer elements than rows", conditionMessage(err),
                    fixed = TRUE))
    ## unchanged: NA codes, and contrasts with a row for every code
    f[2L] <- NA
    attr(f, "contrasts") <- matrix(c(0, 1, 2), 3L)
    mm <- model.matrix(~ f, model.frame(~ f, na.action = na.pass))
    stopifnot(identical(unname(mm[, 2L]), c(0, NA, 2)))
    ## unchanged: a logical response in an interaction, which is not
    ## converted to a factor
    d <- data.frame(y = c(TRUE, FALSE, TRUE, NA), x = c(1, 2, 3, 4))
    mm <- model.matrix(y ~ y:x, model.frame(y ~ y:x, d, na.action = na.pass))
    stopifnot(identical(unname(mm[, -1L]),
                        cbind(c(0, 2, 0, NA), c(1, 0, 3, NA))))
    ## unchanged: without contrast columns, no code is read
    attr(s, "contrasts") <- matrix(0, 2L, 0L)
    mm <- suppressWarnings(
        model.matrix(~ s, model.frame(~ s, na.action = na.pass)))
    stopifnot(identical(dim(mm), c(3L, 1L)))
})
## read past the end of the contrast matrix or of the codes, or crashed,
## in R <= 4.6.2


## deparse() of a `=` call in list(), expression() or quote() -- PR#19352
local({
    eq <- quote(`=`(a, 1))
    stopifnot(exprs = {
        identical(deparse(list(eq)), "list((a = 1))")
        identical(deparse(list(x = eq)), "list(x = (a = 1))")
        identical(deparse(as.expression(eq)), "expression((a = 1))")
        identical(deparse(eq, control = "all"), "quote((a = 1))")
        identical(deparse(list(eq), control = "all"), "list(quote((a = 1)))")
        ## unchanged:
        identical(deparse(eq), "a = 1")
        identical(deparse(list(quote(a <- 1)), control = "all"),
                  "list(quote(a <- 1))")
    })
    e <- eval(parse(text = deparse(parse(text = "x = 1"))))
    l <- eval(parse(text = deparse(list(eq), control = "all")))
    stopifnot(is.null(names(e)), is.call(e[[1]]),
              identical(l[[1]][[2]], eq))
})
## gave "list(a = 1)" (a name), "quote(a = 1)" (an error) or "list(x = a = 1)"
## (a parse error) in R <= 4.6.2


## mvfft() of a 1-d array is the transform of its single column -- PR#19374
local({
    z <- c(1, 4, 2, 8, 5, 7)
    m <- tapply(z, gl(3, 2, labels = c("a", "b", "c")), sum) # 1-d array
    fm <- mvfft(m)
    stopifnot(identical(mvfft(array(z)), array(fft(z))),
              identical(c(fm), fft(c(m))),
              identical(attributes(fm), attributes(m)),
              identical(c(mvfft(m, inverse = TRUE)), fft(c(m), inverse = TRUE)),
              ## unchanged:
              identical(mvfft(cbind(z, 2*z)), cbind(z = fft(z), fft(2*z))))
})
## returned the input untransformed or wrote past the end of the result,
## reading the number of columns from beyond a length-1 dim, in R <= 4.6.2


## [[<- on a call or pairlist with no subscript -- PR#19396
local({
    x <- quote(f(a, b))
    stopifnot(inherits(tryCid(`[[<-`(x, value = 0)), "MissingSubscriptError"),
              inherits(tryCid(x[[]] <- NULL), "MissingSubscriptError"),
              identical(x, quote(f(a, b))))
})
## read an uninitialized index, then failed or silently replaced an element,
## and x[[]] <- NULL deleted all elements, in R <= 4.6.2


## chol2inv() of a zero-length double vector -- PR#19372
local({
    msg <- sprintf(gettext("'size' cannot exceed nrow(x) = %d", domain = "R"), 0L)
    for(d in c(FALSE, TRUE)) {
        E <- tryCid(chol2inv(numeric(0), diag.only = d))
        stopifnot(inherits(E, "error"), identical(conditionMessage(E), msg))
    }
    stopifnot(identical(chol2inv(2), matrix(0.25)),
              identical(chol2inv(2, diag.only = TRUE), 0.25))
})
## read the first element of the empty vector, giving Inf or a segfault, in R <= 4.6.2


## non-central qt() for p below pnorm(-ncp), where the computed pt() jumps at 0
local({
    q <- suppressWarnings(c(qt(1e-20, df = 1000, ncp = 9),
                            qt(1e-20, df = 1e-20, ncp = 9),
                            qt(-1e-270, df = 1e-300, ncp = 18,
                               lower.tail = FALSE, log.p = TRUE)))
    stopifnot(is.finite(q), q <= 0)
})
## halved its search interval onto 0 forever, never returning, in R <= 4.6.2


## parse_Rd(permissive = TRUE) with unknown macros that take arguments
local({
    permRd <- function(txt) {
        con <- textConnection(txt)
        on.exit(close(con))
        tools::parse_Rd(con, fragment = TRUE, permissive = TRUE)
    }
    txt <- paste("\\foo{}\\bar{x}", "\\baz{a \\emph{b}}{c}", "\\foo{\\bar{a}}{b}",
                 "\\link[stats]{\\foo{\\bar{x}}}")
    rd <- permRd(txt)
    tags <- sapply(rd, attr, "Rd_tag")
    stopifnot(exprs = {
        tags %in% c("TEXT", "\\emph", "\\link")
        sapply(rd[[which(tags == "\\link")]], attr, "Rd_tag") == "TEXT"
        identical(paste(as.character(rd), collapse = ""), paste0(txt, "\n"))
        !is.null(attr(rd, "macros"))
    })
    print(system.time(rd <- permRd(strrep("\\foo{bar} ", 2000)))) # 3 s in R <= 4.6.2
    stopifnot(length(rd) == 10000)
})
## \bar stayed "UNKNOWN", {c} and {b} stayed "LIST"s, the option of \link and
## the "macros" attribute were dropped, and the time was quadratic in the
## number of macros and in their nesting depth, in R <= 4.6.2


## parseLatex() of a list that starts with a bracket
local({
    txt <- strrep("{[a]}$]b$", 10)
    p <- tools::parseLatex(txt)
    for (step in 8:16) {
        gctorture2(step)
        p <- tools::parseLatex(txt)
        gctorture2(0)
        stopifnot(identical(tools::deparseLatex(p), txt))
    }
})
## the bracket was not protected while its list was allocated, so another
## string could take its place, in R <= 4.6.2


## non-central qchisq() with a subnormal quantile
local({
    q <- c(qchisq(1e-157, df = 1, ncp = 0),
           qchisq(1e-80, df = 0.5, ncp = 0),
           qchisq(1e-312, df = 2, ncp = 0),
           qchisq(0.5, df = 0.0019, ncp = 0, lower.tail = FALSE))
    stopifnot(is.finite(q), q > 0, q < 1e-307)
})
## halved its search interval down to two neighbouring subnormals and went on
## forever, never returning, in R <= 4.6.2


## par("lty") for a line type given as hex digits
local({
    pdf(NULL); on.exit(dev.off())
    for (lty in c("84B7", "12", "1234", "123456", "12345678")) {
        par(lty = lty)
        stopifnot(identical(par("lty"), lty))
    }
})
## the string was not terminated, so it could end in other bytes of the stack,
## in R <= 4.6.2


## asS4() of NULL, a symbol or a primitive function -- PR#19418
local({
    sym <- as.name("reg.fuzz.asS4")
    for (x in list(NULL, sym, sum, quote, `if`))
        stopifnot(identical(asS4(x), x), !isS4(x))
})
## set the flag on the object itself, which the whole session shares, so that
## e.g. deparse(NULL) changed and rbind(1, NULL) overflowed, in R <= 4.6.2


## TRE: approximate matching parameters on a bounded repetition
x <- c("aaaa", "aaa", "aa", "aaaaa", "aaaaaa", "aXaa", "aXXa")
stopifnot(exprs = {
    identical(regmatches("xabaXcx", regexpr("(ab){2~1}c", "xabaXcx")), "abaXc")
    identical(grepl("(ab){2~1}c", c("ababc", "abXbc", "aXXbc", "abc")),
              c(TRUE, TRUE, FALSE, FALSE))
    ## the parameters apply to the expansion as a whole
    identical(grepl("^(aa){2~1}$", x), grepl("^a{4~1}$", x))
    grepl("a{2~1}{2~1}", "aaaa")
    identical(grepl("^a{2+14}{2+4}$", c("aaaa", "aaa")), c(TRUE, FALSE))
})
## failed an assertion while compiling in R-devel, and could crash R <= 4.6.2


## TRE: more approximate bounds than the matcher keeps costs for
stopifnot(grepl("a{~1}b{~1}c{~1}", "xbc"))
for (p in c("a{~1}b{~1}c{~1}d{~1}", "{~}?{~}?{~}?{~}?{~}?D")) {
    r <- tryCid(suppressWarnings(grepl(p, "abcd")))
    stopifnot(inherits(r, "error"),
              grepl(p, conditionMessage(r), fixed = TRUE),
              !grepl("tre-match-approx.c", conditionMessage(r), fixed = TRUE))
}
## failed an assertion while matching in R <= 4.6.2; upstream TRE wrote past
## its cost table


## TRE: one state reaching many by deletion fills the approximate matcher's
## delete-handling deque
p <- paste0("x(", paste(rep("a", 300), collapse = "|"), ")b")
stopifnot(identical(agrepl(p, c("ab", "zab", "zzz"), max.distance = 2, fixed = FALSE),
                    c(TRUE, TRUE, FALSE)))
## failed an assertion in R <= 4.6.2


## TRE: back references in a multibyte locale -- PR#19383
local({
    old <- Sys.getlocale("LC_CTYPE")
    on.exit(Sys.setlocale("LC_CTYPE", old))
    for (lc in c("en_US.UTF-8", "C.UTF-8", "UTF-8"))
        if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", lc)))) break
    if (l10n_info()[["UTF-8"]]) {
        td <- tempfile("reg-fuzz-")
        dir.create(td)
        file.create(file.path(td, c("ab", "abb")))
        x <- c("a", "xaaaaay")
        stopifnot(exprs = {
            !agrepl("(.)\\1{3,}", "a", max.distance = 0, fixed = FALSE)
            identical(agrepl("(.)\\1", c("ab", "abb"), max.distance = 0, fixed = FALSE),
                      c(FALSE, TRUE))
            identical(regmatches(x, aregexec("(.)\\1{3,}", x, max.distance = 0)),
                      list(character(), c("aaaaa", "a")))
            identical(list.files(td, pattern = "(.)\\1"), "abb")
            identical(list.files(td, pattern = "(.)\\1+"), "abb")
        })
        unlink(td, recursive = TRUE)
    }
})
## ASCII input is matched as multibyte there: the first agrepl() and the last
## list.files() never returned, and "(.)\\1" matched "ab", in R <= 4.6.2


## trimws() and read.dcf(all = TRUE) of a long run of blanks inside a string
local({
    x <- paste0("a", strrep(" ", 30000L), "b")
    print(system.time(r <- trimws(paste0(" ", x, "\n")))) # 4 s in R <= 4.6.2
    tf <- tempfile("reg-fuzz-")
    on.exit(unlink(tf))
    writeLines(paste("A:", x, ""), tf)
    print(system.time(d <- read.dcf(tf, all = TRUE)))
    stopifnot(identical(r, x), identical(d$A, x))
})
## took time quadratic in the length of the run in R <= 4.6.2


## deparseLatex() and latexToUtf8() of many items
local({
    x <- strrep("\\'{e} ", 10000L)
    p <- tools::parseLatex(x)
    print(system.time({ # 4 s in R <= 4.6.2
        d <- tools::deparseLatex(p)
        u <- tools::latexToUtf8(p)
    }))
    stopifnot(identical(d, x),
              identical(tools::deparseLatex(u), strrep("\u00e9 ", 10000L)))
    ## arguments used only in part, or of a macro that is not translated
    u <- tools::latexToUtf8(tools::parseLatex("\\'ea \\c{c}{b} \\'\\i \\'{q}x \\foo{z}"))
    stopifnot(identical(tools::deparseLatex(u), "\u00e9a \u00e7{b} \u00ed\\'{q}x \\foo{z}"))
})
## took time quadratic in the number of items in R <= 4.6.2


## getParseData() of long strings on a line with tabs
local({
    str <- paste0('"', strrep("a\tbb\t", 250), '"') # over the ~1000 bytes kept
    e <- parse(text = paste(rep(str, 11L), collapse = ";\t"), keep.source = TRUE)
    print(system.time(d <- getParseData(e))) # 0.8 s in r91107
    stopifnot(identical(d$text[d$token == "STR_CONST"], rep(str, 11L)))
})
## took time quadratic in the length of the line for every such string, in
## R-devel since r90660


## ARMAacf() with lag.max < 1, or less than the MA order -- PR#19305, PR#19400
local({
    lisE <- list(tryCid(ARMAacf(ar = 0.5, lag.max = 0, pacf = TRUE)),
                 tryCid(ARMAacf(ma = 6, lag.max = 0.5, pacf = TRUE)))
    stopifnot(vapply(lisE, inherits, NA, what = "error"),
              identical(vapply(lisE, conditionMessage, ""),
                        rep(gettext("'lag.max' must be at least 1",
                                    domain = "R-stats"), 2)),
              all.equal(ARMAacf(ar = 0.5, lag.max = 2, pacf = TRUE), c(0.5, 0)))
    ma <- c(0.5, 0.3, 0.2)
    stopifnot(identical(ARMAacf(c(0.6, 0.3, -0.2), lag.max = 0), c("0" = 1)),
              identical(ARMAacf(ma = ma, lag.max = 0), c("0" = 1)),
              identical(ARMAacf(ma = ma, lag.max = 1), ARMAacf(ma = ma)[1:2]))
})
## segfaulted for pacf = TRUE, and returned extra values named NA otherwise,
## in R <= 4.6.2


## optim(method = "L-BFGS-B") used recursively, in 'fn' or 'gr' -- PR#19333
local({
    fr <- function(x) 100 * (x[2] - x[1]^2)^2 + (1 - x[1])^2
    grr <- function(x) c(-400 * x[1] * (x[2] - x[1]^2) - 2 * (1 - x[1]),
                         200 * (x[2] - x[1]^2))
    opt <- function(fn, gr)
        optim(c(-1.2, 1), fn, gr, method = "L-BFGS-B", lower = -1.5)
    inner <- function(n) optim(rep(1, n), function(x) sum((x - 2)^2),
                               method = "L-BFGS-B", upper = 3)
    r <- opt(fr, grr)
    for(n in c(1L, 50L))
        stopifnot(identical(r, opt(function(x) { inner(n); fr(x) }, grr)),
                  identical(r, opt(fr, function(x) { inner(n); grr(x) })))
})
## stopped at the start values (n = 1) or segfaulted (n = 50) in R <= 4.6.2



## keep at end
rbind(last =  proc.time() - .pt,
      total = proc.time())
