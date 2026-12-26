% File src/library/base/man/Sys.time.Rd
% Part of R, https://www.R-project.org
% Copyright 1995-2026 R Core Team
% Distributed under GPL 2 or later

\name{Sys.time}
\title{Get Current Date and Time}
\alias{Sys.time}
\alias{Sys.Date}
\alias{t_or_Sys.time}
\description{
  \code{Sys.time} and \code{Sys.Date} returns the system's idea of the
  current date with and without time.
}
\usage{
Sys.time()
Sys.Date()

t_or_Sys.time(t = Sys.getenv("SOURCE_DATE_EPOCH"))
}
\arguments{
  \item{t}{a string with the number of seconds, excluding leap seconds,
    since 1 Jan 1970 00:00:00 UTC.  The default, notably used for
    \sQuote{reproducible builds} of \R, must be an ASCII representation of
    a non-negative integer, identical to the output format of UNIX \samp{date +\%s},
    see also \url{https://reproducible-builds.org/specs/source-date-epoch/}.}
}
\details{
  \code{Sys.time} and \code{t_or_Sys.time} return an absolute date-time value which can be
  converted to various time zones and may return different days.

  \code{Sys.Date} returns the current day in the current \link{time zone}.
}
\value{
  \code{Sys.time} and \code{t_or_Sys.time} return an object of class \code{"POSIXct"} (see
  \link{DateTimeClasses}).  On almost all systems it will have
  sub-second accuracy, possibly microseconds or better.  On Windows it
  increments in clock ticks (usually 1/60 of a second) reported to
  millisecond accuracy.

  \code{Sys.Date} returns an object of class \code{"Date"} (see \link{Date}).
}
\note{
  \code{Sys.time} may return fractional seconds, but they are ignored by
  the default conversions (e.g., printing) for class \code{"POSIXct"}.
  See the examples and \code{\link{format.POSIXct}} for ways to reveal them.
}
\seealso{
  \code{\link{date}} for the system time in a fixed-format character
  string.

  \code{\link{Sys.timezone}}.

  \code{\link{system.time}} for measuring elapsed/CPU time of expressions.

  \code{\link{.SDE.or.file.mtime}()} is used analogously to \code{t_or_Sys.time()}
  creating \code{"POSIXct"} date times \dQuote{overruled} by environment
  variable \env{SOURCE_DATE_EPOCH} when that is set validly.
}
\examples{\dontdiff{
Sys.time()
## print with possibly greater accuracy:
op <- options(digits.secs = 6)
(st <- Sys.time())
options(op); st # back to previous (w/o fractional sec)

## locale-specific version of date()
format(Sys.time(), "\%a \%b \%d \%X \%Y")

Sys.Date()
}}
\keyword{utilities}
\keyword{chron}
