% File src/library/base/man/logsumexp.Rd
% Part of the R package, https://www.R-project.org
% Copyright 2026 R Core Team
% Distributed under GPL 2 or later

\name{logsumexp}
\alias{logaddexp}
\alias{logsubexp}
\alias{logsumexp}
\title{Arithmetic on the Logarithmic Scale}
\description{
  \code{logaddexp(x, y)} and \code{logsubexp(x, y)} compute
  \code{log(exp(x) + exp(y))} and \code{log(exp(x) - exp(y))} in a way
  that is less vulnerable to overflow and loss of precision.

  Analogously, \code{logsumexp} computes the logarithm of the sum of the
  (signed) exponentials of all of the values present in its arguments,
  more accurately than a simple composition of \code{\link{log}},
  \code{\link{sum}}, and \code{\link{exp}}.
}
\usage{
logaddexp(x, y)
logsubexp(x, y)

logsumexp(\dots, na.rm = FALSE)
}
\arguments{
  \item{x, y, \dots}{numeric vectors or arrays or other objects for
    which methods are defined.  \code{\dots} may also include lists of
    length 2; see \sQuote{Details}.}
  \item{na.rm}{logical, either \code{TRUE} or \code{FALSE}, indicating
    if missing values (including \code{\link{NaN}}) are removed.}
}
\details{
  Arguments of \code{logsumexp} of the form \code{list(u, v)} with
  numeric \code{u} and \code{v} contribute to the sum the values of
  \code{sign(v) * exp(u)}.  If \code{u} and \code{v} have unequal
  lengths, then \code{v} is recycled or truncated to have length equal
  to \code{length(u)}.  An error is signalled if \code{v} has missing
  values (including \code{NaN}).

  \code{logaddexp} and \code{logsubexp} are members of the \code{Ops}
  group generic function, and \code{logsumexp} is a member of the
  \code{Summary} group generic function.  Methods can be written for
  them provided that they use the formal arguments of the group.  See
  \code{\link{groupGeneric}} and \code{\link{S4groupGeneric}} for
  details about argument matching and S3 and S4 dispatch.
}
\value{
  The internal default methods for \code{logaddexp} and \code{logsubexp}
  return a numeric vector or array, always of type \code{"double"}.  Its
  length and attributes are determined following the rules for operators
  \code{+} and \code{-}; see \code{\link{Arithmetic}}.

  The internal default method for \code{logsumexp} returns a numeric
  vector of length 1.
}
%% \seealso{
%%   \code{lsum} and \code{lssum} in package \CRANpkg{DPQ}.
%% }
\examples{
v <- 1000; n <- 3L
(x <- rep(v, n))
exp(x) # overflowing to Inf, hence
log(sum(exp(x))) # Inf, whereas
\dontdiff{(lse <- logsumexp(x))
lse - (log(n) + v) # small if not 0, depending on platform}

mp <- c(-1, 1); pm <- c(1, -1) # for alternating sums
logsumexp(list(x, mp)) # NaN, with a warning, whereas
\dontdiff{(lse.pm <- logsumexp(list(x, pm)))
lse.pm - v}

\dontdiff{logaddexp(x, v + 1) - (log1p( exp( 1)) + v)}
\dontdiff{logsubexp(x, v - 1) - (log1p(-exp(-1)) + v)}
}
\keyword{arith}
\keyword{math}
