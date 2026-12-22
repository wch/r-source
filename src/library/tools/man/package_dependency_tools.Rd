% File src/library/tools/man/package_dependency_tools.Rd
% Part of the R package, https://www.R-project.org
% Copyright 2026 R Core Team
% Distributed under GPL 2 or later

\name{package_dependency_tools}
\alias{parse_package_dependency_specs}
\alias{expand_package_dependency_type_spec}
\title{Package Dependency Tools}
\description{
  Tools for computing on package dependencies.
}
\usage{
parse_package_dependency_specs(x)
expand_package_dependency_type_spec(x)
}
\arguments{
  \item{x}{a character vector.}
}
\details{
  Character vector
  \code{c("Depends", "Imports", "LinkingTo", "Suggests", "Enhances")}  
  gives the 5 dependency types the R package management system currently
  knows about.
  Calling \code{expand_package_dependency_type_spec()} with
  \code{"all"}, \code{"most"} or \code{"strong"} conveniently expands
  to, respectively, the whole vector, the vector without
  \code{"Enhances"}, and the first three elements of the vector.
  (This is used for processing argument \code{which} in
  \code{\link{package_dependencies}()}.)

  A package dependency spec is a comma separated list of entries of the
  form \samp{name} or \samp{name (op version)}, see Section
  \manual{R-exts}{Package Dependencies} for more information.
  \code{parse_package_dependency_specs()} splits a given character
  vector of package dependency specs into its parts, returning a named
  list of lists with the \samp{name} and optionally the \samp{op} and
  \samp{version} parts.
}
\examples{
parse_package_dependency_specs(c("foo, bar (>= 1.2.3)", "baz"))
}
