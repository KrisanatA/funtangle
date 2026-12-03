\name{circle}
\alias{circle}
\alias{rectangle}
\alias{square}
\title{Make a shape}
\usage{
circle(r)
rectangle(w, h)
square(side)
}
\arguments{
\item{r}{Radius.}
\item{w, h}{Width and height.}
\item{side}{Length of each side.}
}
\value{An object of class \code{shape}.}
\description{
Constructors for the shapes the package knows about. All dimensions must be
positive.
}
