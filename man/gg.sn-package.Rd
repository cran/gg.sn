%  file gg.sn/man/gg.sn-package.Rd  
%  This file is a component of the package 'gg.sn' for R
%  copyright (C) 2022-2026 Adelchi Azzalini
%
\name{gg.sn-package}
\encoding{UTF-8}
\alias{gg.sn-package}
\alias{gg.sn}
\docType{package}
\title{gg.sn}
\description{
The plotting methods of package \pkg{sn}, which are built on base R graphics, 
are superseded by alternative methods based on the package \pkg{ggplot2}.
}
\details{
This package replaces the plotting methods of the package \pkg{sn} 
(which works with traditional base-type graphics) with alternative ones built 
on the package \pkg{ggplot2}. More precisely, the plotting methods of
this package take precedence over those of \pkg{sn}, which remain in place.
When the present package is launched, \pkg{sn} is loaded first, followed 
by \pkg{gg.sn}.
 
The plotting methods of package \pkg{gg.sn} and their arguments match those of 
\pkg{sn}, but the rendering is different, since the outcome is  produced via 
the underlying package \pkg{ggplot2}. 
In some cases, arguments are there for compatibility with the original method 
in \pkg{sn}, but not actually used.

All the plotting methods of \pkg{sn} have their counterpart in \pkg{gg.sn}.
Notice, however, that there is no counterpart of the \pkg{sn} function
\code{profile.selm}, which actually can produce plots, but it does not 
constitute a \emph{plotting S4 method}. Also note that \code{sn::profile.selm} 
is still declared to be at experimental stage and any matching function in
\pkg{gg.sn} inherits this condition.
}

\author{Adelchi Azzalini}

\examples{
# d=1
f1 <- makeSECdistr(dp=c(3,2,5), family="SN", name="First-SN")
plot(f1) # compare the outcome with the output produced by classical 'sn'
#
# d=2
Omega2 <- matrix(c(3, -3, -3, 6), 2, 2)    
dp <- list(c(10,30), Omega=Omega2, alpha=c(-3, 5))
f2 <-  makeSECdistr(dp=dp, family="sn", name="SN-2d", compNames=c("x1","x2"))
show(f2)     
plot(f2)
plot(f2, range=cbind(c(4,16), c(25, 40)), landmarks="")
}

\keyword{hplot}
