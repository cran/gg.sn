%  file gg.sn/man/plot2D.SymmModulated.Rd
%  This file is a component of the package 'gg.sn' for R
%  copyright (C) 2022-2026 Adelchi Azzalini
%---------------------
\name{symm-modulated-distr}
\encoding{UTF-8}
\alias{plot2D.SymmModulated}
\concept{symmetry-modulated distribution}
\concept{skew-symmetric distribution}

\title{Plotting symmetry-modulated distributions}

\description{Plotting bivariate symmetry-modulated distributions, 
AKA skew-symmetric distributions}

\usage{
plot2D.SymmModulated(range, npt=rep(101,2), xi=c(0,0), Omega, f0, G0, w, 
  par.f0, par.G0, odd="check", ...)  
}

\arguments{
  \item{range}{a two-column matrix whose column-wise range is taken as the
    plotting intervals  on the coordinated axes forming a bivariate grid of
    points over which the density is plotted.}

  \item{npt}{a numeric vector with two elements representing the number of  
    equally-spaced points on each axis spanning the \code{range} described 
    above;  default value is \code{rep(101,2)}.}
       
  \item{xi}{a numeric vector representing the location parameter; 
   if must have length 1 for \code{dSymmModulated} and \code{rSymmModulated},
   length 2 for \code{plot2D.SymmModulated}).}
   
  % \item{omega}{a positive value representing the scale parameter.}
  
  \item{f0}{a character string denoting the symmetric density to be modulated;
    admissible values for \code{dSymmModulated} and \code{dSymmModulated} 
    are \code{"beta"}, \code{"cauchy"}, \code{"logistic"} (or \code{"logis"}), 
    \code{"normal"} (or \code{"norm"}), \code{"t"}, \code{"uniform"};   
    for the other functions the possible 
    values are \code{"cauchy"}, \code{"normal"} (or \code{"norm"}), \code{"t"}; 
    the meaning of the names is described in the \sQuote{Details}  section.}
   
  \item{G0}{a character string denoting the symmetric distribution used in the
    modulating factor; admissible values are \code{"beta"}, \code{"cauchy"}, 
    \code{"logistic"} (or \code{"logis"}), \code{"normal"} (or \code{"norm"}), 
    \code{"t"}, \code{"uniform"},  with meaning  described in the
    \sQuote{Details} section.}
    
  \item{w}{the name (\emph{not} as a character string) of a user-defined 
    function which satisfies the condition \eqn{w(-z)=-w(z)} for all \eqn{z};
    see the \sQuote{Details} section for additional specifications.}    
 
  \item{par.f0, par.G0}{parameters required by \code{f0} and \code{G0}, 
    when they are of type \code{"beta"} or \code{"t"}, otherwise ignored.}
   
  \item{odd}{a character string, with possible values \code{"check"} (default),
    "assume", "force",  for regulation of the behaviour about the condition
    that \code{w} is an odd function, as explained in the \sQuote{Details}
    section.} 

  \item{Omega}{a symmetric positive-definite matrix which regulates the 
    dependence structure of \code{f0} and so of the final density.}
  
  \item{\dots}{optional parameters regulating the function \code{w} and, for 
    \code{plot2D.SymmModulated} only, graphical parameters to be supplied to
    function \code{\link[ggplot2]{geom_contour}}. }
  
}

\section{Background}{
Background information for \code{plot2D.SymmModulated}, as well as related
functions related to user-defined \sQuote{symmetry-modulated} distributions,
are provided in \code{\link[sn]{symm-modulated-distr}}.
}

\section{Details}{
For the bivariate case only, \code{plot2D.SymmModulated} computes a density 
over a grid of coordinates and produces a contour plot. 
The plotting methods and their arguments match those of package \pkg{sn}, 
but the rendering is different, since it is produced using package \pkg{ggplot2}.
 
The distribution names used in \code{f0} and \code{G0} have, in the univariate
case, the same meaning as described in the \code{\link[stats]{Distributions}}
page, with the following exceptions, to achive symmetry about 0: 
\code{"uniform"} denotes a  uniform distribution over the interval 
\eqn{(-1, 1)}; \code{"beta"} denotes the a symmetric Beta distribution with
support  over the interval \eqn{(-1, 1)} and a common value of the shape 
parameters.

In the multivariate case, the available options \code{"normal"} and \code{"t"}
for \code{f0} refer to densities computed by  \code{\link[mnormt]{dmnorm}} 
and \code{\link[mnormt]{dmt}} with 0 location and correlation matrix   
\eqn{\bar\Omega}{cor(\Omega)}, implied by \eqn{\Omega}. 
Argument \code{G0} has the same meaning as in the univariate case.

Options \code{"beta"} and \code{"t"} for \code{f0} and \code{G0} require the
specification of a shape parameter, via the arguments \code{par.f0} and
\code{par.G0}, respectively. For \code{"beta"} the parameter represents
the common value of the shape parameters of \code{\link[stats]{Beta}};
for \code{"t"}, it represents \code{df} of \code{\link[stats]{TDist}} and
\code{\link[mnormt]{dmt}}. 
 
Function \code{w} most be  of the form \code{w <- function(z, ...)} where
\code{...} are optional additional parameters and \code{z} represents valued
of the standardized form of the density; in the univariate case, \code{x} and
\code{z} are related by \code{z=(x-xi)/omega} and an analogous fact holds in
the multivariate setting. The function must satisfy the condition
\eqn{w(-z)=-w(z)}. It is assumed that the function is vectorized and, in the
multivariate case, it will be called with \code{z} representing a matrix with
\code{d} columns, if \code{d} denotes the dimensionality of the random
variable.
 
Argument \code{odd} regulates the behaviour with respect to the condition 
\eqn{w(-z)=-w(z)}. If its value is \code{"assume"}, the condition is just
assumed to hold, and no action is taken. If the value is \code{"check"}
(deafult), a \emph{limited} check is performed; namely, in case of densities,
the check is at 0 and the supplied \code{x} points, while for random numbers  
the check is at 0 and the generated points.
The value \code{"force"} ensures that the condition is satisfied by 
actually constructing a modified version of the user-supplied function 
\code{w}, such that the required condition is enforced. 
}

\value{
An invisible list containing the \code{x} and \code{y} coordinates, 
the corresponding \code{density} values,
and the \pkg{ggplot2} plot object, \code{gg.obj}. 
} 

\author{Adelchi Azzalini} 
 
\references{

Arellano-Valle, R. B., Gómez, H. W. and Quintana, F. A. (2004).
 A new class of skew-normal distributions. \emph{Comm. Stat., Theory &
 Methods}, \bold{58}, 111-121. 

Azzalini, A. and Capitanio, A. (2003).
 Distributions generated by perturbation of symmetry 
 with emphasis on a multivariate skew-\emph{t} distribution.
 \emph{J.Roy. Statist. Soc. B} \bold{65}, 367--389.
 Full version of the paper at \url{https://arXiv.org/abs/0911.2342}
 
Azzalini, A. with the collaboration of Capitanio, A. (2014). 
 \emph{The Skew-Normal and Related Families}. 
 Cambridge University Press, IMS Monographs series.    

Wang, J., Boyer, J. and Genton, M. G. (2004).
 A skew-symmetric representation of multivariate distributions.
 \emph{Statistica Sinica}, \bold{14}, 1259-1270.
}

\seealso{
\code{\link[sn]{symm-modulated-distr}},
\code{\link[stats]{Distributions}}, 
\code{\link[stats]{Beta}}, \code{\link[stats]{TDist}},
\code{\link[mnormt]{dmnorm}}, \code{\link[mnormt]{dmt}}, 
\code{\link[ggplot2]{geom_contour}}
}

\examples{
# example 1D - it actually refers to a univariate case, which is the
# univariate analogue of the bivariate distribution on pp.372-3 of
# Azzalini & Capitanio (2003)    
wTrigs <- function(z, p, q) sin(z * p)/(1 + cos(z * q))
x <- seq(-1, 1, length=101)
y <- dSymmModulated(x, 0, 1, f0="beta", G0="logistic", w=wTrigs, par.f0=2,
        par.G0=NULL, p=5, q=0.5)   
ggplot(data.frame(x, y), aes(x, y)) + geom_line(linetype=1, colour=4)
#
# example 2D - this really illustrates plot2D.SymmModulated
range <- cbind(c(-3,3), c(-3,3))
wMvTrigs <- function(z, p, q) sin(z \%*\% p)/(1 + cos(z \%*\% q))
plot2D.SymmModulated(range, xi=c(0,0), Omega=diag(2), f0="normal", G0="normal",
    w=wMvTrigs, par.f0=NULL, par.G0=NULL, p=c(2,3), q=c(1,1), col=4)
# w(.) as in (1.6) of Azzalini & Capitanio (2014, p.4) and the plot is as in the
# bottom-right panel of their Figure 1.1.      
}
    
\keyword{distributions}
\keyword{hplot}
