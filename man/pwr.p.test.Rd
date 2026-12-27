\name{pwr.p.test}
\alias{pwr.p.test}
\title{Power calculations for proportion tests (one sample)}
\description{
 Compute power of test or determine parameters to obtain target
     power (same as power.anova.test).}
\usage{
pwr.p.test(h = NULL, n = NULL, sig.level = 0.05, power = NULL,
    alternative = c("two.sided","less","greater"))
}
%- maybe also 'usage' for other objects documented here.
\arguments{
  \item{h}{Directional effect size, defined as \code{2*asin(sqrt(p)) - 2*asin(sqrt(p0))} (see \code{\link{ES.h}})}
  \item{n}{Number of observations}
  \item{sig.level}{Significance level (Type I error probability)}
  \item{power}{Power of test (1 minus Type II error probability)}
  \item{alternative}{a character string specifying the alternative hypothesis,
          must be one of "two.sided" (default), "greater" or
          "less". "greater" corresponds to effect size h > 0, "less" to
          h < 0, and "two.sided" to h != 0.}}
\details{
These calculations use arcsine transformation of the proportion (see Cohen (1988))

 Exactly one of the parameters 'h','n','power' and
     'sig.level' must be passed as NULL, and that parameter is
     determined from the others. Notice that the last one has non-NULL
     default so NULL must be explicitly passed if you want to compute
     it.

 The effect size \code{h} is directional, preserving the sign of
 \code{p - p0}. When \code{alternative = "two.sided"}, the sign is ignored
 (\code{abs(h)} is used). For one-sided tests with \code{power > sig.level},
 \code{alternative = "greater"} requires \code{h > 0} (i.e., \code{p > p0}),
 whereas \code{alternative = "less"} requires \code{h < 0} (i.e., \code{p < p0}).
 Because conventional effect size strings (\code{"small"}, \code{"medium"},
 \code{"large"}) evaluate to positive values, pass a negative numeric value
 for \code{h} when using \code{alternative = "less"} to solve for \code{n}.
}
\value{
   Object of class '"power.htest"', a list of the arguments
     (including the computed one) augmented with 'method' and 'note'
     elements.
}
\references{Cohen, J. (1988). Statistical power analysis for the
	behavioral sciences (2nd ed.). Hillsdale,NJ: Lawrence Erlbaum.}
\author{Stephane Champely <champely@univ-lyon1.fr> but this is a mere copy of Peter Dalgaard work (power.t.test)}
\note{  
'uniroot' is used to solve power equation for unknowns, so you may
     see errors from it, notably about inability to bracket the root
     when invalid arguments are given.
}
\seealso{ES.h}
\examples{

## Exercise 6.5 p. 203 from Cohen 
h<-ES.h(0.5,0.4)
h
pwr.p.test(h=h,n=60,sig.level=0.05,alternative="two.sided")

## Exercise 6.8 p. 208
pwr.p.test(h=0.2,power=0.95,sig.level=0.05,alternative="two.sided")

}
\keyword{htest}