\name{pwr.t2n.test}
\alias{pwr.t2n.test}
\title{Power calculations for two samples (different sizes) t-tests of means }
\description{
 Compute power of tests or determine parameters to obtain target
     power (similar to as power.t.test).}
\usage{
pwr.t2n.test(n1 = NULL, n2= NULL, d = NULL, sig.level = 0.05, power = NULL,
 alternative = c("two.sided", 
        "less","greater"))}
%- maybe also 'usage' for other objects documented here.
\arguments{
  \item{n1}{Number of observations in the first sample}
  \item{n2}{Number of observations in the second sample}
  \item{d}{Directional effect size (Cohen's d), defined as \code{(mu1 - mu2)/sigma},
           the difference between the means divided by the pooled standard deviation}
  \item{sig.level}{Significance level (Type I error probability)}
  \item{power}{Power of test (1 minus Type II error probability)}
  \item{alternative}{a character string specifying the alternative hypothesis,
          must be one of "two.sided" (default), "greater" or
          "less". "greater" corresponds to effect size d > 0, "less" to
          d < 0, and "two.sided" to d != 0.}
}
\details{
 Exactly one of the parameters 'd','n1','n2','power' and
     'sig.level' must be passed as NULL, and that parameter is
     determined from the others. Notice that the last one has non-NULL
     default so NULL must be explicitly passed if you want to compute
     it.

 The effect size \code{d} is directional, preserving the sign of
 \code{mu1 - mu2}. When \code{alternative = "two.sided"}, the sign is ignored
 (\code{abs(d)} is used). For one-sided tests with \code{power > sig.level},
 \code{alternative = "greater"} requires \code{d > 0} (i.e., \code{mu1 > mu2}),
 whereas \code{alternative = "less"} requires \code{d < 0} (i.e., \code{mu1 < mu2}).
 Because conventional effect size strings (\code{"small"}, \code{"medium"},
 \code{"large"}) evaluate to positive values, pass a negative numeric value
 for \code{d} when using \code{alternative = "less"} to solve for \code{n1} or \code{n2}.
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
\examples{

## Exercise 2.3 p. 437 from Cohen (1988)
pwr.t2n.test(d=0.6,n1=90,n2=60,alternative="greater")

## One-sided test with mu1 < mu2 requires negative d
pwr.t2n.test(n2=50,d=-0.5,power=0.8,alternative="less")
}
\keyword{htest}