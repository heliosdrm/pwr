\name{pwr.2p2n.test}
\alias{pwr.2p2n.test}

\title{Power calculation for two proportions (different sample sizes)}
\description{
 Compute power of test, or determine parameters to obtain target
     power.
}
\usage{
pwr.2p2n.test(h = NULL, n1 = NULL, n2 = NULL, sig.level = 0.05, power = NULL,
    alternative = c("two.sided", "less","greater"))
}

\arguments{
  \item{h}{Directional effect size, defined as \code{2*asin(sqrt(p1)) - 2*asin(sqrt(p2))} (see \code{\link{ES.h}})}
  \item{n1}{Number of observations in the first sample}
  \item{n2}{Number of observations in the second sample}
  \item{sig.level}{Significance level (Type I error probability)}
  \item{power}{Power of test (1 minus Type II error probability)}
  \item{alternative}{a character string specifying the alternative hypothesis,
          must be one of "two.sided" (default), "greater" or
          "less". "greater" corresponds to effect size h > 0, "less" to
          h < 0, and "two.sided" to h != 0.}
}
\details{
 Exactly one of the parameters 'h','n1', 'n2', 'power' and
     'sig.level' must be passed as NULL, and that parameter is
     determined from the others. Notice that the last one has non-NULL
     default so NULL must be explicitly passed if you want to compute
     it.

 The effect size \code{h} is directional, preserving the sign of
 \code{p1 - p2}. When \code{alternative = "two.sided"}, the sign is ignored
 (\code{abs(h)} is used). For one-sided tests with \code{power > sig.level},
 \code{alternative = "greater"} requires \code{h > 0} (i.e., \code{p1 > p2}),
 whereas \code{alternative = "less"} requires \code{h < 0} (i.e., \code{p1 < p2}).
 Because conventional effect size strings (\code{"small"}, \code{"medium"},
 \code{"large"}) evaluate to positive values, pass a negative numeric value
 for \code{h} when using \code{alternative = "less"} to solve for \code{n1} or \code{n2}.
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
\seealso{ES.h, pwr.2p.test, power.prop.test}
\examples{
## Exercise 6.3 P. 200 from Cohen (1988)
pwr.2p2n.test(h=0.30,n1=80,n2=245,sig.level=0.05,alternative="greater")

## Exercise 6.7 p. 207 from Cohen (1988)
pwr.2p2n.test(h=0.20,n1=1600,power=0.9,sig.level=0.01,alternative="two.sided")
}
\keyword{htest}
