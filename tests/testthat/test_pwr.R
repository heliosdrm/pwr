context("Power tests")

library(pwr)

test_that("pwr.2p.test is ok", {
    ## Exercise 6.1 p. 198 from Cohen (1988)
    tst <- pwr.2p.test(h=0.3,n=80,sig.level=0.05,alternative="greater")
    expect_equal(tst$power, 0.5996777, tolerance=1e-3)
})

test_that("pwr.2p2n.test is ok", {
    ## Exercise 6.3 P. 200 from Cohen (1988)
    tst <- pwr.2p2n.test(h=0.30,n1=80,n2=245,sig.level=0.05,alternative="greater")
    expect_equal(tst$power, 0.7532924, tolerance=1e-3)
    ## Exercise 6.7 p. 207 from Cohen (1988)
    tst <- pwr.2p2n.test(h=0.20,n1=1600,power=0.9,sig.level=0.01,alternative="two.sided")
    expect_equal(tst$n2, 484.6646, tolerance=1e-3)
})

test_that("pwr.anova.test is ok", {
    ## Exercise 8.1 P. 357 from Cohen (1988)
    tst <- pwr.anova.test(f=0.28,k=4,n=20,sig.level=0.05)
    expect_equal(tst$power, 0.5149793, tolerance=1e-3)
    ## Exercise 8.10 p. 391
    tst <- pwr.anova.test(f=0.28,k=4,power=0.80,sig.level=0.05)
    expect_equal(tst$n, 35.75789, tolerance=1e-3)
})

test_that("pwr.chisq.test is ok", {
    ## Exercise 7.1 P. 249 from Cohen (1988)
    tst <- pwr.chisq.test(w=0.289,df=(4-1),N=100,sig.level=0.05)
    expect_equal(tst$power, 0.6750777, tolerance=1e-3)
    ## Exercise 7.3 p. 251
    tst <- pwr.chisq.test(w=0.346,df=(2-1)*(3-1),N=140,sig.level=0.01)
    expect_equal(tst$power, 0.8854053, tolerance=1e-3)
    ## Exercise 7.8 p. 270
    tst <- pwr.chisq.test(w=0.1,df=(5-1)*(6-1),power=0.80,sig.level=0.05)
    expect_equal(tst$N, 2096.079, tolerance=1e-3)
})

test_that("pwr.f2.test is ok", {
    ## Exercise 9.1 P. 424 from Cohen (1988)
    tst <- pwr.f2.test(u=5,v=89,f2=0.1/(1-0.1),sig.level=0.05)
    expect_equal(tst$power, 0.6735858, tolerance=1e-3)
})

test_that("pwr.f2.test is ok", {
    ## Power at mu=105 for H0:mu=100 vs. H1:mu>100 (sigma=15) 20 obs. (alpha=0.05)
    sigma <- 15
    c <- 100
    mu <- 105
    d <- (mu-c)/sigma
    tst <- pwr.norm.test(d=d,n=20,sig.level=0.05,alternative="greater")
    expect_equal(tst$power, 0.438749, tolerance=1e-3)
    ## Sample size of the test for power=0.80
    tst <- pwr.norm.test(d=d,power=0.8,sig.level=0.05,alternative="greater")
    expect_equal(tst$n, 55.64301, tolerance=1e-3)
})

test_that("pwr.p.test is ok", {
    ## Exercise 6.5 p. 203 from Cohen
    h <- ES.h(0.5,0.4)
    tst <- pwr.p.test(h=h,n=60,sig.level=0.05,alternative="two.sided")
    expect_equal(tst$power, 0.3447014, tolerance=1e-3)
    ## Exercise 6.8 p. 208
    tst <- pwr.p.test(h=0.2,power=0.95,sig.level=0.05,alternative="two.sided")
    expect_equal(tst$n, 324.8677, tolerance=1e-3)

})

test_that("pwr.r.test is ok", {
    ## Exercise 3.1 p. 96 from Cohen (1988)
    tst <- pwr.r.test(r=0.3,n=50,sig.level=0.05,alternative="two.sided")
    expect_equal(tst$power, 0.5715558, tolerance=1e-3)
    tst <- pwr.r.test(r=0.3,n=50,sig.level=0.05,alternative="greater")
    expect_equal(tst$power, 0.6911395, tolerance=1e-3)
    ## Exercise 3.4 p. 208
    tst <- pwr.r.test(r=0.3,power=0.80,sig.level=0.05,alternative="two.sided")
    expect_equal(tst$n, 84.07364, tolerance=1e-3)
    tst <- pwr.r.test(r=0.5,power=0.80,sig.level=0.05,alternative="two.sided")
    expect_equal(tst$n, 28.24841, tolerance=1e-3)
    tst <- pwr.r.test(r=0.1,power=0.80,sig.level=0.05,alternative="two.sided")
    expect_equal(tst$n, 781.7516, tolerance=1e-3)
})

test_that("pwr.t.test is ok", {
    ## One sample (power)
    ## Exercise 2.5 p. 47 from Cohen (1988)
    tst <- pwr.t.test(d=0.2,n=60,sig.level=0.10,type="one.sample",alternative="two.sided")
    expect_equal(tst$power, 0.4555818, tolerance=1e-3)
    ## Paired samples (power)
    ## Exercise p. 50 from Cohen (1988)
    d <- 8/(16*sqrt(2*(1-0.6)))
    tst <- pwr.t.test(d=d,n=40,sig.level=0.05,type="paired",alternative="two.sided")
    expect_equal(tst$power, 0.9315248, tolerance=1e-3)
    ## Two independent samples (power)
    ## Exercise 2.1 p. 40 from Cohen (1988)
    tst <- pwr.t.test(d=2/2.8,n=30,sig.level=0.05,type="two.sample",alternative="two.sided")
    expect_equal(tst$power, 0.7764889, tolerance=1e-3)
    ## Two independent samples (sample size)
    ## Exercise 2.10 p. 59
    tst <- pwr.t.test(d=0.3,power=0.75,sig.level=0.05,type="two.sample",alternative="greater")
    expect_equal(tst$n, 120.2232, tolerance=1e-3)
})

test_that("pwr.t2n.test is ok", {
    ## Exercise 2.3 p. 437 from Cohen (1988)
    tst <- pwr.t2n.test(d=0.6,n1=90,n2=60,alternative="greater")
    expect_equal(tst$power, 0.9737262, tolerance=1e-3)
})
