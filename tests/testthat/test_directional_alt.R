context("Tests on directional alternative hypotheses (PR #40)")

library(pwr)

## Verify runtime behavior matches the documented alternative directions.
check_direction <- function(call_fn) {
  p_gt_pos <- call_fn(0.5, "greater")$power
  p_lt_pos <- call_fn(0.5, "less")$power
  p_gt_neg <- call_fn(-0.5, "greater")$power
  p_lt_neg <- call_fn(-0.5, "less")$power
  p_two_pos <- call_fn(0.5, "two.sided")$power
  p_two_neg <- call_fn(-0.5, "two.sided")$power
  tst_positive <- (p_gt_pos > p_lt_pos)
  tst_negative <- (p_lt_neg > p_gt_neg)
  tst_twosided <- (abs(p_two_pos - p_two_neg) < 1e-12)
  return(c(tst_positive, tst_negative, tst_twosided))
}

test_that("directional alt hypothesis on pwr.t2n.test is ok", {
  checks <- check_direction(function(d, alt) pwr.t2n.test(n1 = 30, n2 = 50, d = d, alternative = alt))
  expect_all_true(checks)
})

test_that("directional alt hypothesis on pwr.t.test is ok", {
  checks_twosample <- check_direction(function(d, alt) pwr.t.test(n = 30, d = d, type = "two.sample", alternative = alt))
  expect_all_true(checks_twosample)
  checks_onesample <- check_direction(function(d, alt) pwr.t.test(n = 30, d = d, type = "one.sample", alternative = alt))
  expect_all_true(checks_onesample)
  checks_paired    <- check_direction(function(d, alt) pwr.t.test(n = 30, d = d, type = "paired", alternative = alt))
  expect_all_true(checks_paired)
})

test_that("directional alt hypothesis on pwr.norm.test is ok", {
  checks <- check_direction(function(d, alt) pwr.norm.test(n = 30, d = d, alternative = alt))
  expect_all_true(checks)
})

test_that("directional alt hypothesis on pwr.2p.test is ok", {
  checks <- check_direction(function(h, alt) pwr.2p.test(n = 30, h = h, alternative = alt))
  expect_all_true(checks)
})

test_that("directional alt hypothesis on pwr.2p2n.test is ok", {
  checks <- check_direction(function(h, alt) pwr.2p2n.test(n1 = 30, n2 = 50, h = h, alternative = alt))
  expect_all_true(checks)
})

test_that("directional alt hypothesis on pwr.p.test is ok", {
  checks <- check_direction(function(h, alt) pwr.p.test(n = 30, h = h, alternative = alt))
  expect_all_true(checks)
})

test_that("directional alt hypothesis on pwr.r.test is ok", {
  checks <- check_direction(function(r, alt) pwr.r.test(n = 30, r = r, alternative = alt))
  expect_all_true(checks)
})

test_that("pwr.t2n.test treat n1 and n2 symetrically for alt='greater'", {
  tst_1 <- pwr.t2n.test(n1 = 30, n2 = 50, d = 0.5, alternative = "greater")
  tst_2 <- pwr.t2n.test(n1 = 50, n2 = 30, d = 0.5, alternative = "greater")
  expect_equal(tst_1$power, tst_2$power, tolerance=1e-12)
})

test_that("pwr.2p2n.test treat n1 and n2 symetrically for alt='greater'", {
  tst_1 <- pwr.2p2n.test(n1 = 30, n2 = 50, h = 0.5, alternative = "greater")
  tst_2 <- pwr.2p2n.test(n1 = 50, n2 = 30, h = 0.5, alternative = "greater")
  expect_equal(tst_1$power, tst_2$power, tolerance=1e-12)
})
