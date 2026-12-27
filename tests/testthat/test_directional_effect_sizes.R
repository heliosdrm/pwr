context("Tests on directional effect sizes (PR #39)")

library(pwr)

## One-sided `alternative = "less"` works with negative effect sizes and matches
## `alternative = "greater"` with positive effect sizes of equal magnitude

test_that("One-sided tests take into account directional (signed) effect sizes", {
  res_2p_gt <- pwr.2p.test(h = 0.1, n = NULL, sig.level = 0.04, power = 0.55, alternative = "greater")
  res_2p_lt <- pwr.2p.test(h = -0.1, n = NULL, sig.level = 0.04, power = 0.55, alternative = "less")
  expect_equal(res_2p_gt$n, res_2p_lt$n, tolerance=1e-8)

  res_2p2n_gt <- pwr.2p2n.test(h = 0.3, n1 = 80, n2 = NULL, sig.level = 0.05, power = 0.8, alternative = "greater")
  res_2p2n_lt <- pwr.2p2n.test(h = -0.3, n1 = 80, n2 = NULL, sig.level = 0.05, power = 0.8, alternative = "less")
  expect_equal(res_2p2n_gt$n2, res_2p2n_lt$n2, 1e-8)

  res_p_gt <- pwr.p.test(h = 0.3, n = NULL, sig.level = 0.05, power = 0.8, alternative = "greater")
  res_p_lt <- pwr.p.test(h = -0.3, n = NULL, sig.level = 0.05, power = 0.8, alternative = "less")
  expect_equal(res_p_gt$n, res_p_lt$n, 1e-8)

  res_t_gt <- pwr.t.test(d = 0.5, n = NULL, sig.level = 0.05, power = 0.8, alternative = "greater")
  res_t_lt <- pwr.t.test(d = -0.5, n = NULL, sig.level = 0.05, power = 0.8, alternative = "less")
  expect_equal(res_t_gt$n, res_t_lt$n, 1e-8)

  res_t2n_gt <- pwr.t2n.test(n1 = NULL, n2 = 50, d = 0.5, power = 0.8, alternative = "greater")
  res_t2n_lt <- pwr.t2n.test(n1 = NULL, n2 = 50, d = -0.5, power = 0.8, alternative = "less")
  expect_equal(res_t2n_gt$n1, res_t2n_lt$n1, 1e-8)

  res_norm_gt <- pwr.norm.test(d = 0.5, n = NULL, sig.level = 0.05, power = 0.8, alternative = "greater")
  res_norm_lt <- pwr.norm.test(d = -0.5, n = NULL, sig.level = 0.05, power = 0.8, alternative = "less")
  expect_equal(res_norm_gt$n, res_norm_lt$n, 1e-8)

  res_r_gt <- pwr.r.test(r = 0.3, n = NULL, sig.level = 0.05, power = 0.8, alternative = "greater")
  res_r_lt <- pwr.r.test(r = -0.3, n = NULL, sig.level = 0.05, power = 0.8, alternative = "less")
  expect_equal(res_r_gt$n, res_r_lt$n, 1e-8)

})
