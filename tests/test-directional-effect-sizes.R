if (!("package:pwr" %in% search())) {
  library(pwr)
}

get_rd_text <- function(rd_name) {
  rd_path <- file.path("man", rd_name)
  rd <- if (file.exists(rd_path)) {
    tools::parse_Rd(rd_path)
  } else {
    tools::Rd_db("pwr")[[rd_name]]
  }
  stopifnot(!is.null(rd))
  paste(
    gsub("_\b", "", utils::capture.output(tools::Rd2txt(rd)), fixed = TRUE),
    collapse = "\n"
  )
}

## Help pages for tests with `alternative` must document directional effect sizes
rd_specs <- list(
  "pwr.2p.test.Rd" = c("directional", "h < 0", "h > 0"),
  "pwr.2p2n.test.Rd" = c("directional", "h < 0", "h > 0"),
  "pwr.p.test.Rd" = c("directional", "h < 0", "h > 0"),
  "pwr.t.test.Rd" = c("directional", "d < 0", "d > 0"),
  "pwr.t2n.test.Rd" = c("directional", "d < 0", "d > 0"),
  "pwr.norm.test.Rd" = c("directional", "d < 0", "d > 0"),
  "pwr.r.test.Rd" = c("directional", "r < 0", "r > 0"),
  "ES.h.Rd" = c("directional", "p1 > p2", "p1 < p2")
)

for (rd_name in names(rd_specs)) {
  txt <- get_rd_text(rd_name)
  for (pattern in rd_specs[[rd_name]]) {
    stopifnot(grepl(pattern, txt, fixed = TRUE))
  }
}

## One-sided `alternative = "less"` works with negative effect sizes and matches
## `alternative = "greater"` with positive effect sizes of equal magnitude
res_2p_gt <- pwr.2p.test(h = 0.1, n = NULL, sig.level = 0.04, power = 0.55, alternative = "greater")
res_2p_lt <- pwr.2p.test(h = -0.1, n = NULL, sig.level = 0.04, power = 0.55, alternative = "less")
stopifnot(abs(res_2p_gt$n - res_2p_lt$n) < 1e-8)

res_2p2n_gt <- pwr.2p2n.test(h = 0.3, n1 = 80, n2 = NULL, sig.level = 0.05, power = 0.8, alternative = "greater")
res_2p2n_lt <- pwr.2p2n.test(h = -0.3, n1 = 80, n2 = NULL, sig.level = 0.05, power = 0.8, alternative = "less")
stopifnot(abs(res_2p2n_gt$n2 - res_2p2n_lt$n2) < 1e-8)

res_p_gt <- pwr.p.test(h = 0.3, n = NULL, sig.level = 0.05, power = 0.8, alternative = "greater")
res_p_lt <- pwr.p.test(h = -0.3, n = NULL, sig.level = 0.05, power = 0.8, alternative = "less")
stopifnot(abs(res_p_gt$n - res_p_lt$n) < 1e-8)

res_t_gt <- pwr.t.test(d = 0.5, n = NULL, sig.level = 0.05, power = 0.8, alternative = "greater")
res_t_lt <- pwr.t.test(d = -0.5, n = NULL, sig.level = 0.05, power = 0.8, alternative = "less")
stopifnot(abs(res_t_gt$n - res_t_lt$n) < 1e-8)

res_t2n_gt <- pwr.t2n.test(n1 = NULL, n2 = 50, d = 0.5, power = 0.8, alternative = "greater")
res_t2n_lt <- pwr.t2n.test(n1 = NULL, n2 = 50, d = -0.5, power = 0.8, alternative = "less")
stopifnot(abs(res_t2n_gt$n1 - res_t2n_lt$n1) < 1e-8)

res_norm_gt <- pwr.norm.test(d = 0.5, n = NULL, sig.level = 0.05, power = 0.8, alternative = "greater")
res_norm_lt <- pwr.norm.test(d = -0.5, n = NULL, sig.level = 0.05, power = 0.8, alternative = "less")
stopifnot(abs(res_norm_gt$n - res_norm_lt$n) < 1e-8)

res_r_gt <- pwr.r.test(r = 0.3, n = NULL, sig.level = 0.05, power = 0.8, alternative = "greater")
res_r_lt <- pwr.r.test(r = -0.3, n = NULL, sig.level = 0.05, power = 0.8, alternative = "less")
stopifnot(abs(res_r_gt$n - res_r_lt$n) < 1e-8)
