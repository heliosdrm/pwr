if (!("package:pwr" %in% search())) {
  library(pwr)
}

rd <- if (file.exists("man/pwr.norm.test.Rd")) {
  tools::parse_Rd("man/pwr.norm.test.Rd")
} else {
  tools::Rd_db("pwr")[["pwr.norm.test.Rd"]]
}

stopifnot(!is.null(rd))

txt <- paste(
  gsub("_\b", "", utils::capture.output(tools::Rd2txt(rd)), fixed = TRUE),
  collapse = "\n"
)

## Effect size d for pwr.norm.test must be documented as standardized by sigma
stopifnot(grepl("\\(mu\\s*-\\s*mu0\\)/sigma", txt))
stopifnot(!grepl("d\\s*=\\s*mu\\s*-\\s*mu0(\\s|$)", txt))

## Verify power calculation matches d = (mu - mu0) / sigma
sigma <- 15
mu0 <- 100
mu <- 105
n <- 20
sig_level <- 0.05
d <- (mu - mu0) / sigma

res <- pwr.norm.test(
  d = d,
  n = n,
  sig.level = sig_level,
  alternative = "greater"
)
expected_power <- stats::pnorm(
  stats::qnorm(sig_level, lower.tail = FALSE) - d * sqrt(n),
  lower.tail = FALSE
)
stopifnot(abs(res$power - expected_power) < 1e-12)
