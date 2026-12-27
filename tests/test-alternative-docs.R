if (!("package:pwr" %in% search())) {
  library(pwr)
}

get_rd <- function(name) {
  path <- file.path("man", name)
  if (file.exists(path)) {
    tools::parse_Rd(path)
  } else {
    tools::Rd_db("pwr")[[name]]
  }
}

render_alt_item <- function(rd) {
  txt <- paste(
    gsub("_\b", "", utils::capture.output(tools::Rd2txt(rd)), fixed = TRUE),
    collapse = "\n"
  )
  m <- regexpr("(?s)alternative:.*?(?=\n\n)", txt, perl = TRUE)
  stopifnot(m > 0)
  gsub("\\s+", " ", regmatches(txt, m))
}

targets <- c(
  "pwr.t2n.test.Rd" = "d",
  "pwr.t.test.Rd" = "d",
  "pwr.norm.test.Rd" = "d",
  "pwr.2p.test.Rd" = "h",
  "pwr.2p2n.test.Rd" = "h",
  "pwr.p.test.Rd" = "h",
  "pwr.r.test.Rd" = "r"
)

## Verify every function with an alternative argument documents its direction
## in terms of the sign of its effect size parameter.
for (rd_name in names(targets)) {
  es <- targets[[rd_name]]
  rd <- get_rd(rd_name)
  stopifnot(!is.null(rd))
  alt_txt <- render_alt_item(rd)
  stopifnot(grepl(paste0("\"greater\"[^.]*\\b", es, "\\s*>\\s*0"), alt_txt))
  stopifnot(grepl(paste0("\"less\"[^.]*\\b", es, "\\s*<\\s*0"), alt_txt))
  stopifnot(grepl(paste0("\"two\\.sided\"[^.]*\\b", es, "\\s*!=\\s*0"), alt_txt))
}

## Verify runtime behavior matches the documented alternative directions.
check_direction <- function(call_fn) {
  p_gt_pos <- call_fn(0.5, "greater")$power
  p_lt_pos <- call_fn(0.5, "less")$power
  p_gt_neg <- call_fn(-0.5, "greater")$power
  p_lt_neg <- call_fn(-0.5, "less")$power
  p_two_pos <- call_fn(0.5, "two.sided")$power
  p_two_neg <- call_fn(-0.5, "two.sided")$power
  stopifnot(p_gt_pos > p_lt_pos)
  stopifnot(p_lt_neg > p_gt_neg)
  stopifnot(abs(p_two_pos - p_two_neg) < 1e-12)
}

check_direction(function(d, alt) pwr.t2n.test(n1 = 30, n2 = 50, d = d, alternative = alt))
check_direction(function(d, alt) pwr.t.test(n = 30, d = d, type = "two.sample", alternative = alt))
check_direction(function(d, alt) pwr.t.test(n = 30, d = d, type = "one.sample", alternative = alt))
check_direction(function(d, alt) pwr.t.test(n = 30, d = d, type = "paired", alternative = alt))
check_direction(function(d, alt) pwr.norm.test(n = 30, d = d, alternative = alt))
check_direction(function(h, alt) pwr.2p.test(n = 30, h = h, alternative = alt))
check_direction(function(h, alt) pwr.2p2n.test(n1 = 30, n2 = 50, h = h, alternative = alt))
check_direction(function(h, alt) pwr.p.test(n = 30, h = h, alternative = alt))
check_direction(function(r, alt) pwr.r.test(n = 30, r = r, alternative = alt))

## Verify unequal-n tests treat n1 and n2 symmetrically under alternative = "greater".
stopifnot(
  abs(
    pwr.t2n.test(n1 = 30, n2 = 50, d = 0.5, alternative = "greater")$power -
      pwr.t2n.test(n1 = 50, n2 = 30, d = 0.5, alternative = "greater")$power
  ) < 1e-12
)
stopifnot(
  abs(
    pwr.2p2n.test(n1 = 30, n2 = 50, h = 0.5, alternative = "greater")$power -
      pwr.2p2n.test(n1 = 50, n2 = 30, h = 0.5, alternative = "greater")$power
  ) < 1e-12
)
