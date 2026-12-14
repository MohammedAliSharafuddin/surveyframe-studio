# build/walkthrough/make_data.R
# Simulated responses for the "Using AI tools for study" walk-through.
# SIMULATED DATA for a software demonstration. No real respondents.
# 80 students, 40 undergraduate and 40 postgraduate. Perceived Usefulness
# (PU) and Perceived Ease of Use (PEOU) both raise Behavioural Intention
# (BI), and postgraduates sit moderately higher on BI. Each scale's items
# share one latent score, so Cronbach's alpha is about .80.

ai_tools_data <- function(header, n = 80, seed = 20261212) {
  set.seed(seed)
  level <- rep(c("undergraduate", "postgraduate"), each = n / 2)
  pg <- as.numeric(level == "postgraduate")
  pu <- stats::rnorm(n)
  peou <- 0.4 * pu + sqrt(1 - 0.4^2) * stats::rnorm(n)
  bi <- 0.50 * pu + 0.30 * peou + 0.85 * pg + stats::rnorm(n, sd = 0.65)
  bi <- (bi - mean(bi)) / stats::sd(bi)
  likert <- function(latent, shift = 0, noise = 0.65) {
    pmin(5L, pmax(1L, as.integer(round(3.3 + shift + 0.85 * latent +
                                       stats::rnorm(length(latent), sd = noise)))))
  }
  items <- list(level = level,
                pu1 = likert(pu), pu2 = likert(pu, -0.2), pu3 = likert(pu, 0.2),
                peou1 = likert(peou, 0.3), peou2 = likert(peou), peou3 = likert(peou, 0.2),
                bi1 = likert(bi, 0.2, 0.55), bi2 = likert(bi, 0, 0.55))
  start <- as.POSIXct("2026-12-01 09:00:00", tz = "UTC") + sort(stats::runif(n, 0, 6 * 86400))
  secs <- round(stats::runif(n, 120, 420))
  out <- data.frame(row.names = seq_len(n))
  for (col in header) {
    out[[col]] <- if (!is.null(items[[col]])) items[[col]]
      else if (grepl("respondent|^id$", col)) sprintf("S%03d", seq_len(n))
      else if (grepl("submitted|end", col)) format(start + secs, "%Y-%m-%dT%H:%M:%SZ")
      else if (grepl("start", col)) format(start, "%Y-%m-%dT%H:%M:%SZ")
      else if (grepl("duration|seconds", col)) secs
      else NA
  }
  out
}

if (sys.nframe() == 0L) {
  h <- c("respondent_id", "submitted_at", "level", "pu1", "pu2", "pu3",
         "peou1", "peou2", "peou3", "bi1", "bi2")
  d <- ai_tools_data(h)
  a <- function(x) { k <- ncol(x); k / (k - 1) * (1 - sum(apply(x, 2, var)) / var(rowSums(x))) }
  cat(sprintf("alpha PU %.2f  PEOU %.2f  BI %.2f\n", a(d[4:6]), a(d[7:9]), a(d[10:11])))
  d$PU <- rowMeans(d[4:6]); d$PEOU <- rowMeans(d[7:9]); d$BI <- rowMeans(d[10:11])
  print(round(summary(lm(scale(BI) ~ scale(PU) + scale(PEOU), d))$coefficients, 3))
  print(t.test(BI ~ level, d))
}
