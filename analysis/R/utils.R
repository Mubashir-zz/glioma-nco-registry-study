# =============================================================================
# utils.R — shared helpers. No analysis decisions here (those live in 00_config.R).
# =============================================================================
suppressPackageStartupMessages({
  library(here)
  library(jsonlite)
  library(logistf)
  library(sandwich)
  library(lmtest)
})

source(here::here("R", "00_config.R"))
p_raw     <- function(...) here::here("data", "raw", ...)
p_adj     <- function(...) here::here("data", "adjudication", ...)
p_derived <- function(...) here::here("data", "derived", ...)
p_out     <- function(...) here::here("output", ...)
# folder for the second-rater forms (input) and the workbook and figures (output): "3 Current documents" next to the
# project on the authors' machine, "documents" next to it in the public repository, or GBM_DOC_DIR if set
p_doc     <- function(...) { cand <- c(Sys.getenv("GBM_DOC_DIR"), file.path(dirname(here::here()), c("3 Current documents", "documents")))
  cand <- cand[nzchar(cand)]; hit <- cand[dir.exists(cand)]; file.path(if (length(hit)) hit[1] else cand[length(cand) - 1], ...) }
dir.create(p_derived(), showWarnings = FALSE, recursive = TRUE)
dir.create(p_out(), showWarnings = FALSE, recursive = TRUE)

# ---- Wilson score interval for a single proportion -----------------------------
wilson <- function(k, n, conf = 0.95) {
  stopifnot(length(k) == 1, length(n) == 1, n > 0, k >= 0, k <= n)
  z <- qnorm(1 - (1 - conf) / 2)
  p <- k / n
  den <- 1 + z^2 / n
  ctr <- (p + z^2 / (2 * n)) / den
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
  c(est = p, lo = max(0, ctr - half), hi = min(1, ctr + half))
}

# ---- Newcombe (1998, method 10) interval for a difference of paired proportions -
# x = first measure (0/1), y = second measure (0/1); returns mean(y) - mean(x)
newcombe_paired <- function(x, y, conf = 0.95) {
  stopifnot(length(x) == length(y), all(x %in% 0:1), all(y %in% 0:1))
  n <- length(x)
  a <- sum(x == 1 & y == 1); b <- sum(x == 0 & y == 1)
  c <- sum(x == 1 & y == 0); d <- sum(x == 0 & y == 0)
  p_y <- (a + b) / n; p_x <- (a + c) / n
  w_y <- wilson(a + b, n, conf); w_x <- wilson(a + c, n, conf)
  den <- (a + b) * (c + d) * (a + c) * (b + d)
  num <- a * d - b * c
  if (num > 0) num <- max(num - n / 2, 0)   # Newcombe (1998) method 10: continuity-corrected phi
  phi <- if (den == 0) 0 else num / sqrt(den)
  diff <- p_y - p_x
  lo <- diff - sqrt((p_y - w_y[["lo"]])^2 - 2 * phi * (p_y - w_y[["lo"]]) * (w_x[["hi"]] - p_x) + (w_x[["hi"]] - p_x)^2)
  hi <- diff + sqrt((w_y[["hi"]] - p_y)^2 - 2 * phi * (w_y[["hi"]] - p_y) * (p_x - w_x[["lo"]]) + (p_x - w_x[["lo"]])^2)
  c(diff = diff, lo = lo, hi = hi, both = a, y_only = b, x_only = c, neither = d, n = n)
}

# ---- Firth model -> tidy table ------------------------------------------------
firth_table <- function(model) {
  out <- data.frame(term = names(coef(model)), OR = exp(coef(model)),
                    lo = exp(model$ci.lower), hi = exp(model$ci.upper), p = model$prob,
                    row.names = NULL, stringsAsFactors = FALSE)
  out[out$term != "(Intercept)", ]
}
firth_lr_test <- function(model) {
  chi <- 2 * (model$loglik[["full"]] - model$loglik[["null"]])
  c(chisq = chi, df = model$df, p = pchisq(chi, df = model$df, lower.tail = FALSE))
}

# ---- Cohen's kappa for two raters, binary or nominal ----------------------------
cohen_kappa <- function(r1, r2) {
  ok <- !is.na(r1) & !is.na(r2)
  r1 <- factor(r1[ok]); r2 <- factor(r2[ok], levels = levels(r1))
  stopifnot(!anyNA(r2))
  tab <- table(r1, r2); n <- sum(tab)
  po <- sum(diag(tab)) / n
  pe <- sum(rowSums(tab) * colSums(tab)) / n^2
  k <- (po - pe) / (1 - pe)
  se <- sqrt(po * (1 - po) / (n * (1 - pe)^2))   # large-sample approximation
  c(kappa = k, lo = max(-1, k - 1.96 * se), hi = min(1, k + 1.96 * se), agreement = po, n = n)   # Wald interval truncated to [-1, 1]
}

# ---- Number register: every number that may enter the manuscript --------------
.numbers <- new.env()
.numbers$rows <- list()
rec <- function(key, value, digits = NA, note = "") {
  stopifnot(is.character(key), length(key) == 1, length(value) == 1)
  if (!is.null(.numbers$rows[[key]])) stop("Duplicate number key: ", key)
  .numbers$rows[[key]] <- data.frame(key = key, value = unname(value),
                                     shown = if (is.na(digits)) format(unname(value)) else fmt_num(unname(value), digits),
                                     note = note, stringsAsFactors = FALSE)
  invisible(value)
}
save_numbers <- function(file) {
  tab <- do.call(rbind, .numbers$rows)
  write.csv(tab, file, row.names = FALSE)
  .numbers$rows <- list()
  invisible(tab)
}

# ---- Small formatting helpers ---------------------------------------------------
# Round half away from zero (as journals do: 31.25 -> 31.3), not R/C's round-half-to-even.
round_half_up <- function(x, digits = 0) sign(x) * floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
fmt_num <- function(x, digits) formatC(round_half_up(x, digits), format = "f", digits = digits)
pct  <- function(x, d = 1) fmt_num(100 * x, d)
fmtp <- function(p) ifelse(p < 0.001, "<.001", sub("^0", "", fmt_num(p, 3)))

# ---- Analysis-set constructors (single source of truth) -------------------------
load_trials <- function() {
  d <- read.csv(p_derived("trials.csv"), stringsAsFactors = FALSE, na.strings = c("", "NA"))
  d$Phase <- factor(d$Phase, levels = c("PHASE2", "PHASE2/PHASE3", "PHASE3", "PHASE4", "NOT_APPLICABLE"))
  stopifnot(!anyNA(d$Phase))
  d$Sponsor_Class <- factor(d$Sponsor_Class, levels = c("Industry", "Academic/Investigator-Initiated", "Government/Cooperative Group"))
  d$Registry_Source <- factor(d$Registry_Source, levels = c("ClinicalTrials.gov", "International"))
  d$Phase3 <- as.integer(d$Phase == "PHASE3")
  d$Newly  <- as.integer(d$Setting == "newly")
  d$RT_cmp <- as.integer(d$RT_comparison == "Yes")
  d$Surgical_comparison <- factor(d$Surgical_comparison, levels = c("No", "technique", "neurosurgical delivery", "unclear"))
  d$Setting3 <- factor(ifelse(d$Setting %in% c("mixed", "unclear"), "mixed/unclear", d$Setting),
                       levels = c("recurrent", "newly", "mixed/unclear"))
  d
}
select_cohort <- function(d, cohort = CONFIG$primary_cohort, scope = CONFIG$registry_scope, hrqol = CONFIG$primary_hrqol,
                          search = CONFIG$primary_search) {
  d <- switch(search, full = d, oct21 = d[d$Search_terms %in% c("original", "expanded only"), ],
              search12 = d[d$Search_terms %in% c("original", "expanded only", "supplementary"), ],
              original = d[d$Search_terms == "original", ], phase23 = d[d$Phase %in% c("PHASE2", "PHASE2/PHASE3", "PHASE3"), ],
              stop("Unknown search: ", search))
  out <- switch(cohort,
    all  = d,
    core = d[d$Age_group != "pediatric" & d$Antitumor_intent == "Yes", ],
    stop("Unknown cohort: ", cohort))
  out <- switch(scope, all = out, ctgov = out[out$Registry_Source == "ClinicalTrials.gov", ], stop("Unknown scope: ", scope))
  out$year_c <- out$Year - mean(out$Year)          # centred within the analysed cohort
  out$HRQoL <- switch(hrqol, named = out$HRQoL_named, coded = out$HRQoL, stop("Unknown HRQoL rule: ", hrqol))
  out
}
MODEL_FORMULA <- list(
  full    = ~ Phase + Sponsor_Class + year_c + Radiation + Registry_Source,
  reduced = ~ Sponsor_Class + Phase3 + Newly + year_c)
model_formula <- function(model = CONFIG$primary_model, d = NULL) {
  f <- MODEL_FORMULA[[model]]; if (is.null(f)) stop("Unknown model: ", model)
  # a registry term cannot be estimated when only one registry is in the data
  if (!is.null(d) && length(unique(d$Registry_Source)) == 1) f <- update(f, ~ . - Registry_Source)
  f
}
nco_var <- function(def = CONFIG$primary_nco) switch(def, instrument = "NCO_strict", any = "NCO", stop("Unknown NCO definition: ", def))
