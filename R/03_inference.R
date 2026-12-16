# R/03_inference.R
# Inferential tests for the HPD 311 project.
# Input : data/processed/cleaned.csv
# Output: outputs/tables/inference_*.csv

DATA_PATH <- file.path("data", "processed", "cleaned.csv")
TAB_DIR   <- file.path("outputs", "tables")
if (!file.exists(DATA_PATH)) stop("Run R/01_clean.R first: ", DATA_PATH, call. = FALSE)
dir.create(TAB_DIR, recursive = TRUE, showWarnings = FALSE)

d <- read.csv(DATA_PATH, stringsAsFactors = FALSE)
need <- c("borough", "closed_within_7d", "log_hours")
if (!all(need %in% names(d))) stop("cleaned.csv is missing required columns", call. = FALSE)
d$borough <- factor(d$borough)

# ---- Test 1: chi-square, borough vs closed within 7 days ----
# H0: closure within 7 days is independent of borough
# H1: closure within 7 days is associated with borough
tab <- table(d$borough, d$closed_within_7d)
chi <- chisq.test(tab)
stopifnot(all(chi$expected >= 5))   # assumption check
cramers_v <- sqrt(unname(chi$statistic) / (sum(tab) * (min(dim(tab)) - 1)))

# ---- Test 2: Welch ANOVA, log hours by borough ----
# H0: mean log(1 + hours) is equal in all boroughs
# H1: at least one borough mean differs
# Welch's version does not assume equal variances.
wel <- oneway.test(log_hours ~ borough, data = d, var.equal = FALSE)
ss <- anova(lm(log_hours ~ borough, data = d))[["Sum Sq"]]
eta_sq <- ss[1] / sum(ss)

results <- data.frame(
  test      = c("Chi-square independence", "Welch one-way ANOVA"),
  statistic = unname(c(chi$statistic, wel$statistic)),
  df1       = unname(c(chi$parameter, wel$parameter[1])),
  df2       = unname(c(NA, wel$parameter[2])),
  p_value   = c(chi$p.value, wel$p.value),
  effect    = c("Cramer's V", "Eta squared"),
  effect_size = c(cramers_v, eta_sq)
)
write.csv(results, file.path(TAB_DIR, "inference_tests.csv"), row.names = FALSE)

# ---- Post hoc: Welch t-tests, Holm adjusted ----
ph <- pairwise.t.test(d$log_hours, d$borough, pool.sd = FALSE,
                      p.adjust.method = "holm")
write.csv(ph$p.value, file.path(TAB_DIR, "inference_posthoc.csv"))

print(results, row.names = FALSE)
print(round(100 * prop.table(tab, 1), 1))
print(ph$p.value)