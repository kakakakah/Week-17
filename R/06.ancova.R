# R/06_ancova.R
# ANCOVA: does mean log closure time differ by borough, adjusting for daily volume?
# Input  : data/processed/cleaned.csv
# Outputs: outputs/tables/ancova_*.csv

DATA_PATH <- file.path("data", "processed", "cleaned.csv")
TAB_DIR   <- file.path("outputs", "tables")
if (!file.exists(DATA_PATH)) stop("Run R/01_clean.R first: ", DATA_PATH, call. = FALSE)
dir.create(TAB_DIR, recursive = TRUE, showWarnings = FALSE)

d <- read.csv(DATA_PATH, stringsAsFactors = FALSE)
d$borough <- factor(d$borough)

add  <- lm(log_hours ~ daily_volume + borough, data = d)  # ANCOVA
full <- lm(log_hours ~ daily_volume * borough, data = d)  # separate slopes

# ---- Assumption 1: equal slopes ----
slopes <- anova(add, full)

# ---- Assumption 2: equal variances (Brown-Forsythe on residuals) ----
r <- residuals(add)
dev <- abs(r - ave(r, d$borough, FUN = median))
bf <- anova(lm(dev ~ d$borough))

# ---- ANCOVA table: each term adjusted for the other ----
tab <- drop1(add, test = "F")
ss_b <- tab["borough", "Sum of Sq"]
partial_eta <- ss_b / (ss_b + deviance(add))

# ---- Adjusted means at the average daily volume ----
new <- data.frame(borough = levels(d$borough), daily_volume = mean(d$daily_volume))
ci <- predict(add, new, interval = "confidence")
adj <- data.frame(borough = new$borough, adjusted_mean_log_hours = ci[, "fit"],
                  ci_low = ci[, "lwr"], ci_high = ci[, "upr"])

results <- data.frame(
  check = c("Borough (adjusted)", "Daily volume (covariate)",
            "Equal slopes (interaction)", "Equal variances (Brown-Forsythe)"),
  F_value = c(tab["borough", "F value"], tab["daily_volume", "F value"],
              slopes$F[2], bf$`F value`[1]),
  p_value = c(tab["borough", "Pr(>F)"], tab["daily_volume", "Pr(>F)"],
              slopes$`Pr(>F)`[2], bf$`Pr(>F)`[1]),
  partial_eta_sq = c(partial_eta, NA, NA, NA))

write.csv(results, file.path(TAB_DIR, "ancova_tests.csv"), row.names = FALSE)
write.csv(adj, file.path(TAB_DIR, "ancova_adjusted_means.csv"), row.names = FALSE)

# ---- Assumption 3: residual shape (diagnostic plot) ----
dir.create(file.path("outputs", "figures"), showWarnings = FALSE)
png(file.path("outputs", "figures", "ancova_diagnostics.png"),
    width = 1600, height = 800, res = 180)
par(mfrow = c(1, 2))
plot(add, which = 1:2)
invisible(dev.off())

print(results, row.names = FALSE)
print(adj, row.names = FALSE)
print(coef(full))
message("Saved 2 tables and 1 figure to outputs/")