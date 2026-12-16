# R/04_regression.R
# Simple and multiple linear regression on log(1 + hours to close).
# Inputs : data/processed/cleaned.csv, data/processed/daily_counts.csv
# Outputs: outputs/tables/regression_*.csv, outputs/figures/regression_diagnostics.png

DATA_PATH  <- file.path("data", "processed", "cleaned.csv")
DAILY_PATH <- file.path("data", "processed", "daily_counts.csv")
TAB_DIR    <- file.path("outputs", "tables")
FIG_DIR    <- file.path("outputs", "figures")
for (f in c(DATA_PATH, DAILY_PATH)) {
  if (!file.exists(f)) stop("Run R/01_clean.R first: ", f, call. = FALSE)
}
dir.create(TAB_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(FIG_DIR, recursive = TRUE, showWarnings = FALSE)

d     <- read.csv(DATA_PATH, stringsAsFactors = FALSE)
daily <- read.csv(DAILY_PATH, stringsAsFactors = FALSE)

# Previous day's volume: known when a request arrives (no leakage)
d$prev_volume <- daily$n_requests[match(as.Date(d$created_day) - 1, as.Date(daily$date))]
d <- d[!is.na(d$prev_volume), ]   # drops 1 January
for (v in c("complaint_type", "borough", "open_data_channel_type",
            "created_weekday", "created_month")) d[[v]] <- factor(d[[v]])

# 80/20 random split
set.seed(2026)
id    <- sample(nrow(d), floor(0.8 * nrow(d)))
train <- d[id, ]
test  <- d[-id, ]

m1 <- lm(log_hours ~ prev_volume, data = train)
m2 <- lm(log_hours ~ prev_volume + complaint_type + borough +
           open_data_channel_type + created_weekday + created_month,
         data = train)

evaluate <- function(m, name) {
  e <- test$log_hours - predict(m, newdata = test)
  data.frame(model = name, r2 = summary(m)$r.squared,
             adj_r2 = summary(m)$adj.r.squared,
             test_rmse = sqrt(mean(e^2)), test_mae = mean(abs(e)))
}
base_err <- test$log_hours - mean(train$log_hours)
perf <- rbind(
  data.frame(model = "Baseline (training mean)", r2 = NA, adj_r2 = NA,
             test_rmse = sqrt(mean(base_err^2)), test_mae = mean(abs(base_err))),
  evaluate(m1, "Simple"),
  evaluate(m2, "Multiple"))

# Generalised VIF (handles categorical predictors)
X <- model.matrix(m2)
term_id <- attr(X, "assign")[-1]
R <- cor(X[, -1])
labels <- attr(terms(m2), "term.labels")
vif <- do.call(rbind, lapply(seq_along(labels), function(i) {
  k <- term_id == i
  logdet <- function(M) as.numeric(determinant(M)$modulus)
  g <- exp(logdet(R[k, k, drop = FALSE]) + logdet(R[!k, !k, drop = FALSE]) - logdet(R))
  data.frame(term = labels[i], df = sum(k), gvif = g, adjusted = g^(1 / (2 * sum(k))))
}))

coefs <- as.data.frame(summary(m2)$coefficients)
coefs <- cbind(term = rownames(coefs), coefs)
write.csv(perf,  file.path(TAB_DIR, "regression_performance.csv"), row.names = FALSE)
write.csv(vif,   file.path(TAB_DIR, "regression_vif.csv"), row.names = FALSE)
write.csv(coefs, file.path(TAB_DIR, "regression_coefficients.csv"), row.names = FALSE)

png(file.path(FIG_DIR, "regression_diagnostics.png"), width = 1600, height = 1400, res = 180)
par(mfrow = c(2, 2))
plot(m2)
dev.off()

print(perf, row.names = FALSE)
print(vif, row.names = FALSE)
print(summary(m1)$coefficients)
print(round(summary(m2)$coefficients, 4))