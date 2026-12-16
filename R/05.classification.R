# R/05_classification.R
# Logistic regression: will a request be closed within 7 days?
# Target   : closed_within_7d (1 = closed within 168 hours, 0 = took longer)
# Threshold: 0.5
# Inputs : data/processed/cleaned.csv, data/processed/daily_counts.csv
# Outputs: outputs/tables/classification_*.csv

DATA_PATH  <- file.path("data", "processed", "cleaned.csv")
DAILY_PATH <- file.path("data", "processed", "daily_counts.csv")
TAB_DIR    <- file.path("outputs", "tables")
THRESHOLD  <- 0.5
for (f in c(DATA_PATH, DAILY_PATH)) {
  if (!file.exists(f)) stop("Run R/01_clean.R first: ", f, call. = FALSE)
}
dir.create(TAB_DIR, recursive = TRUE, showWarnings = FALSE)

d     <- read.csv(DATA_PATH, stringsAsFactors = FALSE)
daily <- read.csv(DAILY_PATH, stringsAsFactors = FALSE)
d$prev_volume <- daily$n_requests[match(as.Date(d$created_day) - 1, as.Date(daily$date))]
d <- d[!is.na(d$prev_volume), ]
for (v in c("complaint_type", "borough", "open_data_channel_type",
            "created_weekday", "created_month")) d[[v]] <- factor(d[[v]])

# Same 80/20 split as the regression script
set.seed(2026)
id    <- sample(nrow(d), floor(0.8 * nrow(d)))
train <- d[id, ]
test  <- d[-id, ]

model <- glm(closed_within_7d ~ prev_volume + complaint_type + borough +
               open_data_channel_type + created_weekday + created_month,
             data = train, family = binomial)

metrics <- function(actual, pred, name) {
  tp <- sum(pred == 1 & actual == 1); tn <- sum(pred == 0 & actual == 0)
  fp <- sum(pred == 1 & actual == 0); fn <- sum(pred == 0 & actual == 1)
  div <- function(a, b) if (b == 0) NA else a / b   # NA = metric undefined
  precision <- div(tp, tp + fp)
  recall    <- div(tp, tp + fn)
  data.frame(model = name, TP = tp, FP = fp, FN = fn, TN = tn,
             accuracy = (tp + tn) / length(actual),
             precision = precision, recall = recall,
             f1 = div(2 * tp, 2 * tp + fp + fn),
             specificity = div(tn, tn + fp))
}

prob <- predict(model, newdata = test, type = "response")
pred <- as.integer(prob >= THRESHOLD)
majority <- as.integer(mean(train$closed_within_7d) >= 0.5)
perf <- rbind(
  metrics(test$closed_within_7d, rep(majority, nrow(test)), "Baseline (majority class)"),
  metrics(test$closed_within_7d, pred, "Logistic regression"))

co <- summary(model)$coefficients
odds <- data.frame(term = rownames(co),
                   odds_ratio = exp(co[, 1]),
                   ci_low  = exp(co[, 1] - 1.96 * co[, 2]),
                   ci_high = exp(co[, 1] + 1.96 * co[, 2]),
                   p_value = co[, 4], row.names = NULL)

balance <- data.frame(
  set = c("train", "test"), n = c(nrow(train), nrow(test)),
  share_within_7d = c(mean(train$closed_within_7d), mean(test$closed_within_7d)))

write.csv(perf,    file.path(TAB_DIR, "classification_performance.csv"), row.names = FALSE)
write.csv(odds,    file.path(TAB_DIR, "classification_odds_ratios.csv"), row.names = FALSE)
write.csv(balance, file.path(TAB_DIR, "classification_balance.csv"), row.names = FALSE)

print(balance, row.names = FALSE)
cat("\nConfusion matrix (test set)\n")
print(table(Actual = test$closed_within_7d, Predicted = factor(pred, levels = 0:1)))
print(perf, row.names = FALSE)
print(odds, row.names = FALSE, digits = 3)
message("Saved 3 files to ", TAB_DIR)