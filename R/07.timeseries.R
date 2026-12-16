# R/07_timeseries.R
# Daily HPD request forecast with a chronological holdout (last 28 days).
# Input  : data/processed/daily_counts.csv
# Outputs: outputs/tables/forecast_*.csv, outputs/figures/ts_*.png

DAILY_PATH <- file.path("data", "processed", "daily_counts.csv")
TAB_DIR    <- file.path("outputs", "tables")
FIG_DIR    <- file.path("outputs", "figures")
H          <- 28
if (!file.exists(DAILY_PATH)) stop("Run R/01_clean.R first: ", DAILY_PATH, call. = FALSE)
dir.create(TAB_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(FIG_DIR, recursive = TRUE, showWarnings = FALSE)

daily <- read.csv(DAILY_PATH, stringsAsFactors = FALSE)
daily$date <- as.Date(daily$date)
daily <- daily[order(daily$date), ]
stopifnot(all(diff(daily$date) == 1))   # no missing days

n <- nrow(daily)
train <- ts(daily$n_requests[1:(n - H)], frequency = 7)   # weekly season
test  <- daily$n_requests[(n - H + 1):n]

# ---- Decomposition (training data only) ----
png(file.path(FIG_DIR, "ts_decomposition.png"), width = 1600, height = 1200, res = 180)
plot(stl(train, s.window = "periodic"))
invisible(dev.off())

# ---- Forecasts ----
snaive <- rep(tail(as.numeric(train), 7), length.out = H)   # baseline
hw <- HoltWinters(train)
hw_fc <- predict(hw, n.ahead = H, prediction.interval = TRUE, level = 0.95)

score <- function(f, name) {
  e <- test - f
  data.frame(model = name, MAE = mean(abs(e)), RMSE = sqrt(mean(e^2)),
             MAPE = 100 * mean(abs(e) / test))
}
acc <- rbind(score(snaive, "Seasonal naive (baseline)"),
             score(hw_fc[, "fit"], "Holt-Winters additive"))

fc <- data.frame(date = daily$date[(n - H + 1):n], actual = test,
                 seasonal_naive = snaive,
                 holt_winters = as.numeric(hw_fc[, "fit"]),
                 lower95 = pmax(0, as.numeric(hw_fc[, "lwr"])),
                 upper95 = as.numeric(hw_fc[, "upr"]))
write.csv(acc, file.path(TAB_DIR, "forecast_accuracy.csv"), row.names = FALSE)
write.csv(fc,  file.path(TAB_DIR, "forecast_holdout.csv"), row.names = FALSE)

png(file.path(FIG_DIR, "ts_forecast.png"), width = 1800, height = 1000, res = 180)
recent <- tail(daily, 90)
plot(recent$date, recent$n_requests, type = "l",
     ylim = range(0, recent$n_requests, fc$upper95),
     xlab = "Date", ylab = "Requests per day",
     main = "28-day holdout: actual vs forecast")
polygon(c(fc$date, rev(fc$date)), c(fc$lower95, rev(fc$upper95)),
        col = rgb(0.2, 0.5, 0.75, 0.15), border = NA)
lines(fc$date, fc$holt_winters, col = "steelblue", lwd = 2)
lines(fc$date, fc$seasonal_naive, col = "darkorange", lwd = 2, lty = 2)
legend("topleft", c("Actual", "Holt-Winters", "Seasonal naive"),
       col = c("black", "steelblue", "darkorange"), lty = c(1, 1, 2), bty = "n")
invisible(dev.off())

print(acc, row.names = FALSE)
cat("Actual values inside the 95% interval:",
    sum(test >= fc$lower95 & test <= fc$upper95), "of", H, "\n")
message("Saved 2 tables and 2 figures to outputs/")