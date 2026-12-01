library(ggplot2)
library(forecast)

set.seed(42)

# 1. Synthetic Pune Hospital Dataset Generation (500,000 rows)
n_rows <- 500000
hospitals <- c("Pune_Central", "Kothrud_Clinic", "Hadapsar_Care", "Baner_Health")
diagnoses_raw <- c("Dengue Fever", "dengue +ve", "Viral Pyrexia", "Acute Gastritis", 
                   "Routine Checkup", "Hypertension", "Type 2 DM", NA)

dates <- seq(as.Date("2023-07-01"), as.Date("2026-06-30"), by = "day")
month_num <- as.integer(format(dates, "%m"))
date_weights <- ifelse(month_num %in% c(8, 9, 10), 1.65, 1.0)

raw_df <- data.frame(
  hospital = sample(hospitals, n_rows, replace = TRUE, prob = c(0.35, 0.25, 0.25, 0.15)),
  visit_date = sample(dates, n_rows, replace = TRUE, prob = date_weights),
  diagnosis_text = sample(diagnoses_raw, n_rows, replace = TRUE),
  admitted = sample(c(0, 1), n_rows, replace = TRUE, prob = c(0.82, 0.18)),
  stringsAsFactors = FALSE
)

# 2. Data Cleaning & Standardization
raw_df$diagnosis_clean <- ifelse(is.na(raw_df$diagnosis_text), "Unspecified",
                          ifelse(grepl("dengue", tolower(raw_df$diagnosis_text)), "Dengue",
                          ifelse(grepl("viral|pyrexia", tolower(raw_df$diagnosis_text)), "Viral_Fever", "Other")))

raw_df$week_start <- raw_df$visit_date - as.POSIXlt(raw_df$visit_date)$wday + 1

# 3. Weekly Time-Series Aggregation
agg_opd <- aggregate(admitted ~ hospital + week_start, data = raw_df, FUN = length)
names(agg_opd)[3] <- "opd_visits"
agg_adm <- aggregate(admitted ~ hospital + week_start, data = raw_df, FUN = sum)
names(agg_adm)[3] <- "admissions"
weekly_series <- merge(agg_opd, agg_adm, by = c("hospital", "week_start"))
weekly_series <- weekly_series[order(weekly_series$hospital, weekly_series$week_start), ]

# 4. Time-Series Decomposition & SARIMA Forecasting (Pune Central)
pune <- subset(weekly_series, hospital == "Pune_Central")
ts_visits <- ts(pune$opd_visits, frequency = 52, start = c(2023, 27))

plot(stl(ts_visits, s.window = "periodic"), main = "STL Decomposition - Pune Central Weekly OPD Visits")

final_sarima <- auto.arima(ts_visits, seasonal = TRUE)
final_fc <- forecast(final_sarima, h = 13, level = c(80, 95))

autoplot(final_fc) +
  ggtitle("13-Week OPD Demand Forecast - Pune Central (80% & 95% Intervals)") +
  xlab("Year") + ylab("Weekly OPD Visits") + theme_minimal()

# 5. Capacity Planning Table Output
planning_table <- data.frame(
  Week = 1:13,
  Point_Forecast = round(as.numeric(final_fc$mean)),
  Lower_80 = round(as.numeric(final_fc$lower[, 1])),
  Upper_80 = round(as.numeric(final_fc$upper[, 1])),
  Lower_95 = round(as.numeric(final_fc$lower[, 2])),
  Upper_95 = round(as.numeric(final_fc$upper[, 2])),
  Required_Beds = ceiling(round(as.numeric(final_fc$mean)) * 0.18 / 7),
  Doctors_Needed = ceiling(round(as.numeric(final_fc$mean)) / 140),
  Followup_Calls = round(round(as.numeric(final_fc$mean)) * 0.30)
)
print(planning_table)
