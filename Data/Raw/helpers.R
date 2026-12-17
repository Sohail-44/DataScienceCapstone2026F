# =====================================================================
# helpers.R  -  small shared tools used by steps 6-10 (load with source("helpers.R"))
# =====================================================================
library(arrow)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

DAY_LEVELS    <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
PERIOD_LEVELS <- c("Early (before 6am)", "AM peak (6-9am)", "Midday (9am-3pm)",
                   "PM peak (3-6pm)", "Evening (6-10pm)", "Late night (10pm+)")
theme_set(theme_minimal(base_size = 12))
dir.create("figs",   showWarnings = FALSE)       # pictures are saved here
dir.create("tables", showWarnings = FALSE)       # result tables are saved here

# Read only the columns a script needs (the full table is large) and make sure types are right.
load_delay <- function(cols) {
  x <- read_parquet("route10_delay.parquet", col_select = cols)
  if ("date"        %in% names(x)) x$date        <- as.Date(x$date)
  if ("day"         %in% names(x)) x$day         <- factor(x$day, levels = DAY_LEVELS)
  if ("period"      %in% names(x)) x$period      <- factor(x$period, levels = PERIOD_LEVELS)
  if ("service_day" %in% names(x)) x$service_day <- factor(x$service_day,
                                       levels = c("Weekday", "Weekend", "Holiday", "Reduced Service"))
  x
}

# Mean with a 95% confidence interval (t-based). Use it on ONE VALUE PER INDEPENDENT UNIT
# (e.g. one number per date), never on thousands of stop visits from the same trip.
mean_ci <- function(x) {
  x <- x[!is.na(x)]; n <- length(x)
  m <- mean(x); se <- sd(x) / sqrt(n); h <- qt(0.975, n - 1) * se
  tibble(n = n, mean = m, lo = m - h, hi = m + h)
}

save_fig <- function(p, name, w = 9, h = 5.5) ggsave(file.path("figs", name), p, width = w, height = h, dpi = 150, bg = "white")

# Trip table (one row per trip, built in step 5). Adds the time-of-day label used everywhere else.
period_of <- function(h) factor(case_when(h < 6 ~ PERIOD_LEVELS[1], h < 9 ~ PERIOD_LEVELS[2], h < 15 ~ PERIOD_LEVELS[3],
                                          h < 18 ~ PERIOD_LEVELS[4], h < 22 ~ PERIOD_LEVELS[5], TRUE ~ PERIOD_LEVELS[6]),
                                levels = PERIOD_LEVELS)
load_trips <- function() {
  x <- read_parquet("route10_trips.parquet")
  x$date        <- as.Date(x$date)
  x$day         <- factor(x$day, levels = DAY_LEVELS)
  x$service_day <- factor(x$service_day, levels = c("Weekday", "Weekend", "Holiday", "Reduced Service"))
  x$period      <- period_of(x$start_hour)
  x
}
