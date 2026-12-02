# load required libraries 
library(readr)
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(lme4)
library(emmeans)

dir.create("outputs", showWarnings = FALSE)

# Basic settings 
START_YEAR <- 2019
END_YEAR <- 2025

# Keep site-years with >= 75% valid data capture
CAPTURE_MIN <- 0.75 

# Elevated benchmark (ug/m3) for probability analysis
THRESHOLD <- 40

# Readings above this are treated as instrument faults (only BT4, 13 Jun 2019, 964.4 ug/m3)
OUTLIER_MAX <- 500

# Load data 
sites <- read_csv("sites.csv", show_col_types = FALSE)
measurements <- read_csv("measurements.csv", show_col_types = FALSE)

# Confirm datetime is already a date-time (POSIXct) to avoid the midnight bug
stopifnot(inherits(measurements$datetime, "POSIXct"))

cat("Total raw rows:", nrow(measurements), "\n")
print(table(measurements$species))
print(count(measurements, species, unit, data_quality_status))
cat("Date range (UTC):\n"); print(range(measurements$datetime, na.rm = TRUE))

# clean up dates and timezone
no2_raw <- measurements %>%
  filter(species == "NO2") %>%
  mutate(
    datetime_local = with_tz(datetime, tzone = "Europe/London"),
    year = year(datetime_local),
    hour = hour(datetime_local),
    dow = wday(datetime_local, label = TRUE, abbr = TRUE, week_start = 1),
    daytype = if_else(wday(datetime_local, week_start = 1) >= 6, "Weekend", "Weekday"),
    band = case_when(
      hour < 6  ~ "Night (00-05)",
      hour < 10 ~ "Morning peak (06-09)",
      hour < 16 ~ "Daytime (10-15)",
      hour < 20 ~ "Evening peak (16-19)",
      TRUE      ~ "Late evening (20-23)"
    ),
    band = factor(band, levels = c("Night (00-05)", "Morning peak (06-09)",
                                   "Daytime (10-15)", "Evening peak (16-19)",
                                   "Late evening (20-23)"))
  ) %>%
  filter(year >= START_YEAR & year <= END_YEAR)

# hour 0 is present 
stopifnot(!anyNA(no2_raw$datetime_local))
cat("Hour distribution (must include 0 to 23):\n")
print(table(no2_raw$hour))

# Join with site info 
no2 <- no2_raw %>% inner_join(sites, by = "site_code")

# data quality checks 
dq_summary <- no2 %>%
  summarise(
    n_rows = n(),
    n_missing = sum(is.na(value)),
    pct_missing = 100 * mean(is.na(value)),
    n_negative = sum(value < 0, na.rm = TRUE),
    n_zero = sum(value == 0, na.rm = TRUE),
    min_value = min(value, na.rm = TRUE),
    max_value = max(value, na.rm = TRUE),
    p99_9 = quantile(value, 0.999, na.rm = TRUE),
    n_over_200 = sum(value > 200, na.rm = TRUE)
  )
print("Data Quality Summary:")
print(dq_summary)

# Inspect top 20 highest readings for potential instrument faults
print("Top 20 highest NO2 readings:")
print(no2 %>% filter(!is.na(value)) %>% arrange(desc(value)) %>%
        select(site_code, datetime_local, value) %>% head(20))

# Data capture per site and year 
coverage <- no2 %>%
  group_by(site_code, site_type, year) %>%
  summarise(capture = mean(!is.na(value)), .groups = "drop")

# Save Coverage Heatmap
coverage <- coverage %>%
  mutate(status = case_when(capture < CAPTURE_MIN ~ "Excluded (<75%)",
                            capture < 0.90 ~ "Kept (75\u201390%)",
                            TRUE ~ "Kept (\u226590%)"),
         status = factor(status, levels = c("Excluded (<75%)", "Kept (75\u201390%)", "Kept (\u226590%)")))

p_cov <- ggplot(coverage, aes(factor(year), site_code, fill = status)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = round(capture * 100),
                colour = status == "Kept (\u226590%)"), size = 2.3, show.legend = FALSE) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey20")) +
  facet_grid(site_type ~ ., scales = "free_y", space = "free_y") +
  scale_fill_manual(values = c("Excluded (<75%)" = "grey85",
                               "Kept (75\u201390%)" = "#a1d99b",
                               "Kept (\u226590%)" = "#31a354")) +
  labs(title = "NO\u2082 Data Capture by Site and Year",
       subtitle = "Numbers show % of hours with a valid reading; site-years below 75% were excluded",
       x = "Year", y = "Site", fill = NULL) +
  theme_minimal(base_size = 9)
ggsave("outputs/fig_coverage.png", p_cov, width = 8, height = 9, dpi = 300)

# Filter site-years based on 75% capture threshold and remove missing, negative and faulty (>500) values
good_site_years <- coverage %>% filter(capture >= CAPTURE_MIN) %>% select(site_code, year)

no2_clean <- no2 %>%
  semi_join(good_site_years, by = c("site_code", "year")) %>%
  filter(!is.na(value), value >= 0, value <= OUTLIER_MAX)

cat("Valid cleaned rows kept:", nrow(no2_clean), "of", nrow(no2), "\n")
cat("Site type breakdown of retained records:\n")
print(no2_clean %>% distinct(site_code, site_type) %>% count(site_type))

# summary descriptive stats
desc_stats <- no2_clean %>%
  group_by(site_type) %>%
  summarise(
    n_sites = n_distinct(site_code),
    n_valid_hours = n(),
    mean = mean(value),
    median = median(value),
    sd = sd(value),
    IQR = IQR(value),
    p95 = quantile(value, 0.95),
    .groups = "drop"
  )
print("Descriptive Statistics:")
print(desc_stats)
write_csv(desc_stats, "outputs/descriptive_stats.csv")

# Exploratory Visualization 

# Site-level profiles first to avoid busy site weighting distortion
site_hour <- no2_clean %>%
  group_by(site_code, site_type, daytype, hour) %>%
  summarise(m = mean(value), .groups = "drop")

hour_profile <- site_hour %>%
  group_by(site_type, daytype, hour) %>%
  summarise(
    mean_no2 = mean(m),
    # Middle 50% of sites lower bound
    q25 = quantile(m, 0.25),  
    # Middle 50% of sites upper bound
    q75 = quantile(m, 0.75),
    .groups = "drop"
  )

# Plot 1 : Hourly Trend with Middle 50% Site Spread Ribbon
p1 <- ggplot(hour_profile, aes(hour, mean_no2, colour = site_type, fill = site_type)) +
  geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) +
  facet_wrap(~ daytype) +
  labs(
    title = "Mean NO\u2082 by Hour of Day (London Local Time)",
    subtitle = "Line = Mean of site means; Ribbon = Middle 50% of sites (IQR spread)",
    x = "Hour of Day",
    y = expression(NO[2]~(mu*g/m^3)),
    colour = "Site Type", fill = "Site Type"
  ) +
  theme_minimal()
ggsave("outputs/fig_hourly.png", p1, width = 9, height = 5, dpi = 300)

# Plot 2: Roadside Excess over Urban Background Difference Curve
diff_profile <- hour_profile %>%
  select(site_type, daytype, hour, mean_no2) %>%
  pivot_wider(names_from = site_type, values_from = mean_no2) %>%
  mutate(diff = Roadside - `Urban Background`)

p_diff <- ggplot(diff_profile, aes(hour, diff, colour = daytype)) +
  geom_line(linewidth = 1) +
  geom_point() +
  scale_x_continuous(breaks = 0:23) +
  scale_colour_manual(values = c(Weekday = "grey25", Weekend = "#E69F00")) +
  labs(
    title = "Roadside Excess over Urban Background by Hour",
    x = "Hour of Day",
    y = expression(Roadside - Background~(mu*g/m^3)),
    colour = "Day Type"
  ) +
  theme_minimal() +
  theme(panel.grid.minor.x = element_blank())
ggsave("outputs/fig_difference.png", p_diff, width = 8, height = 5, dpi = 300)

# Plot 3: Hour x Day-of-Week Heatmap (Monday at top)
heat <- no2_clean %>%
  group_by(site_code, site_type, dow, hour) %>%
  summarise(m = mean(value), .groups = "drop") %>%     
  group_by(site_type, dow, hour) %>%
  summarise(mean_no2 = mean(m), .groups = "drop")      

p_heat <- ggplot(heat, aes(hour, dow, fill = mean_no2)) +
  geom_tile() +
  scale_y_discrete(limits = rev) +
  scale_fill_viridis_c(option = "magma") +
  facet_wrap(~ site_type) +
  labs(
    title = "Mean NO\u2082 by Hour and Day of Week",
    x = "Hour of Day", y = NULL,
    fill = expression(mu*g/m^3)
  ) +
  theme_minimal()
ggsave("outputs/fig_heatmap.png", p_heat, width = 10, height = 4.5, dpi = 300)

# Plot 4: Distribution of Site-Year Means
site_year <- no2_clean %>%
  group_by(site_code, site_type, year) %>%
  summarise(m = mean(value), .groups = "drop")

p_dist <- ggplot(site_year, aes(site_type, m, fill = site_type)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.5) +
  geom_jitter(width = 0.12, alpha = 0.5) +
  labs(
    title = "Site-Year Mean NO\u2082 by Site Type",
    x = NULL, y = expression(NO[2]~(mu*g/m^3))
  ) +
  theme_minimal() + theme(legend.position = "none")
ggsave("outputs/fig_distribution.png", p_dist, width = 6, height = 5, dpi = 300)

# Plot 5: Multi-Year Trend using Stable Sites (2019-2025 complete records)
stable_sites <- coverage %>% filter(capture >= CAPTURE_MIN) %>%
  count(site_code) %>% filter(n == 7) %>% pull(site_code)

trend <- site_year %>% filter(site_code %in% stable_sites) %>%
  group_by(site_type, year) %>%
  summarise(mean_no2 = mean(m), n_sites = n_distinct(site_code), .groups = "drop")

p_trend <- ggplot(trend, aes(year, mean_no2, colour = site_type)) +
  geom_line(linewidth = 1) + geom_point() +
  scale_x_continuous(breaks = 2019:2025) +
  labs(
    title = "NO\u2082 Trend at Sites with Complete Records (2019-2025)",
    x = "Year", y = expression(NO[2]~(mu*g/m^3)), colour = "Site type"
  ) +
  theme_minimal()
ggsave("outputs/fig_trend.png", p_trend, width = 8, height = 5, dpi = 300)

# Probability: chance that an hour exceeds THRESHOLD, worked out per site then averaged
prob_hour <- no2_clean %>%
  group_by(site_code, site_type, daytype, band) %>%
  summarise(p = mean(value > THRESHOLD), .groups = "drop") %>%
  group_by(site_type, daytype, band) %>%
  summarise(p_exceed = mean(p), n_sites = n(), .groups = "drop")

print(prob_hour, n = 20)
write_csv(prob_hour, "outputs/probability_exceed.csv")

# Statistical test: do roadside sites have higher mean NO2 than urban background sites?
# Unit of analysis = one mean per site, so correlated hours are not treated as independent
site_means <- no2_clean %>%
  group_by(site_code, site_type) %>%
  summarise(mean_no2 = mean(value), .groups = "drop")

t_res <- t.test(mean_no2 ~ site_type, data = site_means)
print(t_res)
capture.output(t_res, file = "outputs/t_test.txt")


# Assumption checks for the t-test
# Sample sizes and variances: a variance ratio above 2 means Welch's version is needed
t_checks <- site_means %>% group_by(site_type) %>%
  summarise(n = n(), variance = var(mean_no2), .groups = "drop")
print(t_checks)

# Normality of site means in each group (background has fewer than 30 sites)
sw_road <- shapiro.test(site_means$mean_no2[site_means$site_type == "Roadside"])
sw_bg   <- shapiro.test(site_means$mean_no2[site_means$site_type == "Urban Background"])
print(sw_road); print(sw_bg)


# Non-parametric check, since normality is rejected
w_res <- wilcox.test(mean_no2 ~ site_type, data = site_means)
print(w_res)
capture.output(t_checks, sw_road, sw_bg, w_res, file = "outputs/t_test_checks.txt")

# Model: linear mixed model of site-level means
# One row per site x year x time band x day type, so hours are not treated as independent
model_data <- no2_clean %>%
  group_by(site_code, site_type, year, band, daytype) %>%
  summarise(mean_no2 = mean(value), .groups = "drop")

# site_type interactions let the roadside excess differ by time band and day type
# factor(year) adjusts for the downward trend; (1 | site_code) gives each site its own baseline
model <- lmer(mean_no2 ~ site_type * (band + daytype) + factor(year) + (1 | site_code),
              data = model_data)
print(summary(model))
capture.output(summary(model), file = "outputs/model_summary.txt")

# Roadside minus urban background, estimated for each time band and each day type
contrast_band <- pairs(emmeans(model, ~ site_type | band))
contrast_day  <- pairs(emmeans(model, ~ site_type | daytype))
print(contrast_band)
print(contrast_day)
capture.output(contrast_band, contrast_day, file = "outputs/emmeans_contrasts.txt")

# Model check: residuals vs fitted values, and normal Q-Q plot of residuals
png("outputs/fig_model_check.png", width = 10, height = 4.5, units = "in", res = 300)
par(mfrow = c(1, 2))   # two plots side by side

plot(fitted(model), resid(model), pch = 16, col = rgb(0, 0, 0, 0.3),
     xlab = expression(Fitted~NO[2]~(mu*g/m^3)), ylab = expression(Residual~(mu*g/m^3)),
     main = "Residuals vs fitted")
abline(h = 0, col = "red", lty = 2)

qqnorm(resid(model), pch = 16, col = rgb(0, 0, 0, 0.3),
       main = "Normal Q-Q plot of residuals")
qqline(resid(model), col = "red", lty = 2)

dev.off()

# Record R and package versions used, for reproducibility
pkgs <- c("readr", "dplyr", "tidyr", "lubridate", "ggplot2", "scales", "lme4", "emmeans")
versions <- c(R = R.version.string,
              sapply(pkgs, function(p) as.character(packageVersion(p))))
writeLines(paste(names(versions), versions, sep = ": "), "outputs/session_info.txt")
