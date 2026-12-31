# Chapter 4: pH, dissolved oxygen, temperature and light at Shimoni, Kenya
#
# Input : data/water_data.csv
# Output: Output/ (tables in water_results.xlsx, two figures)
#
# Unit of replication: day.

library(tidyverse)
library(lubridate)
library(nlme)
library(patchwork)
library(writexl)

water_file <- "data/water_data.csv"

out_dir <- "Output"
dir.create(out_dir, showWarnings = FALSE)
results  <- list()
site_col <- c(Bare = "#D55E00", Seagrass = "#009E73")

theme_ch4 <- theme_bw(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.title = element_blank(),
        legend.position = "bottom", plot.title = element_text(size = 11, face = "bold"))

# Same quality control as Chapter 3: first 24 h and last 2 h of each
# deployment removed, range and spike tests, and pH and DO of the seagrass
# logger removed from 3 April 2023 (sensor fault).

lux_per_lumft2 <- 10.7639

water <- read.csv(water_file, fileEncoding = "latin1") %>%
  transmute(time = mdy_hm(DateTime, tz = "Africa/Nairobi"),
            Site = factor(str_to_title(str_trim(Ecosystem)), levels = c("Bare", "Seagrass")),
            pH = as.numeric(pH), DO = as.numeric(DO.mg.l),
            Temperature = as.numeric(Temperature),
            Light = as.numeric(Intensity.lum.ft.) * lux_per_lumft2) %>%
  filter(!is.na(time), !is.na(Site)) %>%
  mutate(period = case_when(time < ymd("2023-05-01", tz = "Africa/Nairobi") ~ "Growth site, Feb to Apr 2023",
                            time > ymd("2023-06-15", tz = "Africa/Nairobi") ~ "Shallow site, Jun to Jul 2023")) %>%
  filter(!is.na(period)) %>%
  arrange(period, Site, time) %>%
  distinct(period, Site, time, .keep_all = TRUE)

despike <- function(x, thr) {
  ok <- which(!is.na(x))
  if (length(ok) >= 5) x[ok[abs(x[ok] - runmed(x[ok], 5, endrule = "median")) > thr]] <- NA
  x
}
clean <- water %>%
  group_by(period, Site) %>%
  mutate(edge = time < min(time) + hours(24) | time > max(time) - hours(2),
         across(c(pH, DO, Temperature, Light), ~ replace(.x, edge, NA)),
         pH = despike(replace(pH, which(pH < 7 | pH > 9), NA), 0.2),
         DO = despike(replace(DO, which(DO < 0 | DO > 20), NA), 3),
         Temperature = despike(replace(Temperature, which(Temperature < 20 | Temperature > 38), NA), 2)) %>%
  ungroup() %>%
  select(-edge)
fault <- clean$Site == "Seagrass" & clean$period == "Growth site, Feb to Apr 2023" &
  clean$time >= ymd("2023-04-03", tz = "Africa/Nairobi")
clean_all <- clean
clean$pH[fault] <- NA
clean$DO[fault] <- NA

vars <- c("pH", "DO", "Temperature", "Light")
describe <- function(df) {
  df %>%
    pivot_longer(all_of(vars), names_to = "variable") %>%
    filter(!is.na(value)) %>%
    group_by(period, variable, Site) %>%
    summarise(n = n(), mean = mean(value), sd = sd(value), min = min(value), max = max(value),
              range = max - min, .groups = "drop")
}
results$B1_summary <- describe(clean)
results$B1_with_fault <- describe(clean_all) %>%
  filter(period == "Growth site, Feb to Apr 2023", variable %in% c("pH", "DO"))

# Paired daily differences, GLS with AR(1) errors
daily <- function(df) {
  df %>%
    mutate(date = as_date(time), Light = if_else(hour(time) %in% 6:17, Light, NA_real_)) %>%
    pivot_longer(all_of(vars), names_to = "variable") %>%
    filter(!is.na(value)) %>%
    group_by(period, variable, Site, date) %>%
    summarise(n = n(), mean = mean(value), min = min(value), max = max(value),
              range = max - min, .groups = "drop") %>%
    filter(n >= if_else(variable == "Light", 38, 77)) %>%
    pivot_longer(c(mean, min, max, range), names_to = "metric") %>%
    select(-n) %>%
    pivot_wider(names_from = Site, values_from = value) %>%
    filter(!is.na(Bare), !is.na(Seagrass)) %>%
    mutate(d = Seagrass - Bare)
}
paired_gls <- function(df) {
  df <- arrange(df, date) %>% mutate(day = as.integer(date - min(date)) + 1L)
  g <- tryCatch(gls(d ~ 1, correlation = corAR1(form = ~ day), data = df), error = function(e) NULL)
  ci <- if (is.null(g)) NULL else tryCatch(intervals(g, which = "coef")$coef, error = function(e) NULL)
  tibble(days = nrow(df), mean_bare = mean(df$Bare), mean_seagrass = mean(df$Seagrass),
         mean_difference = mean(df$d), gls_estimate = if (is.null(ci)) NA else ci[1, 2],
         lo = if (is.null(ci)) NA else ci[1, 1], hi = if (is.null(ci)) NA else ci[1, 3],
         p = if (is.null(g)) NA else summary(g)$tTable[1, 4],
         phi = if (is.null(g)) NA else unname(coef(g$modelStruct$corStruct, unconstrained = FALSE)),
         days_seagrass_higher = sum(df$d > 0))
}
run_paired <- function(df) daily(df) %>%
  group_by(period, variable, metric) %>% group_modify(~ paired_gls(.x)) %>% ungroup()
results$B2_paired_daily <- run_paired(clean)
results$B2_with_fault <- run_paired(clean_all) %>%
  filter(period == "Growth site, Feb to Apr 2023", variable %in% c("pH", "DO"))

# Light in the first 14 days of each deployment, before fouling builds up
results$B3_light_first_14_days <- clean %>%
  group_by(period) %>%
  filter(as_date(time) < min(as_date(time[!is.na(Light)])) + 15) %>%
  ungroup() %>%
  run_paired() %>%
  filter(variable == "Light", metric %in% c("mean", "max"))

# Water figures: daily mean (line) and daily range (band) for the growth
# site, all readings for the shorter shallow-site record

var_lab <- c(pH = "pH", DO = "DO (mg/L)", Temperature = "Temperature (°C)",
             Light = "Daytime light (lux)")
growth_days <- clean %>%
  filter(period == "Growth site, Feb to Apr 2023") %>%
  mutate(date = as_date(time), Light = if_else(hour(time) %in% 6:17, Light, NA_real_)) %>%
  pivot_longer(all_of(vars), names_to = "variable") %>%
  filter(!is.na(value)) %>%
  group_by(variable, Site, date) %>%
  filter(n() >= if_else(first(variable) == "Light", 38, 77)) %>%
  summarise(mean = mean(value), lo = min(value), hi = max(value), .groups = "drop") %>%
  mutate(variable = factor(var_lab[variable], levels = var_lab))
fault_box <- tibble(variable = factor(var_lab[c("pH", "DO")], levels = var_lab),
                    xmin = as.Date("2023-04-03"), xmax = max(growth_days$date))
fig_site <- ggplot(growth_days, aes(date)) +
  geom_rect(data = fault_box, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = "grey90") +
  geom_ribbon(data = filter(growth_days, variable != var_lab["Light"]),
              aes(ymin = lo, ymax = hi, fill = Site), alpha = 0.25) +
  geom_line(aes(y = mean, colour = Site), linewidth = 0.7) +
  facet_wrap(~ variable, ncol = 1, scales = "free_y", strip.position = "left") +
  scale_colour_manual(values = site_col) + scale_fill_manual(values = site_col) +
  scale_x_date(date_labels = "%d %b", expand = expansion(mult = 0.01)) +
  labs(x = NULL, y = NULL) + theme_ch4 +
  theme(strip.placement = "outside", strip.background = element_blank())
ggsave(file.path(out_dir, "Figure_water_growth_site.png"), fig_site, width = 7.5, height = 8, dpi = 600)

shallow <- clean %>% filter(period == "Shallow site, Jun to Jul 2023")
if (nrow(shallow) > 0) {
  shallow_lab <- c(Bare = "Shallow bare", Seagrass = "Deeper seagrass")
  shallow_var <- c(pH = "pH, difference from\nthe mean of each logger", DO = "DO (mg/L)",
                   Temperature = "Temperature (°C)", Light = "Light (lux)")
  shallow <- shallow %>%
    group_by(Site) %>% mutate(pH = pH - mean(pH, na.rm = TRUE)) %>% ungroup() %>%
    pivot_longer(all_of(vars), names_to = "variable") %>%
    mutate(variable = factor(shallow_var[variable], levels = shallow_var),
           Site = factor(shallow_lab[as.character(Site)], levels = shallow_lab)) %>%
    filter(!is.na(value))
  fig_shallow <- ggplot(shallow, aes(time, value, colour = Site)) +
    geom_line(linewidth = 0.4, alpha = 0.85) +
    facet_wrap(~ variable, ncol = 1, scales = "free_y", strip.position = "left") +
    scale_colour_manual(values = setNames(unname(site_col), shallow_lab)) +
    scale_x_datetime(date_labels = "%d %b", expand = expansion(mult = 0.01)) +
    labs(x = NULL, y = NULL) + theme_ch4 +
    theme(strip.placement = "outside", strip.background = element_blank())
  ggsave(file.path(out_dir, "Figure_water_shallow_site.png"), fig_shallow, width = 7.5, height = 8, dpi = 600)
}

# Save ------------------------------------------------------------------------------------------

write_xlsx(results, file.path(out_dir, "water_results.xlsx"))
writeLines(capture.output(sessionInfo()),
           file.path(out_dir, "sessionInfo_water_results.txt"))
message("Done")
