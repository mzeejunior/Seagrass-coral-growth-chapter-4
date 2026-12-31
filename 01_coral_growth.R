# Chapter 4: growth and wet weight of coral fragments at Shimoni, Kenya
#
# Input : data/coral_data.csv
# Output: Output/ (tables in coral_results.xlsx, two figures)
#
# Unit of replication: coral tree.

library(tidyverse)
library(lme4)
library(lmerTest)
library(patchwork)
library(writexl)

coral_file <- "data/coral_data.csv"

out_dir <- "Output"
dir.create(out_dir, showWarnings = FALSE)
results  <- list()
site_col <- c(Bare = "#D55E00", Seagrass = "#009E73")

# Welch test on tree means, with the difference and its 95% CI
tree_test <- function(df, value) {
  tm <- df %>%
    group_by(Site, Tree) %>%
    summarise(m = mean(.data[[value]], na.rm = TRUE), .groups = "drop") %>%
    filter(is.finite(m))
  b <- tm$m[tm$Site == "Bare"]; s <- tm$m[tm$Site == "Seagrass"]
  if (length(b) < 2 || length(s) < 2) return(tibble(measure = value, note = "too few trees"))
  tt <- t.test(s, b)
  tibble(measure = value, trees_bare = length(b), trees_seagrass = length(s),
         mean_bare = mean(b), sd_bare = sd(b), mean_seagrass = mean(s), sd_seagrass = sd(s),
         seagrass_minus_bare = mean(s) - mean(b), lo = tt$conf.int[1], hi = tt$conf.int[2],
         t = unname(tt$statistic), df = unname(tt$parameter), p = tt$p.value)
}

coral <- read.csv(coral_file)
stopifnot(ncol(coral) >= 8)
coral <- coral[, 1:8]
names(coral) <- c("Tree", "Position", "Species", "Site", "Date", "Length", "Width", "Weight")
coral <- coral %>%
  mutate(row = row_number(),
         Date = as.Date(Date, format = "%d-%b-%y"),
         Site = factor(str_to_title(str_trim(Site)), levels = c("Bare", "Seagrass")),
         Tree = str_trim(as.character(Tree)),
         Position = str_trim(as.character(Position)),
         across(c(Length, Width, Weight), ~ if_else(.x > 0, as.numeric(.x), NA_real_)),
         Size = Length * Width,
         Fragment = paste(Tree, Position, sep = "_"))
if (any(is.na(coral$Date))) stop("Some dates were not read. Expected a form such as 23-Dec-21.")
if (any(is.na(coral$Site))) stop("Site must be Bare or Seagrass.")
first_day <- min(coral$Date)
last_day  <- max(coral$Date)
years     <- as.numeric(last_day - first_day) / 365.25

# A1. Records per tree and survey ----------------------------------------------------

results$A1_records <- coral %>%
  group_by(Site, Tree, Date) %>%
  summarise(rows = n(), positions = n_distinct(Position), with_length = sum(!is.na(Length)),
            with_weight = sum(!is.na(Weight)), mean_length = mean(Length, na.rm = TRUE),
            mean_size = mean(Size, na.rm = TRUE), .groups = "drop")
trackable <- all(results$A1_records$rows == results$A1_records$positions)
if (!trackable) warning("Position is not unique within tree and date.")

# A2. Growth ---------------------------------------------------------

if (trackable) {
  growth <- coral %>%
    filter(Date %in% c(first_day, last_day)) %>%
    mutate(when = if_else(Date == first_day, "start", "end")) %>%
    select(Site, Tree, Position, Fragment, when, Length, Size) %>%
    pivot_wider(names_from = when, values_from = c(Length, Size)) %>%
    mutate(length_growth = (Length_end - Length_start) / years,
           size_growth   = (Size_end - Size_start) / years)
  results$A2_fragment_growth <- growth
  results$A2_fragments_left <- growth %>%
    group_by(Site, Tree) %>%
    summarise(at_start = sum(!is.na(Length_start)), at_end = sum(!is.na(Length_end)),
              measured_both = sum(!is.na(length_growth)),
              shorter_at_end = sum(length_growth < 0, na.rm = TRUE), .groups = "drop")
} else {
  growth <- coral %>%
    filter(Date %in% c(first_day, last_day)) %>%
    group_by(Site, Tree) %>%
    summarise(length_growth = (mean(Length[Date == last_day], na.rm = TRUE) -
                               mean(Length[Date == first_day], na.rm = TRUE)) / years,
              size_growth = (mean(Size[Date == last_day], na.rm = TRUE) -
                             mean(Size[Date == first_day], na.rm = TRUE)) / years,
              .groups = "drop")
}
results$A2_tree_growth <- growth %>%
  group_by(Site, Tree) %>%
  summarise(across(c(length_growth, size_growth), ~ mean(.x, na.rm = TRUE)),
            .groups = "drop")

final <- filter(coral, Date == last_day)
results$A2_tests <- bind_rows(tree_test(growth, "length_growth"), tree_test(growth, "size_growth"),
                              tree_test(final, "Length") %>% mutate(measure = "Length at the end"),
                              tree_test(final, "Size") %>% mutate(measure = "Size at the end"))

# Mixed model with tree as random effect
mixed <- function(formula, data, label) {
  m <- suppressMessages(lmer(formula, data = data))
  a <- as.data.frame(anova(m))
  v <- as.data.frame(VarCorr(m))
  tibble(model = label, term = rownames(a), F = a$`F value`, num_df = a$NumDF, den_df = a$DenDF,
         p = a$`Pr(>F)`, singular = isSingular(m),
         variances = paste(v$grp, signif(v$vcov, 3), sep = " = ", collapse = "; "))
}
if (trackable) results$A2_mixed_model <-
  mixed(length_growth ~ Site + (1 | Tree), filter(growth, !is.na(length_growth)), "length growth")

# A3. Wet weight at each survey and weight gain ------------------------------------------

wet <- coral %>% filter(!is.na(Weight), !is.na(Size)) %>%
  mutate(Survey = factor(Date), weight_per_area = Weight / Size)
wet_dates <- sort(unique(wet$Date))

results$A3_weight_summary <- wet %>%
  group_by(Date, Site) %>%
  summarise(n = n(), trees = n_distinct(Tree), mean_weight = mean(Weight), sd_weight = sd(Weight),
            mean_per_area = mean(weight_per_area), sd_per_area = sd(weight_per_area), .groups = "drop")
results$A3_weight_tests <- map_dfr(wet_dates, function(d)
  bind_rows(tree_test(filter(wet, Date == d), "Weight"),
            tree_test(filter(wet, Date == d), "weight_per_area")) %>% mutate(date = d, .before = 1))
if (trackable && length(wet_dates) > 1) {
  gain <- wet %>%
    filter(Date %in% range(wet_dates)) %>%
    group_by(Site, Tree, Fragment) %>%
    filter(n() == 2) %>%
    summarise(weight_gain = (Weight[Date == max(Date)] - Weight[Date == min(Date)]) /
                (as.numeric(max(Date) - min(Date)) / 365.25), .groups = "drop")
  results$A3_weight_gain <- tree_test(gain, "weight_gain")
}

# A4. Relation between size and wet weight -----------------------------------------------

coef_table <- function(m, label) {
  cf <- as.data.frame(summary(m)$coefficients)
  tibble(model = label, term = rownames(cf), estimate = cf[, 1], se = cf[, 2], t = cf[, 3],
         p = cf[, 4], r2 = summary(m)$r.squared, n = nobs(m))
}
fit         <- lm(Weight ~ Size * Site, data = wet)
fit_log     <- lm(log(Weight) ~ log(Size) * Site, data = wet)
fit_survey  <- lm(Weight ~ Size * Site * Survey, data = wet)
fit_log_srv <- lm(log(Weight) ~ log(Size) * Site * Survey, data = wet)
largest     <- which.max(wet$Size)
results$A4_models <- bind_rows(
  coef_table(fit, "size x site"),
  coef_table(lm(Weight ~ Size * Site, data = wet[-largest, ]), "size x site, largest fragment removed"),
  coef_table(fit_log, "log size x site"),
  coef_table(fit_survey, "size x site x survey"),
  coef_table(fit_log_srv, "log size x site x survey"))

# A5. Spread of the residuals ----------------------------------------------------------------
# Brown-Forsythe test on residuals in grams and from log-log models
# (proportional scatter), with and without survey in the model.

brown_forsythe <- function(r, g) {
  z <- abs(r - ave(r, g, FUN = median))
  a <- anova(lm(z ~ g))
  tibble(F = a$`F value`[1], df1 = a$Df[1], df2 = a$Df[2], p = a$`Pr(>F)`[1])
}
wet <- mutate(wet, resid_g = resid(fit))
models <- list("grams" = fit, "log" = fit_log, "grams, with survey" = fit_survey,
               "log, with survey" = fit_log_srv)
results$A5_residual_spread <- imap_dfr(models, function(m, label) {
  d <- mutate(wet, res = resid(m), abs_res = abs(res))
  bind_cols(tibble(model = label, sd_bare = sd(d$res[d$Site == "Bare"]),
                   sd_seagrass = sd(d$res[d$Site == "Seagrass"])),
            brown_forsythe(d$res, d$Site),
            tree_test(d, "abs_res") %>% select(any_of(c("t", "df", tree_p = "p"))))
})
results$A5_mean_residual <- wet %>%
  group_by(Date, Site) %>%
  summarise(n = n(), mean_residual_g = mean(resid_g), sd_residual_g = sd(resid_g), .groups = "drop")

# A6. Number of trees needed ----------------------------------------------------------------
# Two-sided two-sample t-test, 5% level, 80% power, with the observed
# standard deviation among trees.

tree_growth <- growth %>%
  group_by(Site, Tree) %>%
  summarise(rate = mean(length_growth, na.rm = TRUE), .groups = "drop")
tree_sd <- sqrt(mean(tapply(tree_growth$rate, tree_growth$Site, var)))
obs_dif <- abs(diff(tapply(tree_growth$rate, tree_growth$Site, mean)))
results$A6_trees_needed <- tibble(
  quantity = c("smallest difference detectable with 3 trees per habitat (cm per year)",
               "trees per habitat to detect the observed difference",
               "trees per habitat to detect 1 cm per year"),
  value = c(power.t.test(n = 3, sd = tree_sd, power = 0.8)$delta,
            power.t.test(delta = obs_dif, sd = tree_sd, power = 0.8)$n,
            power.t.test(delta = 1, sd = tree_sd, power = 0.8)$n))

# Coral figures ---------------------------------------------------------------------------

theme_ch4 <- theme_bw(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.title = element_blank(),
        legend.position = "bottom", plot.title = element_text(size = 11, face = "bold"))

tree_length <- coral %>%
  group_by(Site, Tree, Date) %>%
  summarise(Length = mean(Length, na.rm = TRUE), .groups = "drop")
p_length <- ggplot(tree_length, aes(Date, Length, colour = Site, group = Tree)) +
  geom_line(linewidth = 0.7) + geom_point(size = 2) +
  scale_colour_manual(values = site_col) +
  scale_x_date(breaks = sort(unique(coral$Date)), date_labels = "%b\n%Y") +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(title = "(a)", x = NULL, y = "Mean fragment length per tree (cm)") + theme_ch4

p_rate <- ggplot(growth, aes(Tree, length_growth, colour = Site)) +
  geom_point(alpha = 0.6, size = 1.8, na.rm = TRUE,
             position = position_jitter(width = 0.12, height = 0, seed = 1)) +
  stat_summary(fun = mean, geom = "crossbar", width = 0.5, linewidth = 0.3, colour = "black",
               na.rm = TRUE) +
  facet_grid(~ Site, scales = "free_x", space = "free_x") +
  scale_colour_manual(values = site_col, guide = "none") +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(title = "(b)", x = "Coral tree", y = "Growth rate (cm per year)") + theme_ch4
fig_growth <- p_length + p_rate + plot_layout(guides = "collect") &
  theme(legend.position = "bottom")
ggsave(file.path(out_dir, "Figure_coral_growth.png"), fig_growth, width = 8.5, height = 4.3, dpi = 600)

wet <- mutate(wet, fitted_g = fitted(fit_survey), resid_g = resid(fit_survey),
              survey_lab = factor(format(Date, "%b %Y"), levels = format(wet_dates, "%b %Y")))
shapes <- setNames(c(16, 2)[seq_along(wet_dates)], levels(wet$survey_lab))
p_weight <- ggplot(wet, aes(Size, Weight, colour = Site, shape = survey_lab, linetype = survey_lab)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 0.7) +
  scale_x_log10() + scale_y_log10() +
  scale_colour_manual(values = site_col) + scale_shape_manual(values = shapes) +
  labs(title = "(a)", x = expression("Fragment size (" * cm^2 * ", log scale)"),
       y = "Wet weight (g, log scale)") +
  guides(shape = guide_legend(override.aes = list(colour = "grey30")), linetype = guide_legend()) +
  theme_ch4
p_resid <- ggplot(wet, aes(fitted_g, resid_g, colour = Site, shape = survey_lab)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_point(alpha = 0.7, show.legend = FALSE) +
  facet_wrap(~ Site) +
  scale_colour_manual(values = site_col) + scale_shape_manual(values = shapes) +
  labs(title = "(b)", x = "Fitted wet weight (g)", y = "Residual (g)") + theme_ch4
fig_weight <- p_weight + p_resid + plot_layout(guides = "collect", widths = c(1, 1.3)) &
  theme(legend.position = "bottom")
ggsave(file.path(out_dir, "Figure_size_weight.png"), fig_weight, width = 9.5, height = 4.5, dpi = 600)

# Save ------------------------------------------------------------------------------------------

write_xlsx(results, file.path(out_dir, "coral_results.xlsx"))
writeLines(capture.output(sessionInfo(), citation(), citation("lme4"), citation("lmerTest"),
                          citation("ggplot2")),
           file.path(out_dir, "sessionInfo_coral_results.txt"))
message("Done")
