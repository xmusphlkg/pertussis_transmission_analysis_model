#!/usr/bin/env Rscript
## Figure 1: global context, policy-diverse country profiles, and baseline burden ----------------------
## Layout: (A) Regional incidence trends | (B) Country profile summary table
##         (C) Historical vs projected baseline scatter | (D) Baseline burden forest plot

args <- commandArgs(FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
script_dir <- if (length(file_arg) > 0) dirname(normalizePath(file_arg[[1]])) else file.path(getwd(), "scripts_R")
source(file.path(script_dir, "10_shared.R"))

suppressPackageStartupMessages({

  library(ggrepel)
})

required_columns <- function(df, cols, dataset_name) {
  missing_cols <- setdiff(cols, names(df))
  if (length(missing_cols) > 0) {
    stop(
      dataset_name, " is missing required column(s): ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(df)
}

positive_rate <- function(x) {
  is.finite(x) & !is.na(x) & x > 0
}

allow_figure1_deterministic_fallback <- Sys.getenv("PERTUSSIS_ALLOW_FIGURE1_DETERMINISTIC_FALLBACK") == "1"

## Panel A: WHO Regional Reported Incidence Context ----------------------
## Section: Panel A.
## Purpose: WHO Regional Reported Incidence Context.

selected_regions <- c("Western Pacific Region", "South-East Asia Region",
                      "European Region", "Region of the Americas", "African Region")

regional_incidence <- readr::read_csv(
  model_path("data", "processed", "who_pertussis_region_incidence.csv"),
  show_col_types = FALSE
) %>%
  required_columns(
    c("region", "year", "reported_incidence_per_million"),
    "WHO regional incidence input"
  ) %>%
  mutate(reported_incidence_per_100k = reported_incidence_per_million / 10)

regional_focus <- regional_incidence %>%
  filter(region == "Global" | region %in% selected_regions) %>%
  mutate(region = factor(region, levels = c("Global", selected_regions)))

regional_other <- regional_incidence %>%
  filter(!(region == "Global" | region %in% selected_regions))

region_short <- c(
  "Global" = "Global", "Western Pacific Region" = "WPR",
  "South-East Asia Region" = "SEAR", "European Region" = "EUR",
  "Region of the Americas" = "AMR", "African Region" = "AFR"
)

regional_focus_latest <- regional_focus %>%
  group_by(region) %>%
  filter(positive_rate(reported_incidence_per_100k)) %>%
  slice_max(year, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  mutate(region_label = region_short[as.character(region)])

p1a <- ggplot(regional_other %>% filter(positive_rate(reported_incidence_per_100k)),
              aes(year, reported_incidence_per_100k, group = region)) +
  geom_line(linewidth = 0.3, colour = "#D9D9D9") +
  geom_line(
    data = regional_focus %>% filter(positive_rate(reported_incidence_per_100k)),
    aes(colour = region), linewidth = 0.55
  ) +
  geom_point(data = regional_focus_latest, aes(colour = region), size = 1.2) +
  geom_text_repel(
    data = regional_focus_latest,
    aes(label = region_label, colour = region),
    size = 2.0, fontface = "bold", nudge_x = 0.5,
    segment.size = 0.2, segment.colour = "#999999",
    direction = "y", hjust = 0, show.legend = FALSE
  ) +
  scale_colour_manual(values = region_colours, guide = "none") +
  scale_x_continuous(breaks = seq(2000, 2024, by = 4),
                     expand = expansion(mult = c(0.01, 0.12))) +
  scale_y_log10(breaks = c(0.3, 1, 3, 10, 30),
                labels = label_number(accuracy = 0.1)) +
  coord_cartesian(xlim = c(2000, 2025), ylim = c(0.25, 50)) +
  labs(x = "Year", y = "Reported incidence\nper 100,000/year (log)") +
  theme_nature()

## Panel B: policy-diverse country profile summary (compact table-style) ----------------------
## Section: Panel B.
## Purpose: policy-diverse country profile summary (compact table-style).

profile_inputs <- readr::read_csv(
  model_path("data", "processed", "country_profile_inputs.csv"),
  show_col_types = FALSE
) %>%
  required_columns(
    c("config_key", "routine_dose_count", "adolescent_booster", "maternal_program"),
    "Country profile input"
  ) %>%
  transmute(country = config_key, routine_dose_count, adolescent_booster, maternal_program)

profile_basis <- readr::read_csv(
  model_path("outputs/model_tables", "country_profile_table.csv"),
  show_col_types = FALSE
) %>%
  required_columns(
    c("country", "total_population", "observed_mean_annual_reported_incidence_per_100k"),
    "Country profile table"
  ) %>%
  mutate(country = stringr::str_replace_all(country, " ", "_")) %>%
  select(country, total_population, observed_mean_annual_reported_incidence_per_100k) %>%
  left_join(profile_inputs, by = "country") %>%
  left_join(
    baseline %>% select(country, resistant_fraction_start),
    by = "country"
  ) %>%
  mutate(
    who_region_short = case_when(
      country %in% c("Australia", "China", "Japan", "New_Zealand") ~ "WPR",
      country == "Thailand" ~ "SEAR",
      country %in% c("Sweden", "United_Kingdom") ~ "EUR",
      country %in% c("United_States", "Brazil") ~ "AMR",
      country == "South_Africa" ~ "AFR",
      TRUE ~ "Other"
    ),
    population_m = total_population / 1e6,
    booster_sig = case_when(
      coalesce(maternal_program, FALSE) & coalesce(adolescent_booster, FALSE) ~ "M+A",
      coalesce(maternal_program, FALSE) ~ "M",
      coalesce(adolescent_booster, FALSE) ~ "A",
      TRUE ~ "\u2014"
    ),
    country_label = factor(format_country(country), levels = levels(baseline$country_burden_order))
  )

profile_long <- profile_basis %>%
  transmute(
    country_label,
    region = coalesce(who_region_short, "Other"),
    population_m = number(population_m, accuracy = 0.1),
    reported_incidence = number(observed_mean_annual_reported_incidence_per_100k, accuracy = 0.1),
    starting_resistance = percent(resistant_fraction_start, accuracy = 0.1),
    schedule = paste0(coalesce(as.character(routine_dose_count), "?"), "d ", booster_sig)
  ) %>%
  pivot_longer(-country_label, names_to = "metric_key", values_to = "value") %>%
  mutate(
    metric_key = factor(
      metric_key,
      levels = c("region", "population_m", "reported_incidence", "starting_resistance", "schedule")
    ),
    value = coalesce(value, "NA"),
    fill_group = if_else(metric_key == "region", value, "Neutral"),
    text_colour = if_else(metric_key == "region", "white", "black")
  )

p1b <- ggplot(profile_long, aes(metric_key, country_label)) +
  geom_tile(aes(fill = fill_group), colour = "white", linewidth = 0.28) +
  geom_text(aes(label = value, colour = text_colour), size = 2.0, lineheight = 0.82) +
  scale_fill_manual(
    values = region_short_colours,
    guide = "none"
  ) +
  scale_colour_identity(guide = "none") +
  scale_x_discrete(
    position = "top",
    labels = c(
      region = "Region",
      population_m = "Population\n(M)",
      reported_incidence = "Reported\nincidence",
      starting_resistance = "Start\nresistance",
      schedule = "Vaccination\nschedule"
    )
  ) +
  labs(x = NULL, y = NULL) +
  theme_nature(base_size = 6) +
  theme(
    axis.text.x = element_text(face = "bold", lineheight = 0.82),
    axis.text.y = element_text(size = 6.0),
    panel.grid = element_blank(),
    plot.margin = margin(2, 4, 2, 2)
  )

## Panel C: Historical reported incidence vs projected baseline ----------------------
## Section: Panel C.
## Purpose: Historical reported incidence vs projected baseline.

p1c_data <- baseline %>%
  filter(
    positive_rate(observed_mean_annual_reported_incidence_per_100k),
    positive_rate(annualized_reported_cases_per_100k)
  ) %>%
  transmute(
    country,
    observed_incidence_per_100k = observed_mean_annual_reported_incidence_per_100k,
    modeled_incidence_per_100k = annualized_reported_cases_per_100k,
    resistant_fraction_start,
    resistance_timeline_iso3
  )

p1c <- p1c_data %>%
  ggplot(aes(observed_incidence_per_100k, modeled_incidence_per_100k)) +
  geom_abline(slope = 1, intercept = 0, linewidth = 0.3, linetype = "dashed", colour = "#7F7F7F") +
  geom_point(aes(fill = resistant_fraction_start), shape = 21, size = 2.8,
             stroke = 0.3, colour = "black") +
  geom_text_repel(
    aes(label = resistance_timeline_iso3),
    size = 2.0, segment.size = 0.2, segment.colour = "#AAAAAA",
    max.overlaps = 15
  ) +
  scale_x_log10(breaks = c(0.1, 1, 3, 10, 30, 100),
                labels = label_number(accuracy = 0.1)) +
  scale_y_log10(breaks = c(0.1, 1, 3, 10, 30, 100),
                labels = label_number(accuracy = 0.1)) +
  scale_fill_resistance_fraction(
    breaks = seq(0, 1, by = 0.2),
    limits = c(0, 1),
    labels = percent_format(accuracy = 1)
  ) +
  coord_equal(xlim = c(0.08, 250), ylim = c(0.08, 250)) +
  labs(
    x = "Historical observed reported incidence\nper 100,000/year",
    y = "Projected baseline reported incidence\nper 100,000/year, 2025-2050",
    fill = "Starting resistance"
  ) +
  theme_nature() +
  theme(legend.position = c(0.98, 0.02),
        legend.title.position = "top",
        legend.justification = c(1, 0),
        legend.direction = "horizontal",
        legend.key.width = unit(0.8, "cm"),
        legend.key.height = unit(0.25, "cm"))

## Panel D: Baseline burden forest plot with validated posterior intervals ----------------------
## Section: Panel D.
## Purpose: Baseline burden forest plot with validated posterior intervals.

# Load conditional posterior predictive intervals. Prefer the combined posterior-predictive
# interval after the stochastic overlay has been scaled to the multi-year
# analysis horizon; this preserves a visible interval without imposing the
# identical single-year multiplicative width that made the earlier panel look
# suspiciously uniform.
.read_intervals_file <- function(path_without_suffix) {
  parquet_path <- paste0(path_without_suffix, ".parquet")
  csv_path <- paste0(path_without_suffix, ".csv")
  if (file.exists(parquet_path) && requireNamespace("arrow", quietly = TRUE)) {
    return(arrow::read_parquet(parquet_path))
  }
  if (file.exists(csv_path)) {
    return(readr::read_csv(csv_path, show_col_types = FALSE))
  }
  return(tibble())
}

load_burden_intervals <- function(path_without_suffix, value_col, low_col, high_col) {
  if (!use_bayesian_posterior_outputs) {
    if (allow_figure1_deterministic_fallback) {
      return(tibble())
    }
    stop(
      "Figure 1 figure rendering requires validated Bayesian posterior outputs. ",
      "Run `make bayesian`/`make extended-diagnostics`, or set ",
      "PERTUSSIS_ALLOW_FIGURE1_DETERMINISTIC_FALLBACK=1 for exploratory deterministic rendering.",
      call. = FALSE
    )
  }

  df <- .read_intervals_file(path_without_suffix)
  if (nrow(df) == 0) {
    return(tibble())
  }

  required_columns(df, c("country", "outcome", value_col, low_col, high_col), basename(path_without_suffix))

  interval_data <- df %>%
    filter(outcome %in% c("annualized_infections_per_100k",
                          "annualized_reported_cases_per_100k",
                          "annualized_infant_cases_per_100k")) %>%
    transmute(
      country = stringr::str_replace_all(country, " ", "_"),
      metric = factor(metric_labels[outcome],
                      levels = c("Reported cases", "Infant cases", "All infections")),
      value = .data[[value_col]],
      ci_low = .data[[low_col]],
      ci_high = .data[[high_col]]
    ) %>%
    filter(positive_rate(value), positive_rate(ci_low), positive_rate(ci_high))

  if (nrow(interval_data) == 0 && !allow_figure1_deterministic_fallback) {
    stop(
      "Figure 1 interval source data contain no positive burden interval rows: ",
      basename(path_without_suffix),
      call. = FALSE
    )
  }
  interval_data
}

load_required_burden_intervals <- function() {
  overlay_intervals <- load_burden_intervals(
    model_path("outputs", "summaries", "bayesian_stochastic_overlay_intervals_summary"),
    "combined_median",
    "combined_credible_interval_low",
    "combined_credible_interval_high"
  )
  if (nrow(overlay_intervals) > 0) {
    return(overlay_intervals)
  }

  parameter_intervals <- load_burden_intervals(
    model_path("outputs", "summaries", "bayesian_uncertainty_intervals_summary"),
    "posterior_median",
    "credible_interval_low",
    "credible_interval_high"
  )
  if (nrow(parameter_intervals) > 0 || allow_figure1_deterministic_fallback) {
    return(parameter_intervals)
  }

  stop(
    "Figure 1 figure rendering requires Bayesian burden interval source data. ",
    "Expected bayesian_stochastic_overlay_intervals_summary or ",
    "bayesian_uncertainty_intervals_summary under outputs/summaries/. Set ",
    "PERTUSSIS_ALLOW_FIGURE1_DETERMINISTIC_FALLBACK=1 only for exploratory deterministic rendering.",
    call. = FALSE
  )
}

burden_intervals <- load_required_burden_intervals()

# Use Bayesian posterior median + CrI if available; otherwise fall back only when explicitly requested.
if (nrow(burden_intervals) > 0) {
  burden_data <- burden_intervals %>%
    inner_join(
      baseline %>% select(country, country_burden_order),
      by = "country"
    )
} else {
  if (!allow_figure1_deterministic_fallback) {
    stop(
      "Figure 1 deterministic burden fallback is disabled for figure rendering.",
      call. = FALSE
    )
  }
  burden_data <- baseline %>%
    select(country_burden_order, country, annualized_infections_per_100k,
           annualized_reported_cases_per_100k, annualized_infant_cases_per_100k) %>%
    pivot_longer(c(annualized_infections_per_100k, annualized_reported_cases_per_100k,
                   annualized_infant_cases_per_100k),
                 names_to = "metric", values_to = "value") %>%
    mutate(metric = factor(
      metric_labels[metric],
      levels = c("Reported cases", "Infant cases", "All infections")
    ))
}

burden_interval_data <- burden_data %>%
  filter("ci_low" %in% names(.), metric %in% c("Infant cases", "All infections"))

p1d <- ggplot(burden_data, aes(value, country_burden_order, colour = metric, shape = metric)) +
     {if (nrow(burden_interval_data) > 0)
       geom_errorbar(data = burden_interval_data,
                     aes(xmin = ci_low, xmax = ci_high),
                     width = 0.3, linewidth = 0.3, alpha = 0.5,
                     orientation = "y",
                     position = position_dodge(width = 0.4))
     } +
     geom_point(size = 2.0, stroke = 0.3,
                position = position_dodge(width = 0.4)) +
     scale_x_log10(breaks = c(1, 10, 100, 1000, 10000),
                   labels = label_comma()) +
     scale_y_discrete(expand = expansion(add = c(0.5, 1.5))) +
     scale_colour_manual(values = metric_colours) +
     scale_shape_manual(values = c(
          "Reported cases" = 17,
          "Infant cases" = 15,
          "All infections" = 16
     )) +
     labs(x = "Annualized baseline incidence per 100,000,\n2025-2050", y = NULL,
          colour = NULL, shape = NULL) +
     theme_nature() +
     theme(legend.position = c(0.5, 1),
           legend.direction = "horizontal",
           legend.justification = c(0.5, 0.8))

## Compose Figure 1 ----------------------
## Section: figure assembly.
## Purpose: Compose Figure 1.

figure1 <- p1a + p1b + p1c + p1d +
  plot_layout(heights = c(1.0, 1.0), widths = c(1.15, 1)) +
  plot_annotation(tag_levels = "A") &
  theme(plot.margin = margin(4, 4, 4, 4))

save_main_figure(figure1, "figure_1_baseline_heterogeneity", height = 6.5)
cat("Figure 1 saved.\n")
