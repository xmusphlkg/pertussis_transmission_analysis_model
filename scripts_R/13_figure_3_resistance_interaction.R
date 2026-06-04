#!/usr/bin/env Rscript
## Figure 3: Macrolide Resistance and Vaccine Transmission Blocking (Redesigned) ----------------------
## Layout: 6-panel composite figure
##   (A) Resistance takeover dynamics — early transition (10 yr), all countries
##   (B) Fitness-dependent resistance speed — how fitness_R affects takeover
##   (C) Resistance scenario burden — all countries, slope graph
##   (D) Country-specific VE_inf benefit — clustered bars plus fitness interval
##   (E) Fitness × VE_inf smoothed surface — end resistant fraction (annotated)
##   (F) Fitness × VE_inf smoothed surface — infant burden (annotated)

args <- commandArgs(FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
script_dir <- if (length(file_arg) > 0) dirname(normalizePath(file_arg[[1]])) else file.path(getwd(), "scripts_R")
source(file.path(script_dir, "10_shared.R"))

suppressPackageStartupMessages({
  library(ggridges)
  library(ggrepel)
  library(cowplot)
  library(RColorBrewer)
})

figure3_tables_dir <- model_path("outputs", "tables")
dir.create(figure3_tables_dir, recursive = TRUE, showWarnings = FALSE)

figure3a_data_path <- file.path(figure3_tables_dir, "figure3a_resistance_takeover_curves.csv")
figure3b_data_path <- file.path(figure3_tables_dir, "figure3b_fitness_takeover_intervals.csv")
figure3_start_year <- min(resistance_summary$calendar_start_year, na.rm = TRUE)
figure3_time_window_years <- 10
figure3_end_year <- figure3_start_year + figure3_time_window_years

read_saved_panel_data <- function(path, panel_name) {
  if (!file.exists(path)) {
    stop(
      "Missing saved Figure 3 ", panel_name, " panel data at ", path,
      ". Regenerate once with the simulation output available."
    )
  }
  readr::read_csv(path, show_col_types = FALSE)
}

ensure_panel_plot_year <- function(panel_data) {
  if (!("plot_year" %in% names(panel_data))) {
    panel_data <- panel_data %>%
      mutate(plot_year = figure3_start_year + year)
  } else {
    panel_data <- panel_data %>%
      mutate(plot_year = if_else(is.na(plot_year), figure3_start_year + year, as.numeric(plot_year)))
  }
  panel_data
}

build_panel3a_data <- function(resistance_sim) {
  resistance_sim %>%
    filter(scenario == "country_timeline") %>%
    mutate(
      country_label = factor(format_country(country), levels = country_label_levels),
      year = time / 365,
      plot_year = figure3_start_year + year
    ) %>%
    group_by(year, plot_year, country_label) %>%
    summarise(
      resistant_infections = sum(if_else(strain == "resistant", total_infection_rate_per_day, 0)),
      total_infections = sum(total_infection_rate_per_day),
      .groups = "drop"
    ) %>%
    mutate(
      country_label = as.character(country_label),
      country_code = unname(country_codes[stringr::str_replace_all(country_label, " ", "_")]),
      resistant_fraction = resistant_infections / pmax(total_infections, 1e-9)
    ) %>%
    filter(year <= figure3_time_window_years) %>%
    arrange(country_label, year) %>%
    select(year, plot_year, country_label, country_code, resistant_fraction)
}

load_panel3a_data <- function() {
  resistance_sim <- read_model_table_optional(model_path("outputs", "simulations", "resistance_scenarios"))
  if (nrow(resistance_sim) > 0) {
    panel_data <- build_panel3a_data(resistance_sim)
    readr::write_csv(panel_data, figure3a_data_path)
    return(panel_data)
  }
  read_saved_panel_data(figure3a_data_path, "A")
}

build_panel3b_data <- function(fitness_sim) {
  fitness_sim %>%
    mutate(
      country_label = factor(format_country(country), levels = country_label_levels),
      year = time / 365,
      plot_year = figure3_start_year + year,
      fitness_label = factor(
        scenario,
        levels = c(
          "moderate_cost_f0.85", "mild_cost_f0.90", "near_neutral_f0.95",
          "neutral_f1.00", "mild_advantage_f1.05",
          "moderate_advantage_f1.10", "strong_advantage_f1.15"
        ),
        labels = c("0.85", "0.90", "0.95", "1.00", "1.05", "1.10", "1.15")
      )
    ) %>%
    group_by(year, plot_year, country_label, fitness_label) %>%
    summarise(
      resistant_infections = sum(if_else(strain == "resistant", total_infection_rate_per_day, 0)),
      total_infections = sum(total_infection_rate_per_day),
      .groups = "drop"
    ) %>%
    mutate(resistant_fraction = resistant_infections / pmax(total_infections, 1e-9)) %>%
    filter(year <= figure3_time_window_years, !is.na(fitness_label)) %>%
    group_by(year, plot_year, fitness_label) %>%
    summarise(
      median_frac = median(resistant_fraction, na.rm = TRUE),
      q025 = interval_quantile(resistant_fraction, 0.025),
      q975 = interval_quantile(resistant_fraction, 0.975),
      q25 = interval_quantile(resistant_fraction, 0.25),
      q75 = interval_quantile(resistant_fraction, 0.75),
      .groups = "drop"
    ) %>%
    mutate(fitness_label = as.character(fitness_label)) %>%
    arrange(fitness_label, year)
}

load_panel3b_data <- function() {
  fitness_sim <- read_model_table_optional(model_path("outputs", "simulations", "resistance_fitness_sensitivity"))
  if (nrow(fitness_sim) > 0) {
    panel_data <- build_panel3b_data(fitness_sim)
    readr::write_csv(panel_data, figure3b_data_path)
    return(panel_data)
  }
  read_saved_panel_data(figure3b_data_path, "B")
}

## Panel A: Resistance Takeover Dynamics — calendar-year transition window ----------------------
## Shows how quickly resistance dominates, differentiated by starting prevalence
## Section: Panel A.

resistance_ts <- load_panel3a_data() %>%
  ensure_panel_plot_year() %>%
  mutate(country_label = factor(country_label, levels = country_label_levels))

p3a <- ggplot(resistance_ts, aes(plot_year, resistant_fraction, colour = country_label)) +
  geom_line(linewidth = 0.6, alpha = 0.85) +
  geom_point(data = resistance_ts %>% filter(year == min(year)),
             size = 1.5, alpha = 0.9) +
  geom_hline(yintercept = 0.5, linetype = "dotted", linewidth = 0.25, colour = "grey50") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = c(0, 0.25, 0.5, 0.75, 1.0)) +
  scale_x_continuous(
    breaks = seq(figure3_start_year, figure3_end_year, by = 2),
    labels = function(x) as.character(round(x))
  ) +
  coord_cartesian(ylim = c(0, 1.02), xlim = c(figure3_start_year, figure3_end_year)) +
  scale_colour_manual(values = country_colours, limits = country_label_levels, guide = "none") +
  labs(x = "Calendar year", y = "Resistant fraction") +
  theme_nature()

## Panel B: Fitness-Dependent Resistance Speed ----------------------
## Shows how resistant-strain fitness affects takeover speed (all countries)
## Section: Panel B.

fitness_ts_agg <- load_panel3b_data() %>%
  ensure_panel_plot_year() %>%
  mutate(
    fitness_label = sprintf("%.2f", as.numeric(fitness_label)),
    fitness_label = factor(fitness_label, levels = names(fitness_colours))
  )

p3b <- ggplot(fitness_ts_agg, aes(plot_year, median_frac, colour = fitness_label, fill = fitness_label)) +
  geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.16, colour = NA) +
  geom_line(linewidth = 0.55) +
  geom_hline(yintercept = 0.5, linetype = "dotted", linewidth = 0.25, colour = "grey50") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = c(0, 0.25, 0.5, 0.75, 1.0)) +
  scale_x_continuous(
    breaks = seq(figure3_start_year, figure3_end_year, by = 2),
    labels = function(x) as.character(round(x))
  ) +
  coord_cartesian(ylim = c(0, 1.02), xlim = c(figure3_start_year, figure3_end_year)) +
  scale_colour_manual(
    values = fitness_colours,
    guide = guide_legend(nrow = 2, byrow = TRUE, title.position = "left")
  ) +
  scale_fill_manual(values = fitness_colours, guide = "none") +
  labs(x = "Calendar year", y = "Resistant fraction", colour = expression(italic(f)[R])) +
  theme_nature() +
  theme(
    legend.position = "bottom",
    legend.key.width = unit(0.48, "cm"),
    legend.key.height = unit(0.22, "cm")
  )

## Panel C: Resistance Scenario Burden — slope graph, all countries ----------------------
## Section: Panel C.
## Purpose: Resistance Scenario Burden — slope graph, all countries.

resistance_burden <- resistance_summary %>%
  filter(scenario %in% c("low", "moderate", "high", "very_high")) %>%
  select(country_label, scenario_label, annualized_infant_cases_per_100k,
         resistant_fraction_start) %>%
  mutate(country_code = unname(country_codes[stringr::str_replace_all(as.character(country_label), " ", "_")]))

# Add endpoint labels for the slope graph
slope_labels <- resistance_burden %>%
  filter(scenario_label == "Very high")

p3c <- ggplot(resistance_burden,
              aes(x = scenario_label, y = annualized_infant_cases_per_100k,
                  colour = country_label, group = country_label)) +
  geom_line(linewidth = 0.45, alpha = 0.7) +
  geom_point(size = 1.3, alpha = 0.9) +
  geom_text_repel(
    data = slope_labels,
    aes(label = country_code),
    family = jama_open_font_family,
    fontface = jama_open_direct_label_face,
    size = jama_open_direct_label_size,
    nudge_x = 0.45,
    direction = "y",
    hjust = 0,
    segment.size = jama_open_direct_label_segment_linewidth,
    segment.alpha = 0.4,
    min.segment.length = 0,
    max.overlaps = Inf,
    force = 2
  ) +
  scale_colour_manual(values = country_colours, limits = country_label_levels, guide = "none") +
  scale_x_discrete(expand = expansion(add = c(0.15, 0.9))) +
  scale_y_log10(
    breaks = c(10, 30, 100, 300, 1000, 3000),
    labels = scales::label_comma(accuracy = 1)
  ) +
  coord_cartesian(clip = "off") +
  labs(x = "Resistance scenario", y = "Infant cases/100k/yr") +
  theme_nature() +
  theme(
    plot.margin = margin(3, 14, 3, 3)
  )

## Panel E: Fitness × VE_inf smoothed surface — end resistant fraction (annotated) ----------------------
## Section: Panel E.
## Purpose: Fitness × VE_inf smoothed surface — end resistant fraction (annotated).

fitness_surface <- fitness_summary %>%
    group_by(grid_fitness_R, grid_VE_inf) %>%
    summarise(
      median_resistant_end = median(resistant_fraction_end, na.rm = TRUE),
      q025_resistant_end = interval_quantile(resistant_fraction_end, 0.025),
      q975_resistant_end = interval_quantile(resistant_fraction_end, 0.975),
      median_infant = median(annualized_infant_cases_per_100k, na.rm = TRUE),
      q025_infant = interval_quantile(annualized_infant_cases_per_100k, 0.025),
      q975_infant = interval_quantile(annualized_infant_cases_per_100k, 0.975),
      q25_infant = quantile(annualized_infant_cases_per_100k, 0.25, na.rm = TRUE),
      q75_infant = quantile(annualized_infant_cases_per_100k, 0.75, na.rm = TRUE),
      n_countries = n(),
      .groups = "drop"
	    )

smooth_surface_grid <- function(surface, value_col, transform = c("identity", "log10", "logit"), grid_n = 180) {
  transform <- match.arg(transform)
  values <- surface[[value_col]]
  model_values <- switch(
    transform,
    identity = values,
    log10 = log10(pmax(values, 1e-9)),
    logit = qlogis(pmin(pmax(values, 1e-6), 1 - 1e-6))
  )

  model_data <- surface
  model_data$.surface_value <- model_values

  pred_grid <- tidyr::expand_grid(
    grid_fitness_R = seq(
      min(surface$grid_fitness_R, na.rm = TRUE),
      max(surface$grid_fitness_R, na.rm = TRUE),
      length.out = grid_n
    ),
    grid_VE_inf = seq(
      min(surface$grid_VE_inf, na.rm = TRUE),
      max(surface$grid_VE_inf, na.rm = TRUE),
      length.out = grid_n
    )
  )

  loess_fit <- stats::loess(
    .surface_value ~ grid_fitness_R + grid_VE_inf,
    data = model_data,
    span = 0.55,
    degree = 2,
    control = stats::loess.control(surface = "direct")
  )
  predicted <- as.numeric(stats::predict(loess_fit, newdata = pred_grid))

  if (anyNA(predicted)) {
    fallback_fit <- stats::lm(
      .surface_value ~ stats::poly(grid_fitness_R, 2, raw = TRUE) *
        stats::poly(grid_VE_inf, 2, raw = TRUE),
      data = model_data
    )
    missing_predictions <- is.na(predicted)
    predicted[missing_predictions] <- as.numeric(stats::predict(
      fallback_fit,
      newdata = pred_grid[missing_predictions, , drop = FALSE]
    ))
  }

  pred_grid$smoothed_value <- switch(
    transform,
    identity = predicted,
    log10 = 10^predicted,
    logit = plogis(predicted)
  )
  pred_grid
}

fitness_surface_resistant <- smooth_surface_grid(fitness_surface, "median_resistant_end", "logit") %>%
  mutate(median_resistant_end = pmin(pmax(smoothed_value, 0), 1))

fitness_surface_infant <- smooth_surface_grid(fitness_surface, "median_infant", "log10") %>%
  mutate(median_infant = pmax(smoothed_value, 1e-6))

fitness_range <- range(fitness_summary$grid_fitness_R, na.rm = TRUE)
fitness_breaks <- sort(unique(c(fitness_range, 0.85, 1.0, 1.1)))
ve_inf_range <- range(fitness_summary$grid_VE_inf, na.rm = TRUE)
ve_inf_breaks <- sort(unique(c(ve_inf_range, seq(0.1, 0.5, by = 0.1))))

resistant_fraction_breaks <- c(0, 0.25, 0.50, 0.75, 1.00)
resistant_fraction_contours <- seq(0.1, 0.9, by = 0.1)

p3e <- ggplot(fitness_surface_resistant, aes(grid_fitness_R, grid_VE_inf)) +
  geom_raster(aes(fill = median_resistant_end), interpolate = TRUE) +
  geom_contour(aes(z = median_resistant_end), breaks = resistant_fraction_contours,
               colour = "#FFFFFF90", linewidth = 0.14) +
  geom_vline(xintercept = 1.0, linewidth = 0.35, linetype = "dashed", colour = "#FFFFFF80") +
  scale_x_continuous(breaks = fitness_breaks, expand = expansion(mult = 0)) +
  scale_y_continuous(
    breaks = ve_inf_breaks,
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = 0)
  ) +
  scale_fill_resistance_fraction(
    breaks = resistant_fraction_breaks,
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1),
    guide = guide_colourbar(
      title.position = "left",
      barwidth = unit(30, "mm"),
      barheight = unit(3.2, "mm")
    )
  ) +
  coord_cartesian(xlim = fitness_range, ylim = ve_inf_range, expand = FALSE) +
  labs(
    x = expression(italic(f)[R]),
    y = expression(VE[inf]),
    fill = "End resistant\nfraction"
  ) +
  theme_nature() +
  theme(
    legend.position = "bottom",
    legend.text = element_text(size = 5.8)
  )

## Panel F: Fitness × VE_inf smoothed surface — infant burden ----------------------
## Section: Panel F.
## Purpose: Fitness × VE_inf smoothed surface — infant burden.

infant_case_breaks <- c(100, 200, 500, 1000, 1500)
infant_case_contours <- c(150, 200, 300, 500, 750, 1000, 1250)

p3f <- ggplot(fitness_surface_infant, aes(grid_fitness_R, grid_VE_inf)) +
  geom_raster(aes(fill = median_infant), interpolate = TRUE) +
  geom_contour(aes(z = median_infant), breaks = infant_case_contours,
               colour = "#FFFFFF90", linewidth = 0.14) +
  geom_vline(xintercept = 1.0, linewidth = 0.35, linetype = "dashed", colour = "#FFFFFF80") +
  scale_x_continuous(breaks = fitness_breaks, expand = expansion(mult = 0)) +
  scale_y_continuous(
    breaks = ve_inf_breaks,
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = 0)
  ) +
  scale_fill_infant_burden(
    limits = range(infant_case_breaks),
    breaks = infant_case_breaks,
    labels = scales::label_comma(accuracy = 1),
    trans = "log10",
    oob = scales::squish,
    guide = guide_colourbar(
      title.position = "left",
      barwidth = unit(30, "mm"),
      barheight = unit(3.2, "mm")
    )
  ) +
  coord_cartesian(xlim = fitness_range, ylim = ve_inf_range, expand = FALSE) +
  labs(
    x = expression(italic(f)[R]),
    y = expression(VE[inf]),
    fill = "Infant cases\nper 100k/yr"
  ) +
  theme_nature() +
  theme(
    legend.position = "bottom",
    legend.text = element_text(size = 5.8)
  )

## Panel D: Country-Specific VE_inf Benefit — clustered bars plus fitness interval ----------------------
## Section: Panel D.
## Purpose: Country-Specific VE_inf Benefit — clustered bars plus fitness interval.

required_posterior_draws_d <- 100
if (nrow(fitness_benefit_summary) == 0) {
  stop(
    "Missing posterior benefit intervals for Figure 3D. Run: ",
    ".venv/bin/python -m src_python.simulation.run_fitness_grid ",
    "--n-jobs 8 --posterior-draws 100 ",
    "--posterior-sample-path outputs/simulations/bayesian_posterior_samples.parquet",
    call. = FALSE
  )
}

benefit_by_country <- fitness_benefit_summary %>%
  filter(
    fitness_group %in% c("Fitness cost (0.85)", "Neutral (1.00)", "Advantage (1.10)")
  )

if (nrow(benefit_by_country) == 0 ||
    any(is.na(benefit_by_country$posterior_draws)) ||
    any(benefit_by_country$posterior_draws < required_posterior_draws_d)) {
  stop(
    "Figure 3D posterior benefit summary is incomplete. Expected ",
    required_posterior_draws_d,
    " posterior draws for every country-fitness bar. Regenerate with: ",
    ".venv/bin/python -m src_python.simulation.run_fitness_grid ",
    "--n-jobs 8 --posterior-draws 100 ",
    "--posterior-sample-path outputs/simulations/bayesian_posterior_samples.parquet",
    call. = FALSE
  )
}

country_order_d <- benefit_by_country %>%
  filter(fitness_group == "Neutral (1.00)") %>%
  arrange(median_relative_benefit) %>%
  pull(country_label)

fitness_focus_colours <- setNames(
  shared_palettes$discrete$ten[c(4, 10, 1)],
  c("Fitness cost (0.85)", "Neutral (1.00)", "Advantage (1.10)")
)

benefit_by_country <- benefit_by_country %>%
  mutate(country_label = factor(country_label, levels = country_order_d))

ve_low_label <- scales::percent(min(benefit_by_country$low_grid_VE_inf, na.rm = TRUE), accuracy = 1)
ve_high_label <- scales::percent(max(benefit_by_country$high_grid_VE_inf, na.rm = TRUE), accuracy = 1)
bar_dodge <- position_dodge(width = 0.74)
interval_label_d <- "conditional 95% CrI"

p3d <- ggplot(benefit_by_country,
              aes(x = country_label, y = median_relative_benefit, fill = fitness_group)) +
    geom_col(
      width = 0.68,
      alpha = 0.86,
      colour = "white",
      linewidth = 0.12,
      position = bar_dodge
    ) +
    geom_errorbar(
      aes(ymin = q025_relative_benefit, ymax = q975_relative_benefit, group = fitness_group),
      width = 0.18,
      linewidth = 0.32,
      colour = plot_colours[["grey"]],
      position = bar_dodge
    ) +
    scale_x_discrete(expand = expansion(add = c(0.35, 0.35))) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                       expand = expansion(mult = c(0, 0.1))) +
    scale_fill_manual(values = fitness_focus_colours, breaks = names(fitness_focus_colours)) +
    coord_flip(clip = "off") +
    labs(
      x = NULL,
      y = bquote(atop("Infant-case reduction",
                      "(" * .(interval_label_d) * "; " * VE[inf] * ": " *
                        .(ve_low_label) * " to " * .(ve_high_label) * ")")),
      fill = expression(italic(f)[R])
    ) +
    guides(
      fill = guide_legend(ncol = 1, title.position = "top")
    ) +
    theme_nature() +
    theme_jama_open_inside_legend(text_size = 5.4, title_size = 5.6) +
    theme(plot.margin = margin(3, 6, 3, 3))

## Compose Figure 3 — main-text layout ----------------------
## Row 1: Panel A + Panel B + Panel C
## Row 2: Panel D + Panel E + Panel F

figure3 <- p3a + free(p3b) + p3c + free(p3d) + p3e + p3f +
  plot_layout(ncol = 3, widths = c(1, 1, 1), heights = c(1, 1.05), guides = "keep") +
  plot_annotation(tag_levels = "A") &
  (theme(plot.margin = margin(4, 4, 4, 4)) + theme_jama_open_tags(base_size = 8))

save_main_figure(
  figure3,
  "figure_3_resistance_interaction",
  width = nature_double_width * 1.35,
  height = 7.4
)
cat("Figure 3 (redesigned) saved.\n")
