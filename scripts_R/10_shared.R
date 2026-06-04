args <- commandArgs(FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
script_dir <- if (length(file_arg) > 0) dirname(normalizePath(file_arg[[1]])) else file.path(getwd(), "scripts_R")
source(file.path(script_dir, "_helpers.R"))

suppressPackageStartupMessages({
  library(grid)
})

figures_dir <- model_path("outputs", "figures")
extended_figure_dir <- model_path("outputs", "extended_figures")
dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(extended_figure_dir, recursive = TRUE, showWarnings = FALSE)

jama_open_double_width <- 183 / 25.4
jama_open_single_width <- 89 / 25.4

# Backward-compatible names used by the existing figure scripts.
nature_double_width <- jama_open_double_width
nature_single_width <- jama_open_single_width

save_figure_to_dir <- function(plot, dir, filename, width = jama_open_double_width, height = 7.5, dpi = 300) {
  pdf_path <- file.path(dir, paste0(filename, ".pdf"))
  png_path <- file.path(dir, paste0(filename, ".png"))
  ggsave(pdf_path, plot, width = width, height = height, device = cairo_pdf)
  ggsave(png_path, plot, width = width, height = height, dpi = dpi)
}

save_main_figure <- function(plot, filename, width = jama_open_double_width, height = 7.5, dpi = 300) {
  save_figure_to_dir(plot, figures_dir, filename, width = width, height = height, dpi = dpi)
}

save_extended_figure <- function(plot, filename, width = jama_open_double_width, height = 7.5, dpi = 300) {
  save_figure_to_dir(plot, extended_figure_dir, filename, width = width, height = height, dpi = dpi)
}

jama_open_font_family <- "Arial"
jama_open_text_colour <- "#1A1A1A"
jama_open_grid_colour <- "#D9D9D9"
jama_open_grid_light_colour <- "#E6E6E6"
jama_open_axis_linewidth <- 0.28
jama_open_grid_linewidth <- 0.18
jama_open_direct_label_size <- 2.0
jama_open_direct_label_face <- "bold"
jama_open_direct_label_segment_linewidth <- 0.15

theme_jama_open <- function(base_size = 8, base_family = jama_open_font_family) {
  theme_classic(base_size = base_size, base_family = base_family) +
    theme(
      axis.line = element_line(linewidth = jama_open_axis_linewidth, colour = jama_open_text_colour),
      axis.ticks = element_line(linewidth = jama_open_axis_linewidth, colour = jama_open_text_colour),
      axis.ticks.length = unit(2, "pt"),
      axis.text = element_text(colour = jama_open_text_colour, size = base_size, lineheight = 0.95),
      axis.title = element_text(colour = jama_open_text_colour, face = "bold", size = base_size + 0.3),
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "vertical",
      legend.justification = "center",
      legend.title = element_text(colour = jama_open_text_colour, face = "bold", size = base_size, lineheight = 0.95),
      legend.text = element_text(colour = jama_open_text_colour, size = base_size, lineheight = 0.95),
      legend.key = element_rect(fill = "white", colour = NA),
      legend.key.size = unit(0.28, "cm"),
      legend.spacing.x = unit(3, "pt"),
      legend.spacing.y = unit(1, "pt"),
      panel.background = element_rect(fill = "white", colour = NA),
      panel.grid.major.y = element_line(linewidth = jama_open_grid_linewidth, colour = jama_open_grid_colour),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      plot.caption = element_blank(),
      plot.background = element_rect(fill = "white", colour = NA),
      plot.tag = element_text(face = "bold", size = base_size + 1.2, colour = jama_open_text_colour),
      plot.tag.position = c(0, 1),
      strip.background = element_blank(),
      strip.text = element_text(face = "bold", colour = jama_open_text_colour, size = base_size, margin = margin(2, 0, 2, 0)),
      plot.margin = margin(4, 4, 4, 4)
    )
}

# Backward-compatible wrapper for the old Nature-oriented helper.
theme_nature <- function(base_size = 8) {
  theme_jama_open(base_size = base_size)
}

# Compact variant for heatmaps, table-like panels, and dense multipanel figures.
theme_jama_open_compact <- function(base_size = 6.2, base_family = jama_open_font_family) {
  theme_jama_open(base_size = base_size, base_family = base_family) +
    theme(
      axis.text = element_text(colour = jama_open_text_colour, size = base_size - 0.2, lineheight = 0.9),
      axis.title = element_text(colour = jama_open_text_colour, face = "bold", size = base_size),
      legend.title = element_text(colour = jama_open_text_colour, face = "bold", size = base_size - 0.1, lineheight = 0.95),
      legend.text = element_text(colour = jama_open_text_colour, size = base_size - 0.1, lineheight = 0.95),
      panel.grid.major.y = element_blank()
    )
}

theme_nature_compact <- function(base_size = 6.2) {
  theme_jama_open_compact(base_size = base_size)
}

theme_jama_open_panel <- function(base_size = 6.4,
                                  base_family = jama_open_font_family,
                                  plot_margin = margin(3, 3, 3, 3),
                                  show_y_grid = TRUE) {
  theme_jama_open(base_size = base_size, base_family = base_family) +
    theme(
      axis.text = element_text(colour = jama_open_text_colour, size = base_size - 0.7, lineheight = 0.92),
      axis.title = element_text(colour = jama_open_text_colour, face = "bold", size = base_size - 0.2),
      legend.title = element_text(colour = jama_open_text_colour, face = "bold", size = base_size - 0.6, lineheight = 0.95),
      legend.text = element_text(colour = jama_open_text_colour, size = base_size - 0.6, lineheight = 0.95),
      strip.text = element_text(face = "bold", colour = jama_open_text_colour, size = base_size - 0.4),
      panel.grid.major.y = if (show_y_grid) {
        element_line(linewidth = jama_open_grid_linewidth, colour = jama_open_grid_colour)
      } else {
        element_blank()
      },
      plot.margin = plot_margin
    )
}

theme_jama_open_tags <- function(base_size = 8) {
  theme(
    plot.tag = element_text(face = "bold", size = base_size + 0.5, colour = jama_open_text_colour),
    plot.tag.position = c(0, 1)
  )
}

theme_jama_open_inside_legend <- function(text_size = 5.6,
                                          title_size = text_size,
                                          key_width = unit(0.28, "cm"),
                                          key_height = unit(0.2, "cm"),
                                          position = c(0.999, 0.001),
                                          justification = c(1, 0)) {
  theme(
    legend.position = "inside",
    legend.position.inside = position,
    legend.justification = justification,
    legend.direction = "vertical",
    legend.background = element_rect(fill = "#FFFFFFE6", colour = NA),
    legend.title = element_text(
      colour = jama_open_text_colour,
      face = "bold",
      size = title_size,
      lineheight = 0.95
    ),
    legend.text = element_text(
      colour = jama_open_text_colour,
      size = text_size,
      lineheight = 0.95
    ),
    legend.key.width = key_width,
    legend.key.height = key_height
  )
}

guide_jama_open_colourbar <- function(barwidth = unit(2.8, "cm"),
                                      barheight = unit(0.18, "cm"),
                                      title.position = "top",
                                      ...) {
  guide_colourbar(
    barwidth = barwidth,
    barheight = barheight,
    title.position = title.position,
    ...
  )
}

okabe_ito <- c(
  "#000000", "#E69F00", "#56B4E9", "#009E73",
  "#F0E442", "#0072B2", "#D55E00", "#CC79A7"
)

palette_discrete_7 <- c(
  "#374E55FF", "#DF8F44FF", "#00A1D5FF", "#B24745FF",
  "#79AF97FF", "#6A6599FF", "#80796BFF"
)

palette_discrete_10 <- c(
  "#E64B35FF", "#4DBBD5FF", "#00A087FF", "#3C5488FF",
  "#F39B7FFF", "#8491B4FF", "#91D1C2FF", "#DC0000FF",
  "#7E6148FF", "#B09C85FF"
)

palette_continuous_orange_blue <- c(
  "#F09000FF", "#FEC289FF", "#F6F6F6FF", "#9DC7E4FF", "#0099D1FF"
)

palette_continuous_teal_magenta <- c(
  "#00778AFF", "#82A2BFFF", "#D4D2E5FF", "#B77DAFFF", "#A30248FF"
)

shared_palettes <- list(
  discrete = list(
    seven = palette_discrete_7,
    ten = palette_discrete_10
  ),
  continuous = list(
    orange_blue = palette_continuous_orange_blue,
    teal_magenta = palette_continuous_teal_magenta
  )
)

plot_colours <- c(
  black = "#000000",
  grey = "#4D4D4D",
  mid_grey = "#7F7F7F",
  pale_grey = "#D9D9D9",
  light_grey = "#F5F5F5",
  pale_orange = "#F8DDC8",
  pale_green = "#DDEDE2",
  blue = "#0072B2",
  sky = "#56B4E9",
  green = "#009E73",
  orange = "#E69F00",
  vermillion = "#D55E00",
  magenta = "#CC79A7",
  yellow = "#F0E442",
  brown = "#5F534B",
  tan = "#8B6F47",
  sand = "#B69A63",
  cream = "#D8C690",
  lavender = "#A58FB5",
  purple = "#6F5B8C"
)

plot_colour <- function(name) {
  unname(plot_colours[[name]])
}

plot_discrete_core <- c(
  deep_teal = palette_discrete_7[[1]],
  orange = palette_discrete_7[[2]],
  blue = palette_discrete_7[[3]],
  vermillion = palette_discrete_7[[4]],
  green = palette_discrete_7[[5]],
  purple = palette_discrete_7[[6]],
  grey = palette_discrete_7[[7]]
)

plot_discrete_extended <- c(
  vermillion = palette_discrete_10[[1]],
  sky = palette_discrete_10[[2]],
  green = palette_discrete_10[[3]],
  blue = palette_discrete_10[[4]],
  salmon = palette_discrete_10[[5]],
  lavender = palette_discrete_10[[6]],
  mint = palette_discrete_10[[7]],
  red = palette_discrete_10[[8]],
  brown = palette_discrete_10[[9]],
  tan = palette_discrete_10[[10]]
)

plot_continuous_fraction <- palette_continuous_orange_blue

plot_continuous_burden <- palette_continuous_teal_magenta

plot_continuous_rank <- c(
  plot_colour("blue"),
  plot_colour("sky"),
  plot_colour("cream"),
  plot_colour("orange"),
  plot_colour("vermillion")
)

plot_continuous_reduction <- c(
  plot_colour("vermillion"),
  plot_colour("light_grey"),
  plot_colour("blue")
)

plot_binary_colours <- c(
  `FALSE` = plot_colour("pale_grey"),
  `TRUE` = plot_colour("blue")
)

plot_programme_colours <- c(
  "Current" = plot_colour("mid_grey"),
  "Timeliness" = plot_colour("orange"),
  "Nominal coverage floor" = plot_colour("pale_grey"),
  "Infant exposure" = plot_colour("green"),
  "Infant-exposure strategy" = plot_colour("green"),
  "Infant-exposure composite" = plot_colour("green"),
  "Direct antibody only" = plot_colour("sky"),
  "Adolescent" = plot_colour("magenta"),
  "Adolescent booster" = plot_colour("magenta"),
  "Pregnancy Tdap" = plot_colour("sky"),
  "Close-contact adjunct" = plot_colour("tan"),
  "Targeted PEP" = plot_colour("orange"),
  "Resistance mgmt" = plot_colour("blue"),
  "Resistance-guided care" = plot_colour("blue"),
  "High transmission blocking" = plot_colour("purple"),
  "Combined stress test" = plot_colour("vermillion"),
  "Combined strategy" = plot_colour("vermillion")
)

plot_diagnostic_colours <- c(
  "Window cells top 2" = plot_colour("green"),
  "Infant-age cells top 2" = plot_colour("magenta"),
  "Top 2" = plot_colour("sky"),
  "Within 10% of best" = plot_colour("vermillion")
)

plot_event_colours <- c(
  "Other cells" = plot_colour("mid_grey"),
  "Low infant-event cells" = plot_colour("vermillion")
)

plot_resistance_layer_colours <- c(
  "No resistance-guided care" = plot_colour("mid_grey"),
  "Includes resistance-guided care" = plot_colour("blue")
)

plot_temporal_colours <- c(
  "Burn-in" = plot_colour("sky"),
  "NPI contact shock" = plot_colour("orange")
)

plot_stochastic_colours <- c(
  "High household" = plot_colour("blue"),
  "Homogeneous" = plot_colour("green"),
  "Setting clustered" = plot_colour("magenta")
)

plot_metric_colours <- c(
  "All infections" = plot_colour("blue"),
  "Reported cases" = plot_colour("vermillion"),
  "Infant cases" = plot_colour("green"),
  "Treated cases" = plot_colour("blue"),
  "PEP-averted cases" = plot_colour("vermillion"),
  "Sensitive" = plot_colour("blue"),
  "Resistant" = plot_colour("vermillion")
)

plot_coverage_colours <- c(
  "DTP1" = plot_colour("blue"),
  "DTP3" = plot_colour("green"),
  "Maternal" = plot_colour("vermillion")
)

plot_evidence_colours <- c(
  "Measured isolate fraction" = plot_colour("blue"),
  "Conservative anchor" = plot_colour("orange")
)

plot_resistance_scenario_colours <- c(
  "Country timeline" = plot_colour("black"),
  "Low" = plot_colour("sky"),
  "Moderate" = plot_colour("green"),
  "High" = plot_colour("orange"),
  "Very high" = plot_colour("vermillion")
)

plot_vaccine_profile_colours <- c(
  "No vaccine" = plot_colour("black"),
  "Current aP" = plot_colour("vermillion"),
  "Inf.-blocking" = plot_colour("green"),
  "Trans.-blocking" = plot_colour("blue"),
  "Upper-bound" = plot_colour("magenta")
)

plot_country_focus_colours <- c(
  "China" = plot_colour("magenta"),
  "Japan" = plot_colour("green"),
  "Australia" = plot_colour("orange")
)

plot_source_domain_colours <- c(
  "Resistance evidence" = plot_colour("blue"),
  "Country input data" = plot_colour("green"),
  "Clinical/model assumptions" = plot_colour("orange"),
  "Other" = plot_colour("magenta")
)

plot_file_metric_colours <- c(
  "Files" = plot_colour("blue"),
  "Disk footprint, MB" = plot_colour("vermillion")
)

plot_availability_colours <- c(
  "Available" = plot_colour("green"),
  "Missing" = plot_colour("pale_grey")
)

plot_architecture_colours <- c(
  "Age groups" = plot_colour("blue"),
  "Strains" = plot_colour("green"),
  "Immune/dose origins" = plot_colour("orange"),
  "Compartments per age" = plot_colour("magenta"),
  "ODE state variables" = plot_colour("purple")
)

plot_compartment_colours <- c(
  "Susceptible origins" = plot_colour("blue"),
  "Exposed states" = plot_colour("green"),
  "Infectious states" = plot_colour("vermillion"),
  "Treated states" = plot_colour("orange"),
  "Natural/waned immunity" = plot_colour("purple")
)

plot_route_matrix_colours <- c(
  `FALSE` = plot_colour("light_grey"),
  `TRUE` = plot_colour("blue")
)

plot_parameter_audit_colours <- c(
  "Posterior varied" = plot_colour("green"),
  "Grid override" = plot_colour("orange"),
  "Fixed in selected posterior" = plot_colour("pale_grey")
)

plot_fitness_group_colours <- c(
  "Fitness cost" = plot_colour("blue"),
  "Neutral" = plot_colour("mid_grey"),
  "Advantage" = plot_colour("vermillion"),
  "Fitness cost (0.85)" = plot_colour("blue"),
  "Neutral (1.00)" = plot_colour("mid_grey"),
  "Advantage (1.10)" = plot_colour("vermillion")
)

scale_fill_fraction <- function(..., colours = plot_continuous_fraction) {
  scale_fill_gradientn(colours = colours, ...)
}

scale_fill_resistance_fraction <- function(..., colours = plot_continuous_fraction) {
  scale_fill_fraction(..., colours = colours)
}

scale_fill_infant_burden <- function(..., colours = plot_continuous_burden) {
  scale_fill_gradientn(colours = colours, ...)
}

scale_fill_rank <- function(..., colours = plot_continuous_rank) {
  scale_fill_gradientn(colours = colours, ...)
}

scale_fill_reduction <- function(...,
                                 low = plot_continuous_reduction[[1]],
                                 mid = plot_continuous_reduction[[2]],
                                 high = plot_continuous_reduction[[3]]) {
  scale_fill_gradient2(low = low, mid = mid, high = high, ...)
}

palette_for_labels <- function(palette, labels, reference_labels = NULL) {
  label_values <- as.character(labels)
  if (!is.null(reference_labels) && !is.null(names(labels))) {
    lookup <- as.character(reference_labels[names(labels)])
  } else {
    lookup <- label_values
  }
  setNames(unname(palette[lookup]), label_values)
}

interval_quantile <- function(x, prob) {
  x <- x[is.finite(x)]
  if (length(x) == 0) {
    return(NA_real_)
  }
  as.numeric(stats::quantile(x, probs = prob, na.rm = TRUE, names = FALSE))
}

interval_label <- function(median, low, high, formatter = label_number(accuracy = 1)) {
  paste0(formatter(median), "\n[", formatter(low), "-", formatter(high), "]")
}

country_levels <- c(
  "Australia", "China", "Japan", "New_Zealand",
  "South_Africa", "Sweden", "United_Kingdom", "United_States", "Brazil", "Thailand"
)
country_label_levels <- stringr::str_replace_all(country_levels, "_", " ")
country_codes <- c(
  Australia = "AUS",
  China = "CHN",
  Japan = "JPN",
  New_Zealand = "NZL",
  South_Africa = "ZAF",
  Sweden = "SWE",
  United_Kingdom = "GBR",
  United_States = "USA",
  Brazil = "BRA",
  Thailand = "THA"
)

format_country <- function(x) {
  stringr::str_replace_all(x, "_", " ")
}

add_country_label <- function(df) {
  df %>%
    mutate(
      country = stringr::str_replace_all(country, " ", "_"),
      country_label = factor(format_country(country), levels = country_label_levels)
    )
}

age_labels <- c(
  infant_0_2m = "0-2 m",
  infant_3_11m = "3-11 m",
  child_1_4y = "1-4 y",
  child_5_9y = "5-9 y",
  adolescent_10_17y = "10-17 y",
  young_adult_18_39y = "18-39 y",
  middle_adult_40_64y = "40-64 y",
  elderly_65plus = "65+ y"
)

vaccine_levels <- c(
  "no_vaccine", "symptom_protective", "infection_blocking",
  "transmission_blocking", "next_generation"
)
vaccine_labels <- c(
  no_vaccine = "No vaccine",
  symptom_protective = "Current aP profile",
  infection_blocking = "Infection-blocking",
  transmission_blocking = "Transmission-blocking",
  next_generation = "Upper-bound transmission-blocking"
)

resistance_levels <- c("country_timeline", "low", "moderate", "high", "very_high")
resistance_labels <- c(
  country_timeline = "Country timeline",
  low = "Low",
  moderate = "Moderate",
  high = "High",
  very_high = "Very high"
)

intervention_levels <- c(
  "higher_child_coverage", "adolescent_booster",
  "pregnancy_tdap_scaleup", "cocooning_adjunct",
  "maternal_immunization", "targeted_pep_high_risk",
  "resistance_guided_treatment",
  "next_generation_vaccine", "combined_strategy"
)
intervention_labels <- c(
  higher_child_coverage = "Nominal coverage floor",
  adolescent_booster = "Adolescent booster",
  pregnancy_tdap_scaleup = "Pregnancy Tdap scale-up",
  cocooning_adjunct = "Close-contact adjunct",
  maternal_immunization = "Infant-exposure\nreduction strategy",
  targeted_pep_high_risk = "Targeted high-risk PEP",
  resistance_guided_treatment = "Resistance-guided treatment",
  next_generation_vaccine = "High transmission-blocking\nvaccine target",
  combined_strategy = "Combined strategy"
)

reporting_levels <- c(
  "low", "medium", "high", "age_biased", "time_varying",
  "infant_high_adult_very_low", "infant_moderate_adult_minimal",
  "enhanced_surveillance", "adult_focused_improvement", "china_passive_system"
)
reporting_labels <- c(
  low = "Low",
  medium = "Medium",
  high = "High",
  age_biased = "Age-biased",
  time_varying = "Time-varying",
  infant_high_adult_very_low = "Infant high,\nadult very low",
  infant_moderate_adult_minimal = "Infant moderate,\nadult minimal",
  enhanced_surveillance = "Enhanced\nsurveillance",
  adult_focused_improvement = "Adult-focused\nimprovement",
  china_passive_system = "China passive\nsystem"
)

metric_labels <- c(
  annualized_infections_per_100k = "All infections",
  annualized_reported_cases_per_100k = "Reported cases",
  annualized_infant_cases_per_100k = "Infant cases",
  relative_reduction_infant_cases = "Infant cases",
  relative_reduction_total_infections = "All infections",
  relative_reduction_reported_cases = "Reported cases",
  relative_reduction_resistant_infections = "Resistant infections"
)

region_colours <- c(
  "Global" = plot_colours[["black"]],
  "Western Pacific Region" = plot_discrete_core[["blue"]],
  "South-East Asia Region" = plot_discrete_core[["purple"]],
  "European Region" = plot_discrete_core[["vermillion"]],
  "Region of the Americas" = plot_discrete_core[["green"]],
  "African Region" = plot_discrete_core[["orange"]]
)

region_short_colours <- c(
  Neutral = plot_colours[["light_grey"]],
  WPR = region_colours[["Western Pacific Region"]],
  SEAR = region_colours[["South-East Asia Region"]],
  EUR = region_colours[["European Region"]],
  AMR = region_colours[["Region of the Americas"]],
  AFR = region_colours[["African Region"]],
  Other = plot_colours[["mid_grey"]]
)

country_colours <- setNames(palette_discrete_10, country_label_levels)

vaccine_colours <- c(
  "No vaccine" = plot_discrete_core[["grey"]],
  "Current aP profile" = plot_discrete_core[["vermillion"]],
  "Infection-blocking" = plot_discrete_core[["green"]],
  "Transmission-blocking" = plot_discrete_core[["blue"]],
  "Upper-bound transmission-blocking" = plot_discrete_core[["purple"]]
)

source_history_colours <- c(
  "Unvaccinated" = plot_colours[["brown"]],
  "Maternal" = plot_colours[["tan"]],
  "Dose 1" = plot_colours[["sand"]],
  "Dose 2" = plot_colours[["cream"]],
  "Dose 3+" = plot_colours[["lavender"]],
  "Waned" = plot_colours[["purple"]]
)

metric_colours <- c(
  "Reported cases" = plot_discrete_core[["vermillion"]],
  "Infant cases" = plot_discrete_core[["green"]],
  "All infections" = plot_discrete_core[["blue"]],
  "Resistant infections" = plot_discrete_core[["purple"]]
)

resistance_colours <- c(
  "Country timeline" = plot_discrete_core[["grey"]],
  "Low" = plot_discrete_core[["blue"]],
  "Moderate" = plot_discrete_core[["green"]],
  "High" = plot_discrete_core[["orange"]],
  "Very high" = plot_discrete_core[["vermillion"]]
)

strategy_colours <- c(
  current = plot_colours[["mid_grey"]],
  higher_child_coverage = plot_discrete_extended[["brown"]],
  timeliness_only = plot_discrete_extended[["green"]],
  adolescent_booster = plot_discrete_extended[["lavender"]],
  pregnancy_tdap_scaleup = plot_discrete_core[["orange"]],
  cocooning_adjunct = plot_discrete_extended[["mint"]],
  maternal_immunization = plot_discrete_extended[["sky"]],
  targeted_pep_high_risk = plot_discrete_extended[["tan"]],
  resistance_guided_treatment = plot_discrete_core[["vermillion"]],
  transmission_blocking_vaccine = plot_discrete_core[["blue"]],
  next_generation_vaccine = plot_discrete_extended[["blue"]],
  combined_strategy = plot_discrete_core[["deep_teal"]]
)

fitness_colours <- setNames(
  grDevices::colorRampPalette(palette_continuous_teal_magenta)(7),
  c("0.85", "0.90", "0.95", "1.00", "1.05", "1.10", "1.15")
)

bayesian_validity_summary_path <- model_path(
  "outputs", "summaries", "bayesian_convergence_summary.txt"
)

bayesian_posterior_validated <- function(path = bayesian_validity_summary_path) {
  if (!file.exists(path)) {
    return(FALSE)
  }
  text <- paste(readLines(path, warn = FALSE), collapse = "\n")
  grepl("All parameters converged:\\s*True", text)
}

use_bayesian_posterior_outputs <- bayesian_posterior_validated()
allow_efigure_summary_fallback <- Sys.getenv("PERTUSSIS_ALLOW_EFIGURE_SUMMARY_FALLBACK") == "1"

require_efigure_timeseries <- function(df, figure_label, output_stem) {
  if (nrow(df) > 0 || allow_efigure_summary_fallback) {
    return(invisible(df))
  }
  stop(
    figure_label,
    " figure rendering requires outputs/simulations/",
    output_stem,
    " time-series data from `make simulate`. Set ",
    "PERTUSSIS_ALLOW_EFIGURE_SUMMARY_FALLBACK=1 only for exploratory summary-only rendering.",
    call. = FALSE
  )
}

baseline <- read_model_table(model_path("outputs", "summaries", "country_scenarios_summary")) %>%
  add_country_label()
vaccine_summary <- read_model_table(model_path("outputs", "summaries", "vaccine_scenarios_summary")) %>%
  add_country_label() %>%
  mutate(
    scenario = factor(scenario, levels = vaccine_levels),
    scenario_label = factor(vaccine_labels[as.character(scenario)], levels = vaccine_labels[vaccine_levels])
  )
resistance_summary <- read_model_table(model_path("outputs", "summaries", "resistance_scenarios_summary")) %>%
  add_country_label() %>%
  mutate(
    scenario = factor(scenario, levels = resistance_levels),
    scenario_label = factor(resistance_labels[as.character(scenario)], levels = resistance_labels[resistance_levels])
  )
intervention_summary <- read_model_table(model_path("outputs", "summaries", "intervention_scenarios_summary")) %>%
  add_country_label() %>%
  mutate(
    scenario = factor(scenario, levels = c("current", intervention_levels)),
    scenario_label = factor(
      c(current = "Current", intervention_labels)[as.character(scenario)],
      levels = c("Current", intervention_labels[intervention_levels])
    )
  )
grid_summary <- read_model_table(model_path("outputs", "summaries", "fitness_resistance_grid_summary")) %>%
  add_country_label() %>%
  mutate(
    grid_VE_inf = as.numeric(grid_VE_inf),
    grid_resistance_prevalence = as.numeric(ifelse("grid_resistance_prevalence" %in% names(.), grid_resistance_prevalence, grid_fitness_R))
  )
reporting_summary <- read_model_table(model_path("outputs", "summaries", "reporting_scenarios_summary")) %>%
  add_country_label() %>%
  mutate(
    scenario = factor(scenario, levels = reporting_levels),
    scenario_label = factor(reporting_labels[as.character(scenario)], levels = reporting_labels[reporting_levels])
  )
sensitivity_summary <- read_model_table(model_path("outputs", "summaries", "sensitivity_runs_summary"))
fitness_summary <- read_model_table_optional(model_path("outputs", "summaries", "fitness_resistance_grid_summary"))
if (nrow(fitness_summary) > 0) {
  fitness_summary <- fitness_summary %>%
    add_country_label() %>%
    mutate(
      grid_fitness_R = as.numeric(grid_fitness_R),
      grid_VE_inf = as.numeric(grid_VE_inf)
    )
}
fitness_benefit_summary <- read_model_table_optional(
  model_path("outputs", "summaries", "fitness_resistance_grid_posterior_benefit_summary")
)
if (nrow(fitness_benefit_summary) > 0) {
  fitness_benefit_summary <- fitness_benefit_summary %>%
    add_country_label() %>%
    mutate(
      fitness_group = factor(
        fitness_group,
        levels = c("Fitness cost (0.85)", "Neutral (1.00)", "Advantage (1.10)")
      ),
      grid_fitness_R = as.numeric(grid_fitness_R),
      low_grid_VE_inf = as.numeric(low_grid_VE_inf),
      high_grid_VE_inf = as.numeric(high_grid_VE_inf),
      median_relative_benefit = as.numeric(median_relative_benefit),
      q025_relative_benefit = as.numeric(q025_relative_benefit),
      q975_relative_benefit = as.numeric(q975_relative_benefit),
      posterior_draws = as.integer(posterior_draws),
      uncertainty_source = as.character(uncertainty_source),
      uncertainty_scope = if ("uncertainty_scope" %in% names(.)) as.character(uncertainty_scope) else NA_character_
    )
}
fitness_benefit_parameter_diagnostics <- read_model_table_optional(
  model_path("outputs", "summaries", "fitness_resistance_grid_posterior_sample_diagnostics")
)
if (nrow(fitness_benefit_parameter_diagnostics) > 0) {
  fitness_benefit_parameter_diagnostics <- fitness_benefit_parameter_diagnostics %>%
    add_country_label() %>%
    mutate(
      posterior_draws = as.integer(posterior_draws),
      unique_values = as.integer(unique_values),
      mean = as.numeric(mean),
      sd = as.numeric(sd),
      coefficient_of_variation = as.numeric(coefficient_of_variation),
      q025 = as.numeric(q025),
      median = as.numeric(median),
      q975 = as.numeric(q975),
      varies_within_country = as.logical(varies_within_country),
      grid_override_in_fig3d = as.logical(grid_override_in_fig3d),
      uncertainty_source = as.character(uncertainty_source)
    )
}
fitness_benefit_psa_summary <- read_model_table_optional(
  model_path("outputs", "tables", "fitness_resistance_grid_psa_benefit_summary")
)
if (nrow(fitness_benefit_psa_summary) > 0) {
  fitness_benefit_psa_summary <- fitness_benefit_psa_summary %>%
    add_country_label() %>%
    mutate(
      fitness_group = factor(
        fitness_group,
        levels = c("Fitness cost (0.85)", "Neutral (1.00)", "Advantage (1.10)")
      ),
      grid_fitness_R = as.numeric(grid_fitness_R),
      low_grid_VE_inf = as.numeric(low_grid_VE_inf),
      high_grid_VE_inf = as.numeric(high_grid_VE_inf),
      median_relative_benefit = as.numeric(median_relative_benefit),
      q025_relative_benefit = as.numeric(q025_relative_benefit),
      q975_relative_benefit = as.numeric(q975_relative_benefit),
      psa_samples = as.integer(psa_samples),
      uncertainty_source = as.character(uncertainty_source),
      uncertainty_scope = if ("uncertainty_scope" %in% names(.)) as.character(uncertainty_scope) else NA_character_
    )
}
bayesian_summary <- tibble()
if (use_bayesian_posterior_outputs) {
  bayesian_summary <- read_model_table_optional(model_path("outputs", "summaries", "bayesian_uncertainty_summary"))
}
if (nrow(bayesian_summary) > 0) {
  bayesian_summary <- bayesian_summary %>% add_country_label()
}

baseline_order <- baseline %>%
  arrange(desc(annualized_infant_cases_per_100k)) %>%
  pull(country_label) %>%
  as.character()

baseline <- baseline %>%
  mutate(country_burden_order = factor(as.character(country_label), levels = rev(baseline_order)))

with_burden_order <- function(df) {
  df %>%
    mutate(country_burden_order = factor(as.character(country_label), levels = rev(baseline_order)))
}

vaccine_summary <- with_burden_order(vaccine_summary)
resistance_summary <- with_burden_order(resistance_summary)
intervention_summary <- with_burden_order(intervention_summary)
grid_summary <- with_burden_order(grid_summary)
reporting_summary <- with_burden_order(reporting_summary)
if (nrow(fitness_summary) > 0) {
  fitness_summary <- with_burden_order(fitness_summary)
}
if (nrow(fitness_benefit_summary) > 0) {
  fitness_benefit_summary <- with_burden_order(fitness_benefit_summary)
}
if (nrow(fitness_benefit_parameter_diagnostics) > 0) {
  fitness_benefit_parameter_diagnostics <- with_burden_order(fitness_benefit_parameter_diagnostics)
}
if (nrow(fitness_benefit_psa_summary) > 0) {
  fitness_benefit_psa_summary <- with_burden_order(fitness_benefit_psa_summary)
}
if (nrow(bayesian_summary) > 0) {
  bayesian_summary <- with_burden_order(bayesian_summary)
}
