#!/usr/bin/env Rscript
## Figure 4: Vaccine mechanism scenarios ----------------------
## Layout: (A) Vaccine mechanism parameter matrix
##         (B) Infant-case vs all-infection reduction trade-off
##         (C) Residual infant cases by mechanism
##         (D) Residual infant infection source history

args <- commandArgs(FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
script_dir <- if (length(file_arg) > 0) dirname(normalizePath(file_arg[[1]])) else file.path(getwd(), "scripts_R")
source(file.path(script_dir, "10_shared.R"))

fig4_vaccine_labels <- c(
     no_vaccine = "No vaccine",
     symptom_protective = "Current aP\nprofile",
     infection_blocking = "Infection-\nblocking",
     transmission_blocking = "Transmission-\nblocking",
     next_generation = "Upper-bound\ntransmission-\nblocking"
)

fig4_vaccine_colours <- palette_for_labels(
     vaccine_colours,
     fig4_vaccine_labels[vaccine_levels],
     reference_labels = vaccine_labels
)

fig4_short_labels <- c(
     symptom_protective = "Current aP",
     infection_blocking = "Inf.-blocking",
     transmission_blocking = "Trans.-blocking",
     next_generation = "Upper-bound"
)

tradeoff_breaks <- c(0, 0.25, 0.50, 0.75, 1)
tradeoff_zoom_limits <- c(0.90, 1)
tradeoff_zoom_breaks <- c(0.90, 0.95, 1)

## Panel A: Vaccine Scenario Parameter Matrix ----------------------
## Section: Panel A.
## Purpose: Vaccine Scenario Parameter Matrix.

scenario_params <- readr::read_csv(
     model_path("outputs/model_tables", "scenario_table.csv"),
     show_col_types = FALSE
) %>%
     filter(scenario %in% vaccine_levels) %>%
     mutate(scenario_label = factor(fig4_vaccine_labels[scenario], levels = fig4_vaccine_labels[vaccine_levels])) %>%
     select(scenario_label, VE_sus, VE_sym, VE_inf, VE_dur) %>%
     pivot_longer(-scenario_label, names_to = "parameter", values_to = "value") %>%
     mutate(
          parameter = factor(parameter,
                             levels = c("VE_sus", "VE_sym", "VE_inf", "VE_dur"),
                             labels = c("Susceptibility", "Symptoms", "Infectiousness", "Duration")
          ),
          text_colour = if_else(value > 0.45, "white", "black")
     )

p4a <- ggplot(scenario_params, aes(parameter, scenario_label, fill = value)) +
     geom_tile(colour = "white", linewidth = 0.4) +
     geom_text(aes(label = sprintf("%.2f", value), colour = text_colour),
               size = 2.3, fontface = "bold") +
     scale_fill_fraction(
          limits = c(0, 1),
          breaks = seq(0, 1, by = 0.2),
          labels = percent_format(accuracy = 1)
     ) +
     scale_colour_identity(guide = "none") +
     labs(title = 'A', x = NULL, y = NULL, fill = "Effect size") +
     theme_nature() +
     theme(
          panel.grid = element_blank(),
          axis.text.y = element_text(lineheight = 0.85),
          legend.position = 'bottom',
          legend.title.position = 'top',
          legend.justification = 'left',
          legend.key.width = unit(1, "cm"),
          legend.key.height = unit(0.25, "cm")
     )

## Panel B: Infant-case vs all-infection reduction trade-off ----------------------
## Section: Panel B.
## Purpose: Infant-case vs all-infection reduction trade-off.

vaccine_tradeoff <- vaccine_summary %>%
     filter(scenario != "no_vaccine") %>%
     mutate(scenario_label = factor(fig4_vaccine_labels[as.character(scenario)],
                                    levels = fig4_vaccine_labels[vaccine_levels]),
            scenario_short = factor(
                 fig4_short_labels[as.character(scenario)],
                 levels = fig4_short_labels[vaccine_levels[vaccine_levels != "no_vaccine"]]
            )) %>%
     select(country_burden_order, scenario_label, scenario_short,
            relative_reduction_infant_cases, relative_reduction_total_infections) %>%
     filter(!is.na(relative_reduction_infant_cases),
            !is.na(relative_reduction_total_infections))

p4b_main <- ggplot(
     vaccine_tradeoff,
     aes(relative_reduction_total_infections, relative_reduction_infant_cases, colour = scenario_label)
) +
     annotate("rect", xmin = tradeoff_zoom_limits[[1]], xmax = tradeoff_zoom_limits[[2]],
              ymin = tradeoff_zoom_limits[[1]], ymax = tradeoff_zoom_limits[[2]],
              fill = NA, colour = "#4D4D4D", linewidth = 0.25, linetype = "dotted") +
     geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                 linewidth = 0.25, colour = "#7F7F7F") +
     geom_point(size = 1.6, alpha = 0.70) +
     scale_x_continuous(
          limits = c(0, 1),
          breaks = tradeoff_breaks,
          labels = percent_format(accuracy = 1),
          expand = expansion(mult = c(0, 0))
     ) +
     scale_y_continuous(
          limits = c(0, 1),
          breaks = tradeoff_breaks,
          labels = percent_format(accuracy = 1),
          expand = expansion(mult = c(0, 0))
     ) +
     scale_colour_manual(values = fig4_vaccine_colours) +
     coord_equal(clip = "on") +
     labs(
          title = 'B',
          x = "All-infection reduction vs no vaccine",
          y = "Infant-case reduction vs no vaccine",
          color = "Scenario"
     ) +
     theme_nature() +
     theme(
          panel.grid.major.x = element_line(linewidth = 0.18, colour = "#E6E6E6"),
          plot.margin = margin(2, 4, 3, 3),
          legend.title.position = 'top',
          legend.justification = 'right'
     )

p4b_zoom <- ggplot(
     vaccine_tradeoff,
     aes(relative_reduction_total_infections, relative_reduction_infant_cases, colour = scenario_label)
) +
     geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                 linewidth = 0.18, colour = "#7F7F7F") +
     geom_point(size = 1.15, alpha = 0.78) +
     scale_x_continuous(
          breaks = tradeoff_zoom_breaks,
          labels = percent_format(accuracy = 1),
          expand = expansion(mult = c(0.03, 0.03))
     ) +
     scale_y_continuous(
          breaks = tradeoff_zoom_breaks,
          labels = percent_format(accuracy = 1),
          expand = expansion(mult = c(0.03, 0.03))
     ) +
     scale_colour_manual(values = fig4_vaccine_colours, guide = "none") +
     coord_equal(xlim = tradeoff_zoom_limits, ylim = tradeoff_zoom_limits, clip = "on") +
     labs(x = NULL, y = NULL) +
     theme_nature(base_size = 6) +
     theme(
          plot.title = element_text(size = 5.5, face = "bold", hjust = 0),
          axis.text = element_text(size = 4.7),
          axis.ticks.length = unit(1, "pt"),
          panel.background = element_rect(fill = "white", colour = NA),
          panel.border = element_rect(fill = NA, colour = "#4D4D4D", linewidth = 0.25),
          panel.grid.major.x = element_line(linewidth = 0.14, colour = "#E6E6E6"),
          panel.grid.major.y = element_line(linewidth = 0.14, colour = "#E6E6E6"),
          plot.margin = margin(2, 2, 2, 2)
     )

p4b <- p4b_main +
          inset_element(p4b_zoom, left = 0.54, bottom = 0.12, right = 0.99, top = 0.59,
                        align_to = "panel")

## Panel C: Residual Infant Cases by Vaccine Scenario (log scale) ----------------------
## Section: Panel C.
## Purpose: Residual Infant Cases by Vaccine Scenario (log scale).

vaccine_burden <- vaccine_summary %>%
     mutate(scenario_label = factor(fig4_vaccine_labels[as.character(scenario)],
                                    levels = fig4_vaccine_labels[vaccine_levels])) %>%
     select(country_burden_order, scenario_label, annualized_infant_cases_per_100k) %>%
     filter(!is.na(annualized_infant_cases_per_100k))

vaccine_burden_summary <- vaccine_burden %>%
     group_by(scenario_label) %>%
     summarise(
          median = median(annualized_infant_cases_per_100k, na.rm = TRUE),
          q025 = interval_quantile(annualized_infant_cases_per_100k, 0.025),
          q975 = interval_quantile(annualized_infant_cases_per_100k, 0.975),
          q25 = interval_quantile(annualized_infant_cases_per_100k, 0.25),
          q75 = interval_quantile(annualized_infant_cases_per_100k, 0.75),
          .groups = "drop"
     )

p4c <- ggplot(vaccine_burden, aes(annualized_infant_cases_per_100k, scenario_label, colour = scenario_label)) +
     geom_errorbar(
          data = vaccine_burden_summary,
          aes(x = median, xmin = q025, xmax = q975, y = scenario_label),
          inherit.aes = FALSE, orientation = "y",
          width = 0.32, linewidth = 0.28, colour = "#4D4D4D", alpha = 0.55
     ) +
     geom_errorbar(
          data = vaccine_burden_summary,
          aes(x = median, xmin = q25, xmax = q75, y = scenario_label),
          inherit.aes = FALSE, orientation = "y",
          width = 0, linewidth = 0.7, colour = "#4D4D4D"
     ) +
     geom_point(size = 1.6, alpha = 0.8,
                position = position_jitter(height = 0.15, width = 0)) +
     geom_point(
          data = vaccine_burden_summary,
          aes(x = median, y = scenario_label),
          inherit.aes = FALSE, shape = 18, size = 3.0, colour = "black"
     ) +
     scale_x_log10(breaks = c(0.1, 1, 10, 100, 1000),
                   labels = label_comma(accuracy = 0.1)) +
     scale_colour_manual(values = fig4_vaccine_colours, guide = "none") +
     labs(title = 'C',
          x = "Residual infant cases per 100,000/y\n(log scale; points = countries)",
          y = NULL) +
     theme_nature() +
     theme(axis.text.y = element_text(lineheight = 0.85))

## Panel D: Infection-Source Decomposition (stacked bar) ----------------------
## Section: Panel D.
## Purpose: Infection-Source Decomposition (stacked bar).

source_data <- vaccine_summary %>%
     filter(scenario != "no_vaccine") %>%
     mutate(scenario_label = factor(fig4_vaccine_labels[as.character(scenario)],
                                    levels = fig4_vaccine_labels[vaccine_levels])) %>%
     select(scenario_label, maternal_origin_infection_share, dose1_origin_infection_share,
            dose2_origin_infection_share, dose3plus_origin_infection_share, waned_origin_infection_share) %>%
     group_by(scenario_label) %>%
     summarise(across(everything(), ~ median(.x, na.rm = TRUE)), .groups = "drop") %>%
     mutate(unvaccinated_share = pmax(0, 1 - maternal_origin_infection_share -
                                           dose1_origin_infection_share - dose2_origin_infection_share -
                                           dose3plus_origin_infection_share - waned_origin_infection_share)) %>%
     pivot_longer(-scenario_label, names_to = "origin", values_to = "share") %>%
     mutate(origin = factor(origin,
                            levels = c("unvaccinated_share", "maternal_origin_infection_share",
                                       "dose1_origin_infection_share", "dose2_origin_infection_share",
                                       "dose3plus_origin_infection_share", "waned_origin_infection_share"),
                            labels = c("Unvaccinated", "Maternal", "Dose 1", "Dose 2", "Dose 3+", "Waned")
     ))

p4d <- ggplot(source_data, aes(share, scenario_label, fill = origin)) +
     geom_col(position = "stack", width = 0.6, colour = "white", linewidth = 0.15) +
     scale_x_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0, 0.02))) +
     scale_fill_manual(values = source_history_colours,
                       breaks = rev(names(source_history_colours))) +
     labs(title = 'D',
          x = "Median share of residual infant infections\nby source history",
          y = NULL, fill = NULL) +
     theme_nature() +
     theme(legend.position = "right",
           axis.text.y = element_text(lineheight = 0.85),
           legend.key.size = unit(0.28, "cm")) +
     guides(fill = guide_legend(ncol = 1, reverse = TRUE))

## Compose Figure 4 ----------------------
## Section: figure assembly.
## Purpose: Compose Figure 4.

figure4 <- p4a + p4b + p4c + free(p4d) +
     plot_layout(ncol = 2, nrow = 2) &
     theme(plot.title.position = 'plot',
           plot.title = element_text(face = 'bold', hjust = 0))

save_main_figure(figure4, "figure_4_vaccine_mechanisms", height = 6)
cat("Figure 4 saved.\n")
