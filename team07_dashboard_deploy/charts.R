# Chart functions shared by 03_code/analysis.R and 02_dashboard/app.R
library(ggplot2)
library(dplyr)

# One palette for the dashboard, the report figures and the slides.
# accent is the colour of single-colour charts.
accent <- "#7E9B2F"

group_colors <- c("No screen" = "#7F8A72", "Screen, no short-form" = "#7E9B2F",
                  "Short-form" = "#3F2B8F")

plot_groups <- function(d) {
  d <- mutate(d, group = factor(group, levels = names(group_colors)))
  ggplot(d, aes(group, mean_hours, fill = group)) +
    geom_col(width = .6, show.legend = FALSE) +
    geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = .15) +
    geom_text(aes(y = 0.4, label = sprintf("%.2f h\n%d students\n%d nights",
                                           mean_hours, students, nights)),
              color = "white", fontface = "bold", vjust = 0) +
    scale_fill_manual(values = group_colors) +
    coord_cartesian(ylim = c(0, 8.5)) +
    labs(title = "Screen nights were not shorter than no-screen nights",
         subtitle = "Mean of student means, with 95% interval", x = NULL, y = "Hours of sleep") +
    theme_minimal(base_size = 13)
}

plot_within <- function(d, which_comparison) {
  d <- filter(d, comparison == which_comparison)
  d <- mutate(d, bin = factor(bin, levels = c("30+ min less", "0-30 less", "0-30 more", "30+ min more")),
              direction = if_else(grepl("less", bin), "less", "more"))
  ggplot(d, aes(bin, students, fill = direction)) +
    geom_col(width = .7, show.legend = FALSE) +
    geom_text(aes(label = students), vjust = -.4, fontface = "bold") +
    geom_vline(xintercept = 2.5, linetype = 2) +
    scale_fill_manual(values = c(less = group_colors[["Short-form"]],
                                 more = group_colors[["Screen, no short-form"]])) +
    scale_y_continuous(expand = expansion(mult = c(0, .12))) +
    labs(title = "Students differ: some sleep more, some less",
         subtitle = sprintf("%s, %d students. Mean difference %+.0f min. Dashed = no difference",
                            which_comparison, d$total[1], d$mean_minutes[1]),
         x = "Difference in minutes of sleep (same student)", y = "Students") +
    theme_minimal(base_size = 13)
}

plot_models <- function(d) {
  ggplot(d, aes(minutes, reorder(model, desc(model)))) +
    geom_vline(xintercept = 0, linetype = 2) +
    geom_errorbar(aes(xmin = ci_low, xmax = ci_high), width = .25, orientation = "y") +
    geom_point(size = 2.5, color = accent) +
    facet_wrap(~comparison, ncol = 1) +
    labs(title = "Does the result survive other analysis choices?",
         subtitle = "Right of the dashed line = more logged sleep (95% interval)",
         x = "Minutes of sleep (same student)", y = NULL) +
    theme_minimal(base_size = 12)
}

plot_context <- function(d) {
  ggplot(d, aes(source, pct_screen, fill = source)) +
    geom_col(width = .55, show.legend = FALSE) +
    geom_text(aes(label = sprintf("%.0f%%\n(%d people)", pct_screen, people)), vjust = -.2,
              fontface = "bold") +
    scale_fill_manual(values = unname(group_colors[c(3, 2)])) +
    coord_cartesian(ylim = c(0, 118)) +
    labs(title = "Screen use just before sleep: class and Korea",
         subtitle = "Share of nights, averaged per person. Roughly comparable measures only.",
         x = NULL, y = "% of nights") +
    theme_minimal(base_size = 13)
}
