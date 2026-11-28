#!/usr/bin/env Rscript
# Draw the revision's shared-scale trajectories from the established daily aggregate table.

suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
})
script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)))
root <- dirname(dirname(dirname(script_path)))
apa <- "--apa" %in% commandArgs(trailingOnly = TRUE)
daily <- read.csv(file.path(
  root, "results", "published-aggregate", "r2r3", "figure2_pomp_daily_means.csv"
))
labels <- c("Positive affect", "Negative affect", "Hope", "Academic stress", "Need satisfaction")
ranges <- c("1–6", "1–6", "1–8", "1–10", "1–6")
colors <- c("#1F4E9A", "#C75B17", "#1B7837", "#8C510A", "#542788")
stopifnot(nrow(daily) == 35, setequal(daily$variable, labels),
          !anyDuplicated(daily[c("variable", "day")]),
          all(daily$day %in% 1:7), all(daily$n > 0),
          all(daily$ci_low <= daily$mean_pomp & daily$mean_pomp <= daily$ci_high))
limits <- c(25, 70)
stopifnot(all(daily$ci_low >= limits[1] & daily$ci_high <= limits[2]))
plot_daily <- function(i) {
  ggplot(daily[daily$variable == labels[i], ], aes(day, mean_pomp)) +
    annotate("rect", xmin = 3.5, xmax = 5.5, ymin = -Inf, ymax = Inf, fill = "grey92") +
    geom_ribbon(aes(ymin = ci_low, ymax = ci_high), fill = colors[i], alpha = 0.18) +
    geom_line(color = colors[i], linewidth = 0.6) +
    geom_point(color = colors[i], fill = "white", shape = 21, size = 1.7, stroke = 0.55) +
    scale_x_continuous(
      breaks = 1:7,
      labels = if (apa) as.character(1:7) else
        paste0(1:7, "\n", c("Wed", "Thu", "Fri", "Sat", "Sun", "Mon", "Tue"))
    ) +
    scale_y_continuous(breaks = c(25, 40, 55, 70), expand = expansion(0)) +
    coord_cartesian(ylim = limits) +
    labs(title = paste0(labels[i], " (", ranges[i], ")"),
         x = if (apa) "Diary day" else NULL,
         y = if (apa) "Mean POMP score" else NULL) +
    theme_classic(base_size = if (apa) 9 else 8, base_family = if (apa) "Arial" else "sans") +
    theme(plot.title = element_text(face = "bold", size = if (apa) 9.5 else 8),
          axis.text = element_text(size = if (apa) 8.5 else 7, color = "black"),
          plot.margin = margin(5, 7, 6, 7))
}
figure <- wrap_plots(lapply(seq_along(labels), plot_daily), ncol = 3)
if (!apa) {
  figure <- figure + plot_annotation(
    caption = "Vertical axis: mean POMP score     Horizontal axis: diary day\nShaded: weekend school days. Bands: descriptive 95% confidence intervals.",
    theme = theme(plot.caption = element_text(family = "sans", size = 8, hjust = 0))
  )
}
output_dir <- file.path(root, "output", "runtime", if (apa) "figures_apa" else "figures")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
stem <- file.path(output_dir, "Figure_3_pomp_r2r3")
svglite::svglite(paste0(stem, ".svg"), width = 6.25, height = 4.45, bg = "white")
print(figure)
grDevices::dev.off()
ggsave(paste0(stem, ".png"), figure, device = ragg::agg_png,
       width = 6.25, height = 4.45, dpi = 300, bg = "white")
if (identical(Sys.info()[["sysname"]], "Darwin")) {
  grDevices::quartz(type = "pdf", file = paste0(stem, ".pdf"),
                    width = 6.25, height = 4.45, family = "Arial")
  print(figure)
  grDevices::dev.off()
} else {
  grDevices::cairo_pdf(paste0(stem, ".pdf"), width = 6.25, height = 4.45, family = "sans")
  print(figure)
  grDevices::dev.off()
}
