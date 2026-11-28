#!/usr/bin/env Rscript

# Publication-ready analytical framework figure.
# This redraw preserves the visual language of the original model diagram while
# aligning labels with the final associational analysis and evidence hierarchy.

suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
  library(ragg)
  library(svglite)
  library(jsonlite)
})

script_arg <- grep("^--file=", commandArgs(), value = TRUE)
if (length(script_arg) != 1L) stop("Run this file with Rscript.")
script_path <- normalizePath(sub("^--file=", "", script_arg))
rebuild_root <- dirname(dirname(script_path))
apa <- "--apa" %in% commandArgs(trailingOnly = TRUE)
revision <- apa || "--revision" %in% commandArgs(trailingOnly = TRUE)
output_dir <- if (apa) {
  file.path(rebuild_root, "output", "r2r3", "figures_apa")
} else if (revision) {
  file.path(rebuild_root, "output", "r2r3", "figures")
} else {
  file.path(rebuild_root, "output", "publication_assets_v2", "figures", "main")
}
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

font_family <- "Arial"
ink <- "#171717"
muted <- "#555555"
peach <- "#F8E5D5"
blue <- "#E4EEF8"
green <- "#E6F1D9"
lavender <- "#EEE8F5"
label_size <- function(size) if (apa) max(size, 2.9) else size

box_layer <- function(xmin, xmax, ymin, ymax, label, fill, size = 3.05) {
  list(
    annotate(
      "rect", xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
      fill = fill, color = ink, linewidth = 0.42
    ),
    annotate(
      "text", x = (xmin + xmax) / 2, y = (ymin + ymax) / 2,
      label = label, family = font_family, size = label_size(size),
      fontface = "bold", lineheight = 0.97, color = ink
    )
  )
}

path_layer <- function(x, y, xend, yend, dashed = FALSE, curvature = 0) {
  params <- list(
    x = x, y = y, xend = xend, yend = yend,
    color = ink, linewidth = 0.46,
    linetype = if (dashed) "22" else "solid",
    arrow = grid::arrow(length = grid::unit(1.7, "mm"), type = "closed")
  )
  if (curvature == 0) {
    do.call(annotate, c(list(geom = "segment"), params))
  } else {
    do.call(annotate, c(list(geom = "curve", curvature = curvature), params))
  }
}

path_via_layer <- function(x, y, xmid, ymid, xend, yend) {
  list(
    annotate(
      "segment", x = x, y = y, xend = xmid, yend = ymid,
      color = ink, linewidth = 0.46
    ),
    annotate(
      "segment", x = xmid, y = ymid, xend = xend, yend = yend,
      color = ink, linewidth = 0.46,
      arrow = grid::arrow(length = grid::unit(1.7, "mm"), type = "closed")
    )
  )
}

panel_theme <- function(title_size = 10.2) {
  theme_void(base_family = font_family) +
    theme(
      plot.title = element_text(
        face = "bold", size = title_size, hjust = 0,
        margin = margin(b = 4), color = ink
      ),
      plot.margin = margin(2, 5, 3, 5),
      plot.background = element_rect(fill = "white", color = NA)
    )
}

# Panel A: the primary same-day framework and secondary indirect-association paths.
panel_a <- ggplot() +
  coord_cartesian(xlim = c(0, 12), ylim = c(0, 6.25), clip = "off") +
  annotate(
    "text", x = 0.25, y = 5.72,
    label = "Participant means and diary day included as covariates (not shown)",
    hjust = 0, family = font_family, fontface = "italic", size = label_size(2.8),
    color = muted
  ) +
  annotate(
    "segment", x = 0.25, xend = 11.75, y = 5.45, yend = 5.45,
    linewidth = 0.46, linetype = "22", color = ink
  ) +
  annotate(
    "text", x = 0.25, y = 5.12,
    label = "Person-mean-centered daily variables (day t)",
    hjust = 0, family = font_family, fontface = "italic", size = label_size(2.8),
    color = muted
  ) +
  box_layer(1.05, 3.15, 3.62, 4.55, "Hope\n(day t)", peach) +
  box_layer(1.05, 3.15, 1.35, 2.28,
            if (revision) "Academic stress\n(day t)" else "Academic Stress\n(day t)",
            peach, if (revision) 2.70 else 3.05) +
  box_layer(4.85, 7.35, 2.42, 3.68, "Psychological\nneed satisfaction\n(day t)", blue, 2.72) +
  box_layer(9.05, 11.25, 3.62, 4.55, "Positive affect\n(day t)", green) +
  box_layer(9.05, 11.25, 1.35, 2.28, "Negative affect\n(day t)", green) +
  path_layer(3.15, 4.08, 9.05, if (revision) 4.12 else 4.08) +
  path_layer(3.15, 4.00, 4.85, 3.22) +
  path_via_layer(3.15, 3.70, 4.45, 2.24, 9.05, if (revision) 1.87 else 1.92) +
  path_layer(3.15, 1.82, 4.85, 2.88) +
  path_layer(3.15, 1.82, 9.05, if (revision) 1.61 else 1.82) +
  path_layer(7.35, 3.24, 9.05, if (revision) 3.83 else 4.02) +
  path_layer(7.35, 2.86, 9.05, if (revision) 2.15 else 1.92) +
  labs(title = "A  Same-day within-person analytical framework") +
  panel_theme(10.4)

# Panel B: the cross-level gender interaction is exploratory.
panel_b <- ggplot() +
  coord_cartesian(xlim = c(0, 6.5), ylim = c(0, 5.1), clip = "off") +
  annotate(
    "text", x = 0.18, y = 4.55,
    label = "Between-person variable", hjust = 0,
    family = font_family, fontface = "italic", size = label_size(2.75), color = muted
  ) +
  annotate(
    "segment", x = 0.18, xend = 6.30, y = 4.27, yend = 4.27,
    linewidth = 0.46, linetype = "22", color = ink
  ) +
  annotate(
    "text", x = 0.18, y = 3.94,
    label = "Within-person association (day t)", hjust = 0,
    family = font_family, fontface = "italic", size = label_size(2.75), color = muted
  ) +
  box_layer(2.10, 4.40, 2.78, 3.52, "Gender\n(between person)", lavender, 2.52) +
  box_layer(0.40, 2.15, 0.72, 1.62, "Hope\n(day t)", peach, 2.95) +
  box_layer(4.20, 6.30, 0.72, 1.62, "Negative affect\n(day t)", green, 2.58) +
  path_layer(2.15, 1.17, 4.20, 1.17) +
  path_layer(3.25, 2.78, 3.25, 1.21, dashed = TRUE) +
  labs(title = "B  Exploratory Hope x Gender model") +
  panel_theme(8.8)

# Panel C: predictor-to-next-day paths plus outcome-specific stability controls.
panel_c <- ggplot() +
  coord_cartesian(xlim = c(0, 10.2), ylim = c(0, 5.1), clip = "off") +
  annotate(
    "text", x = 0.22, y = 4.55,
    label = if (apa) "Covariates: participant means and diary day" else
      "Participant means and diary day included as covariates (not shown)",
    hjust = 0, family = font_family, fontface = "italic", size = label_size(2.48),
    color = muted
  ) +
  annotate(
    "segment", x = 0.22, xend = 9.96, y = 4.27, yend = 4.27,
    linewidth = 0.46, linetype = "22", color = ink
  ) +
  annotate("text", x = 1.45, y = 3.88, label = "Day t", family = font_family,
           fontface = "bold", size = label_size(2.8), color = ink) +
  annotate("text", x = 8.45, y = 3.88, label = "Day t + 1", family = font_family,
           fontface = "bold", size = label_size(2.8), color = ink) +
  box_layer(0.25, 2.65, 2.70, 3.47, "Hope\n(day t)", peach, 2.62) +
  box_layer(0.25, 2.65, 1.05, 1.82, "Academic Stress\n(day t)", peach, 2.32) +
  box_layer(4.45, 6.45, 3.33, 4.10, "Positive affect\n(day t)", blue, 2.05) +
  box_layer(4.45, 6.45, 0.10, 0.87, "Negative affect\n(day t)", blue, 2.05) +
  box_layer(7.42, 9.72, 2.70, 3.47, "Positive affect\n(day t + 1)", green, 2.62) +
  box_layer(7.42, 9.72, 1.05, 1.82, "Negative affect\n(day t + 1)", green, 2.62) +
  path_layer(2.65, 3.08, 7.42, if (revision) 3.12 else 3.08) +
  path_layer(2.65, 2.90, 7.42, if (revision) 1.68 else 1.48) +
  path_layer(2.65, 1.58, 7.42, if (revision) 2.88 else 3.00) +
  path_layer(2.65, 1.43, 7.42, 1.43) +
  path_layer(6.45, 3.72, 7.42, 3.33, dashed = TRUE) +
  path_layer(6.45, 0.48, 7.42, 1.16, dashed = TRUE) +
  labs(title = "C  Exploratory prior-day models") +
  panel_theme(8.8)

if (revision) {
  # The upper detour keeps the stress-to-positive-affect path clear of the mediator box.
  same_day <- panel_a + labs(title = NULL) +
    annotate("segment", x = c(3.15, 4.16), y = c(2.15, 4.76),
             xend = c(4.16, 8.64), yend = c(4.76, 4.76),
             color = ink, linewidth = 0.46) +
    path_layer(8.64, 4.76, 9.05, 4.40)

  reverse <- ggplot() +
    coord_cartesian(xlim = c(0, 12), ylim = c(0, 3.2), clip = "off") +
    box_layer(0.38, 4.15, 0.91, 2.45, "Positive and negative affect\n(day t)", blue, 2.95) +
    box_layer(7.46, 11.64, 0.80, 2.55,
              "Hope, academic stress, or\nneed satisfaction (day t + 1)", green, 2.95) +
    path_layer(4.15, 1.68, 7.46, 1.68) +
    annotate("text", x = 6, y = 0.30,
             label = "Each model adjusts for the prior value of its outcome.",
             family = font_family, size = label_size(2.75), color = muted) +
    labs(title = "C  Reverse prior-day models") +
    panel_theme(8.8)

  exploratory <- (panel_b + labs(title = "A  Hope × Gender")) +
    (panel_c + labs(title = "B  Forward prior-day models")) + reverse +
    plot_layout(design = c(area(1, 1, 1, 2), area(1, 3, 1, 5), area(2, 1, 2, 5)),
                heights = c(1.15, 0.72))
  exploratory_width <- if (apa) 9.4 else 8.4
  exploratory_height <- if (apa) 4.15 else 4.65
  save_revision <- function(plot, stem, width, height) {
    ggsave(file.path(output_dir, paste0(stem, ".png")), plot,
           device = ragg::agg_png, width = width, height = height, dpi = 300, bg = "white")
    pdf_file <- file.path(output_dir, paste0(stem, ".pdf"))
    if (identical(Sys.info()[["sysname"]], "Darwin")) {
      grDevices::quartz(type = "pdf", file = pdf_file, width = width, height = height,
                        family = font_family)
      print(plot)
      grDevices::dev.off()
    } else {
      ggsave(pdf_file, plot, device = grDevices::cairo_pdf,
             width = width, height = height, family = font_family)
    }
  }
  save_revision(same_day, "Figure_1_same_day_r2r3", 6.25, 2.65)
  save_revision(exploratory, "Figure_S4_exploratory_models", exploratory_width, exploratory_height)
  quit(save = "no")
}

figure_design <- c(
  area(t = 1, l = 1, b = 1, r = 5),
  area(t = 2, l = 1, b = 2, r = 2),
  area(t = 2, l = 3, b = 2, r = 5)
)

figure_1 <- panel_a + panel_b + panel_c +
  plot_layout(design = figure_design, heights = c(1.12, 1)) +
  plot_annotation(
    theme = theme(
      plot.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(5, 5, 5, 5)
    )
  )

width_mm <- 183
height_mm <- 124
width_in <- width_mm / 25.4
height_in <- height_mm / 25.4
stem <- file.path(output_dir, "Figure_1_analytical_framework")

svglite::svglite(paste0(stem, ".svg"), width = width_in, height = height_in)
print(figure_1)
dev.off()

if (identical(Sys.info()[["sysname"]], "Darwin")) {
  grDevices::quartz(
    type = "pdf", file = paste0(stem, ".pdf"),
    width = width_in, height = height_in, family = font_family
  )
} else if (identical(Sys.getenv("HOPE_DIARY_USE_CAIRO_PDF"), "1")) {
  grDevices::cairo_pdf(
    paste0(stem, ".pdf"), width = width_in, height = height_in,
    family = "Helvetica"
  )
} else {
  grDevices::pdf(
    paste0(stem, ".pdf"), width = width_in, height = height_in,
    family = "Helvetica", useDingbats = FALSE
  )
}
print(figure_1)
dev.off()

ragg::agg_png(
  paste0(stem, ".png"), width = width_in, height = height_in,
  units = "in", res = 300, background = "white"
)
print(figure_1)
dev.off()

ragg::agg_tiff(
  paste0(stem, ".tiff"), width = width_in, height = height_in,
  units = "in", res = 600, compression = "lzw", background = "white"
)
print(figure_1)
dev.off()

message("Analytical framework figure written to: ", output_dir)
