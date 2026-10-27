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
output_dir <- file.path(
  rebuild_root, "output", "publication_assets_v2", "figures", "main"
)
qa_dir <- file.path(rebuild_root, "output", "publication_assets_v2", "qa")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(qa_dir, recursive = TRUE, showWarnings = FALSE)
nature_figure_root <- path.expand("~/.codex/skills/nature-figure")
alignment_helper <- file.path(nature_figure_root, "scripts", "panel_alignment.R")
if (file.exists(alignment_helper)) {
  source(alignment_helper)
} else {
  # Public copy: the optional panel-alignment QA helper used during figure
  # production is not distributed. Without it, the QA step is skipped; the
  # figure content and layout are unaffected.
  require_patchwork_panel_alignment <- function(...) invisible(NULL)
}

# Measure the rendered grid viewports because this figure intentionally uses a
# full-width hero panel above two unequal-width supporting panels.
write_patchwork_panel_layout <- function(
  plot, manifest_path, width_in, height_in,
  panel_ids = NULL, row_groups = NULL, column_groups = NULL,
  exemptions = list()
) {
  probe_path <- tempfile(fileext = ".png")
  ragg::agg_png(
    probe_path, width = width_in, height = height_in,
    units = "in", res = 300, background = "white"
  )
  device_open <- TRUE
  on.exit({
    if (device_open) grDevices::dev.off()
    unlink(probe_path)
  }, add = TRUE)

  print(plot)
  grid::grid.force()
  viewport_names <- grid::grid.ls(viewports = TRUE, grobs = FALSE, print = FALSE)$name
  panel_viewports <- viewport_names[grepl("^panel;", viewport_names)]
  if (length(panel_viewports) < 2) {
    panel_viewports <- viewport_names[grepl("^panel-[0-9]+\\.", viewport_names)]
  }
  if (length(panel_viewports) < 2) {
    stop("At least two rendered patchwork panel viewports are required", call. = FALSE)
  }

  rectangles <- lapply(panel_viewports, function(viewport_name) {
    grid::seekViewport(viewport_name)
    lower_left <- grid::deviceLoc(grid::unit(0, "npc"), grid::unit(0, "npc"), valueOnly = TRUE)
    upper_right <- grid::deviceLoc(grid::unit(1, "npc"), grid::unit(1, "npc"), valueOnly = TRUE)
    grid::upViewport(0)
    c(
      left = lower_left$x * 72,
      bottom = lower_left$y * 72,
      right = upper_right$x * 72,
      top = upper_right$y * 72
    )
  })
  rectangle_matrix <- do.call(rbind, rectangles)
  rectangle_matrix <- rectangle_matrix[
    order(-rectangle_matrix[, "top"], rectangle_matrix[, "left"]),
    , drop = FALSE
  ]

  if (is.null(panel_ids)) panel_ids <- letters[seq_len(nrow(rectangle_matrix))]
  if (length(panel_ids) != nrow(rectangle_matrix)) {
    stop("panel_ids must match the rendered patchwork panels", call. = FALSE)
  }
  row_values <- round(rectangle_matrix[, "top"], 3)
  col_values <- round(rectangle_matrix[, "left"], 3)
  row_levels <- sort(unique(row_values), decreasing = TRUE)
  col_levels <- sort(unique(col_values))

  panels <- lapply(seq_len(nrow(rectangle_matrix)), function(index) {
    row_index <- match(row_values[index], row_levels) - 1L
    col_index <- match(col_values[index], col_levels) - 1L
    list(
      id = panel_ids[index], bbox_pt = unname(rectangle_matrix[index, ]),
      grid_id = "patchwork-grid-1", row_start = row_index,
      row_stop = row_index + 1L, col_start = col_index,
      col_stop = col_index + 1L
    )
  })

  manifest <- list(
    schema_version = 1L, backend = "r-patchwork",
    figure = list(width_pt = width_in * 72, height_pt = height_in * 72),
    panels = panels, exemptions = exemptions
  )
  if (!is.null(row_groups)) manifest$row_groups <- lapply(row_groups, as.character)
  if (!is.null(column_groups)) manifest$column_groups <- lapply(column_groups, as.character)
  jsonlite::write_json(manifest, manifest_path, auto_unbox = TRUE, pretty = TRUE, digits = NA)

  grDevices::dev.off()
  device_open <- FALSE
  unlink(probe_path)
  invisible(manifest)
}

font_family <- "Arial"
ink <- "#171717"
muted <- "#555555"
peach <- "#F8E5D5"
blue <- "#E4EEF8"
green <- "#E6F1D9"
lavender <- "#EEE8F5"

box_layer <- function(xmin, xmax, ymin, ymax, label, fill, size = 3.05) {
  list(
    annotate(
      "rect", xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
      fill = fill, color = ink, linewidth = 0.42
    ),
    annotate(
      "text", x = (xmin + xmax) / 2, y = (ymin + ymax) / 2,
      label = label, family = font_family, size = size,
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
    hjust = 0, family = font_family, fontface = "italic", size = 2.8,
    color = muted
  ) +
  annotate(
    "segment", x = 0.25, xend = 11.75, y = 5.45, yend = 5.45,
    linewidth = 0.46, linetype = "22", color = ink
  ) +
  annotate(
    "text", x = 0.25, y = 5.12,
    label = "Person-mean-centered daily variables (day t)",
    hjust = 0, family = font_family, fontface = "italic", size = 2.8,
    color = muted
  ) +
  box_layer(1.05, 3.15, 3.62, 4.55, "Hope\n(day t)", peach) +
  box_layer(1.05, 3.15, 1.35, 2.28, "Academic Stress\n(day t)", peach) +
  box_layer(4.85, 7.35, 2.42, 3.68, "Psychological\nneed satisfaction\n(day t)", blue, 2.72) +
  box_layer(9.05, 11.25, 3.62, 4.55, "Positive affect\n(day t)", green) +
  box_layer(9.05, 11.25, 1.35, 2.28, "Negative affect\n(day t)", green) +
  path_layer(3.15, 4.08, 9.05, 4.08) +
  path_layer(3.15, 4.00, 4.85, 3.22) +
  path_via_layer(3.15, 3.70, 4.45, 2.24, 9.05, 1.92) +
  path_layer(3.15, 1.82, 4.85, 2.88) +
  path_layer(3.15, 1.82, 9.05, 1.82) +
  path_layer(7.35, 3.24, 9.05, 4.02) +
  path_layer(7.35, 2.86, 9.05, 1.92) +
  labs(title = "A  Same-day within-person analytical framework") +
  panel_theme(10.4)

# Panel B: the cross-level gender interaction is exploratory.
panel_b <- ggplot() +
  coord_cartesian(xlim = c(0, 6.5), ylim = c(0, 5.1), clip = "off") +
  annotate(
    "text", x = 0.18, y = 4.55,
    label = "Between-person variable", hjust = 0,
    family = font_family, fontface = "italic", size = 2.75, color = muted
  ) +
  annotate(
    "segment", x = 0.18, xend = 6.30, y = 4.27, yend = 4.27,
    linewidth = 0.46, linetype = "22", color = ink
  ) +
  annotate(
    "text", x = 0.18, y = 3.94,
    label = "Within-person association (day t)", hjust = 0,
    family = font_family, fontface = "italic", size = 2.75, color = muted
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
    label = "Participant means and diary day included as covariates (not shown)",
    hjust = 0, family = font_family, fontface = "italic", size = 2.48,
    color = muted
  ) +
  annotate(
    "segment", x = 0.22, xend = 9.96, y = 4.27, yend = 4.27,
    linewidth = 0.46, linetype = "22", color = ink
  ) +
  annotate("text", x = 1.45, y = 3.88, label = "Day t", family = font_family,
           fontface = "bold", size = 2.8, color = ink) +
  annotate("text", x = 8.45, y = 3.88, label = "Day t + 1", family = font_family,
           fontface = "bold", size = 2.8, color = ink) +
  box_layer(0.25, 2.65, 2.70, 3.47, "Hope\n(day t)", peach, 2.62) +
  box_layer(0.25, 2.65, 1.05, 1.82, "Academic Stress\n(day t)", peach, 2.32) +
  box_layer(4.45, 6.45, 3.33, 4.10, "Positive affect\n(day t)", blue, 2.05) +
  box_layer(4.45, 6.45, 0.10, 0.87, "Negative affect\n(day t)", blue, 2.05) +
  box_layer(7.42, 9.72, 2.70, 3.47, "Positive affect\n(day t + 1)", green, 2.62) +
  box_layer(7.42, 9.72, 1.05, 1.82, "Negative affect\n(day t + 1)", green, 2.62) +
  path_layer(2.65, 3.08, 7.42, 3.08) +
  path_layer(2.65, 2.90, 7.42, 1.48) +
  path_layer(2.65, 1.58, 7.42, 3.00) +
  path_layer(2.65, 1.43, 7.42, 1.43) +
  path_layer(6.45, 3.72, 7.42, 3.33, dashed = TRUE) +
  path_layer(6.45, 0.48, 7.42, 1.16, dashed = TRUE) +
  labs(title = "C  Exploratory prior-day models") +
  panel_theme(8.8)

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

require_patchwork_panel_alignment(
  figure_1,
  manifest_path = file.path(qa_dir, "Figure_1_analytical_framework.alignment-layout.json"),
  report_path = file.path(qa_dir, "Figure_1_analytical_framework.alignment.json"),
  overlay_svg = file.path(qa_dir, "Figure_1_analytical_framework.alignment.svg"),
  width_in = width_in,
  height_in = height_in,
  panel_ids = c("a", "b", "c"),
  exemptions = list(list(
    panels = c("a"),
    checks = c("column"),
    reason = "Panel A intentionally spans the full width above two supporting panels."
  )),
  audit_script = file.path(nature_figure_root, "scripts", "audit_panel_alignment.py"),
  python = Sys.which("python3"),
  tolerance_pt = 1.5,
  gutter_tolerance_pt = 1.5,
  strict = TRUE
)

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
