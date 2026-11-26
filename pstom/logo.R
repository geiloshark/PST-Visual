# Generate the pstom package hex sticker.
#
# Run from the package root:
#   Rscript logo.R
#
# Required packages:
#   install.packages(c("hexSticker", "ggplot2"))

library(ggplot2)
library(hexSticker)

navy <- "#082B55"
navy_dark <- "#031D3D"
teal <- "#0D8995"
seafoam <- "#9ED9CF"
white <- "#FFFFFF"

# Resolve paths relative to this script, whether run with Rscript or source().
script_path <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(script_path) > 0) {
  package_root <- dirname(normalizePath(sub("^--file=", "", script_path[1])))
} else {
  source_path <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  package_root <- if (is.null(source_path)) getwd() else dirname(normalizePath(source_path))
}

# This is the exact high-resolution shark silhouette extracted from the first
# sticker design, including its eye, mouth, gills, and characteristic fins.
shark_file <- file.path(package_root, "man", "figures", "shark-silhouette.png")
if (!file.exists(shark_file)) {
  stop("Missing shark artwork: ", shark_file)
}
shark_image <- data.frame(x = 0.48, y = 0.70, image = shark_file)

# Population trajectory and estimated reference points.
curve <- data.frame(
  x = seq(0.10, 0.88, length.out = 120)
)
curve$y <- 0.18 + 0.50 * curve$x^1.65

# Layered wave crests along the lower edge, matching the original sticker.
waves_back <- data.frame(x = seq(0, 1, length.out = 500))
waves_back$crest <- 0.235 +
  0.012 * sin(10 * pi * waves_back$x) +
  0.005 * sin(20 * pi * waves_back$x)

waves_front <- data.frame(x = seq(0, 1, length.out = 500))
waves_front$crest <- 0.205 +
  0.010 * sin(10 * pi * waves_front$x + pi / 2)

ref_x <- c(0.18, 0.50, 0.82)
refs <- data.frame(
  x = ref_x,
  y = approx(curve$x, curve$y, xout = ref_x)$y
)

artwork <- ggplot() +
  annotate(
    "rect",
    xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
    fill = navy
  ) +
  geom_ribbon(
    data = waves_back,
    aes(x = x, ymin = 0.12, ymax = crest),
    inherit.aes = FALSE,
    fill = "#167A88",
    colour = NA
  ) +
  geom_ribbon(
    data = waves_front,
    aes(x = x, ymin = 0.12, ymax = crest),
    inherit.aes = FALSE,
    fill = teal,
    colour = NA
  ) +
  geom_hline(
    yintercept = 0.22,
    colour = white,
    linewidth = 0.8,
    linetype = "dashed"
  ) +
  geom_line(
    data = curve,
    aes(x, y),
    colour = white,
    linewidth = 1.8,
    lineend = "round"
  ) +
  geom_segment(
    data = refs,
    aes(x = x, xend = x, y = 0.22, yend = y),
    colour = white,
    linewidth = 0.7,
    linetype = "dashed"
  ) +
  geom_point(
    data = refs,
    aes(x, y),
    shape = 21,
    size = 7,
    stroke = 1.8,
    colour = white,
    fill = seafoam
  ) +
  ggimage::geom_image(
    data = shark_image,
    aes(x = x, y = y, image = image),
    inherit.aes = FALSE,
    size = 0.76,
    by = "width",
    asp = 623 / 259
  ) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0.12, 1), clip = "off") +
  theme_void() +
  theme(
    plot.background = element_rect(fill = navy, colour = NA),
    panel.background = element_rect(fill = navy, colour = NA),
    plot.margin = margin(0, 0, 0, 0)
  )

output_dir <- file.path(package_root, "man", "figures")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

hexSticker::sticker(
  subplot = artwork,
  package = "pstom",
  p_size = 38,
  p_family = "sans",
  p_fontface = "bold",
  p_color = white,
  p_x = 1,
  p_y = 0.48,
  s_x = 1,
  s_y = 1.05,
  s_width = 1.42,
  s_height = 1.33,
  h_fill = teal,
  h_color = white,
  h_size = 3,
  spotlight = FALSE,
  url = "",
  filename = file.path(output_dir, "logo.png"),
  dpi = 1200
)

message("Created man/figures/logo.png")# Generate the pstom package hex sticker.
#
# Run from the package root:
#   Rscript logo.R
#
# Required packages:
#   install.packages(c("hexSticker", "ggplot2"))

library(ggplot2)
library(hexSticker)

navy <- "#082B55"
navy_dark <- "#031D3D"
teal <- "#0D8995"
seafoam <- "#9ED9CF"
white <- "#FFFFFF"

# Detailed shark control outline, ordered clockwise from the nose.
shark_control <- data.frame(
  x = c(
    0.100, 0.115, 0.140, 0.175, 0.220, 0.280, 0.350, 0.420,
    0.485, 0.525, 0.545, 0.555, 0.558, 0.560, 0.575, 0.605,
    0.650, 0.700, 0.745, 0.775, 0.805, 0.840, 0.815, 0.790,
    0.835, 0.875, 0.845, 0.810, 0.775, 0.740, 0.700, 0.660,
    0.620, 0.590, 0.575, 0.555, 0.525, 0.485, 0.440, 0.395,
    0.350, 0.315, 0.295, 0.275, 0.255, 0.235, 0.210, 0.180,
    0.150, 0.125
  ),
  y = c(
    0.680, 0.700, 0.720, 0.738, 0.750, 0.758, 0.762, 0.762,
    0.758, 0.790, 0.850, 0.905, 0.845, 0.770, 0.752, 0.735,
    0.720, 0.700, 0.690, 0.720, 0.770, 0.810, 0.735, 0.670,
    0.620, 0.585, 0.590, 0.610, 0.635, 0.600, 0.585, 0.575,
    0.565, 0.535, 0.505, 0.525, 0.555, 0.565, 0.568, 0.565,
    0.555, 0.520, 0.475, 0.435, 0.455, 0.500, 0.545, 0.575,
    0.605, 0.640
  )
)

# Densify each contour segment. This preserves intentional corners at the
# fins and tail while producing a high-resolution polygon of 400+ points.
densify_polygon <- function(points, points_per_segment = 9L) {
  closed <- rbind(points, points[1, , drop = FALSE])
  pieces <- lapply(seq_len(nrow(closed) - 1L), function(i) {
    data.frame(
      x = seq(closed$x[i], closed$x[i + 1L], length.out = points_per_segment),
      y = seq(closed$y[i], closed$y[i + 1L], length.out = points_per_segment)
    )
  })
  do.call(rbind, pieces)
}

shark <- densify_polygon(shark_control)

# Population trajectory and estimated reference points.
curve <- data.frame(
  x = seq(0.10, 0.88, length.out = 120)
)
curve$y <- 0.18 + 0.50 * curve$x^1.65

# Layered wave crests along the lower edge, matching the original sticker.
waves_back <- data.frame(x = seq(0, 1, length.out = 500))
waves_back$crest <- 0.235 +
  0.012 * sin(10 * pi * waves_back$x) +
  0.005 * sin(20 * pi * waves_back$x)

waves_front <- data.frame(x = seq(0, 1, length.out = 500))
waves_front$crest <- 0.205 +
  0.010 * sin(10 * pi * waves_front$x + pi / 2)

ref_x <- c(0.18, 0.50, 0.82)
refs <- data.frame(
  x = ref_x,
  y = approx(curve$x, curve$y, xout = ref_x)$y
)

artwork <- ggplot() +
  annotate(
    "rect",
    xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
    fill = navy
  ) +
  geom_ribbon(
    data = waves_back,
    aes(x = x, ymin = 0.12, ymax = crest),
    inherit.aes = FALSE,
    fill = "#167A88",
    colour = NA
  ) +
  geom_ribbon(
    data = waves_front,
    aes(x = x, ymin = 0.12, ymax = crest),
    inherit.aes = FALSE,
    fill = teal,
    colour = NA
  ) +
  geom_hline(
    yintercept = 0.22,
    colour = white,
    linewidth = 0.8,
    linetype = "dashed"
  ) +
  geom_line(
    data = curve,
    aes(x, y),
    colour = white,
    linewidth = 1.8,
    lineend = "round"
  ) +
  geom_segment(
    data = refs,
    aes(x = x, xend = x, y = 0.22, yend = y),
    colour = white,
    linewidth = 0.7,
    linetype = "dashed"
  ) +
  geom_point(
    data = refs,
    aes(x, y),
    shape = 21,
    size = 7,
    stroke = 1.8,
    colour = white,
    fill = seafoam
  ) +
  geom_polygon(
    data = shark,
    aes(x, y),
    fill = white,
    colour = white,
    linewidth = 0.3
  ) +
  # Eye and gill marks.
  annotate("point", x = 0.19, y = 0.685, size = 1.7, colour = navy_dark) +
  annotate(
    "segment",
    x = c(0.27, 0.285, 0.30),
    xend = c(0.275, 0.29, 0.305),
    y = c(0.70, 0.70, 0.70),
    yend = c(0.63, 0.63, 0.63),
    linewidth = 0.8,
    colour = navy_dark
  ) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0.12, 1), clip = "off") +
  theme_void() +
  theme(
    plot.background = element_rect(fill = navy, colour = NA),
    panel.background = element_rect(fill = navy, colour = NA),
    plot.margin = margin(0, 0, 0, 0)
  )

dir.create("man/figures", recursive = TRUE, showWarnings = FALSE)

hexSticker::sticker(
  subplot = artwork,
  package = "pstom",
  p_size = 38,
  p_family = "sans",
  p_fontface = "bold",
  p_color = white,
  p_x = 1,
  p_y = 0.48,
  s_x = 1,
  s_y = 1.05,
  s_width = 1.42,
  s_height = 1.33,
  h_fill = teal,
  h_color = white,
  h_size = 3,
  spotlight = FALSE,
  url = "",
  filename = "man/figures/logo.png",
  dpi = 1200
)

message("Created man/figures/logo.png")# Generate the pstom package hex sticker.
#
# Run from the package root:
#   Rscript logo.R
#
# Required packages:
#   install.packages(c("hexSticker", "ggplot2"))

library(ggplot2)
library(hexSticker)

navy <- "#082B55"
navy_dark <- "#031D3D"
teal <- "#0D8995"
seafoam <- "#9ED9CF"
white <- "#FFFFFF"

# Resolve paths relative to this script, whether run with Rscript or source().
script_path <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(script_path) > 0) {
  package_root <- dirname(normalizePath(sub("^--file=", "", script_path[1])))
} else {
  source_path <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  package_root <- if (is.null(source_path)) getwd() else dirname(normalizePath(source_path))
}

# This is the exact high-resolution shark silhouette extracted from the first
# sticker design, including its eye, mouth, gills, and characteristic fins.
shark_file <- file.path(package_root, "man", "figures", "shark-silhouette.png")
if (!file.exists(shark_file)) {
  stop("Missing shark artwork: ", shark_file)
}
shark_image <- data.frame(x = 0.48, y = 0.70, image = shark_file)

# Population trajectory and estimated reference points.
curve <- data.frame(
  x = seq(0.10, 0.88, length.out = 120)
)
curve$y <- 0.18 + 0.50 * curve$x^1.65

# Layered wave crests along the lower edge, matching the original sticker.
waves_back <- data.frame(x = seq(0, 1, length.out = 500))
waves_back$crest <- 0.235 +
  0.012 * sin(10 * pi * waves_back$x) +
  0.005 * sin(20 * pi * waves_back$x)

waves_front <- data.frame(x = seq(0, 1, length.out = 500))
waves_front$crest <- 0.205 +
  0.010 * sin(10 * pi * waves_front$x + pi / 2)

ref_x <- c(0.18, 0.50, 0.82)
refs <- data.frame(
  x = ref_x,
  y = approx(curve$x, curve$y, xout = ref_x)$y
)

artwork <- ggplot() +
  annotate(
    "rect",
    xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
    fill = navy
  ) +
  geom_ribbon(
    data = waves_back,
    aes(x = x, ymin = 0.12, ymax = crest),
    inherit.aes = FALSE,
    fill = "#167A88",
    colour = NA
  ) +
  geom_ribbon(
    data = waves_front,
    aes(x = x, ymin = 0.12, ymax = crest),
    inherit.aes = FALSE,
    fill = teal,
    colour = NA
  ) +
  geom_hline(
    yintercept = 0.22,
    colour = white,
    linewidth = 0.8,
    linetype = "dashed"
  ) +
  geom_line(
    data = curve,
    aes(x, y),
    colour = white,
    linewidth = 1.8,
    lineend = "round"
  ) +
  geom_segment(
    data = refs,
    aes(x = x, xend = x, y = 0.22, yend = y),
    colour = white,
    linewidth = 0.7,
    linetype = "dashed"
  ) +
  geom_point(
    data = refs,
    aes(x, y),
    shape = 21,
    size = 7,
    stroke = 1.8,
    colour = white,
    fill = seafoam
  ) +
  ggimage::geom_image(
    data = shark_image,
    aes(x = x, y = y, image = image),
    inherit.aes = FALSE,
    size = 0.76,
    by = "width",
    asp = 623 / 259
  ) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0.12, 1), clip = "off") +
  theme_void() +
  theme(
    plot.background = element_rect(fill = navy, colour = NA),
    panel.background = element_rect(fill = navy, colour = NA),
    plot.margin = margin(0, 0, 0, 0)
  )

output_dir <- file.path(package_root, "man", "figures")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

hexSticker::sticker(
  subplot = artwork,
  package = "pstom",
  p_size = 38,
  p_family = "sans",
  p_fontface = "bold",
  p_color = white,
  p_x = 1,
  p_y = 0.48,
  s_x = 1,
  s_y = 1.05,
  s_width = 1.42,
  s_height = 1.33,
  h_fill = teal,
  h_color = white,
  h_size = 3,
  spotlight = FALSE,
  url = "",
  filename = file.path(output_dir, "logo.png"),
  dpi = 1200
)

message("Created man/figures/logo.png")# Generate the pstom package hex sticker.
#
# Run from the package root:
#   Rscript logo.R
#
# Required packages:
#   install.packages(c("hexSticker", "ggplot2"))

library(ggplot2)
library(hexSticker)

navy <- "#082B55"
navy_dark <- "#031D3D"
teal <- "#0D8995"
seafoam <- "#9ED9CF"
white <- "#FFFFFF"

# Detailed shark control outline, ordered clockwise from the nose.
shark_control <- data.frame(
  x = c(
    0.100, 0.115, 0.140, 0.175, 0.220, 0.280, 0.350, 0.420,
    0.485, 0.525, 0.545, 0.555, 0.558, 0.560, 0.575, 0.605,
    0.650, 0.700, 0.745, 0.775, 0.805, 0.840, 0.815, 0.790,
    0.835, 0.875, 0.845, 0.810, 0.775, 0.740, 0.700, 0.660,
    0.620, 0.590, 0.575, 0.555, 0.525, 0.485, 0.440, 0.395,
    0.350, 0.315, 0.295, 0.275, 0.255, 0.235, 0.210, 0.180,
    0.150, 0.125
  ),
  y = c(
    0.680, 0.700, 0.720, 0.738, 0.750, 0.758, 0.762, 0.762,
    0.758, 0.790, 0.850, 0.905, 0.845, 0.770, 0.752, 0.735,
    0.720, 0.700, 0.690, 0.720, 0.770, 0.810, 0.735, 0.670,
    0.620, 0.585, 0.590, 0.610, 0.635, 0.600, 0.585, 0.575,
    0.565, 0.535, 0.505, 0.525, 0.555, 0.565, 0.568, 0.565,
    0.555, 0.520, 0.475, 0.435, 0.455, 0.500, 0.545, 0.575,
    0.605, 0.640
  )
)

# Densify each contour segment. This preserves intentional corners at the
# fins and tail while producing a high-resolution polygon of 400+ points.
densify_polygon <- function(points, points_per_segment = 9L) {
  closed <- rbind(points, points[1, , drop = FALSE])
  pieces <- lapply(seq_len(nrow(closed) - 1L), function(i) {
    data.frame(
      x = seq(closed$x[i], closed$x[i + 1L], length.out = points_per_segment),
      y = seq(closed$y[i], closed$y[i + 1L], length.out = points_per_segment)
    )
  })
  do.call(rbind, pieces)
}

shark <- densify_polygon(shark_control)

# Population trajectory and estimated reference points.
curve <- data.frame(
  x = seq(0.10, 0.88, length.out = 120)
)
curve$y <- 0.18 + 0.50 * curve$x^1.65

# Layered wave crests along the lower edge, matching the original sticker.
waves_back <- data.frame(x = seq(0, 1, length.out = 500))
waves_back$crest <- 0.235 +
  0.012 * sin(10 * pi * waves_back$x) +
  0.005 * sin(20 * pi * waves_back$x)

waves_front <- data.frame(x = seq(0, 1, length.out = 500))
waves_front$crest <- 0.205 +
  0.010 * sin(10 * pi * waves_front$x + pi / 2)

ref_x <- c(0.18, 0.50, 0.82)
refs <- data.frame(
  x = ref_x,
  y = approx(curve$x, curve$y, xout = ref_x)$y
)

artwork <- ggplot() +
  annotate(
    "rect",
    xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
    fill = navy
  ) +
  geom_ribbon(
    data = waves_back,
    aes(x = x, ymin = 0.12, ymax = crest),
    inherit.aes = FALSE,
    fill = "#167A88",
    colour = NA
  ) +
  geom_ribbon(
    data = waves_front,
    aes(x = x, ymin = 0.12, ymax = crest),
    inherit.aes = FALSE,
    fill = teal,
    colour = NA
  ) +
  geom_hline(
    yintercept = 0.22,
    colour = white,
    linewidth = 0.8,
    linetype = "dashed"
  ) +
  geom_line(
    data = curve,
    aes(x, y),
    colour = white,
    linewidth = 1.8,
    lineend = "round"
  ) +
  geom_segment(
    data = refs,
    aes(x = x, xend = x, y = 0.22, yend = y),
    colour = white,
    linewidth = 0.7,
    linetype = "dashed"
  ) +
  geom_point(
    data = refs,
    aes(x, y),
    shape = 21,
    size = 7,
    stroke = 1.8,
    colour = white,
    fill = seafoam
  ) +
  geom_polygon(
    data = shark,
    aes(x, y),
    fill = white,
    colour = white,
    linewidth = 0.3
  ) +
  # Eye and gill marks.
  annotate("point", x = 0.19, y = 0.685, size = 1.7, colour = navy_dark) +
  annotate(
    "segment",
    x = c(0.27, 0.285, 0.30),
    xend = c(0.275, 0.29, 0.305),
    y = c(0.70, 0.70, 0.70),
    yend = c(0.63, 0.63, 0.63),
    linewidth = 0.8,
    colour = navy_dark
  ) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0.12, 1), clip = "off") +
  theme_void() +
  theme(
    plot.background = element_rect(fill = navy, colour = NA),
    panel.background = element_rect(fill = navy, colour = NA),
    plot.margin = margin(0, 0, 0, 0)
  )

dir.create("man/figures", recursive = TRUE, showWarnings = FALSE)

hexSticker::sticker(
  subplot = artwork,
  package = "pstom",
  p_size = 38,
  p_family = "sans",
  p_fontface = "bold",
  p_color = white,
  p_x = 1,
  p_y = 0.48,
  s_x = 1,
  s_y = 1.05,
  s_width = 1.42,
  s_height = 1.33,
  h_fill = teal,
  h_color = white,
  h_size = 3,
  spotlight = FALSE,
  url = "",
  filename = "man/figures/logo.png",
  dpi = 1200
)

message("Created man/figures/logo.png")