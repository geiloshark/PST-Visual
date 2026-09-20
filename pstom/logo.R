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

# Stylised shark silhouette. Coordinates are deliberately simple so the
# artwork remains crisp when the sticker is rendered at small sizes.
shark <- data.frame(
  x = c(
    0.10, 0.19, 0.48, 0.55, 0.56, 0.60, 0.76, 0.84, 0.79,
    0.88, 0.80, 0.84, 0.76, 0.61, 0.58, 0.55, 0.48, 0.33,
    0.25, 0.22, 0.16
  ),
  y = c(
    0.68, 0.75, 0.76, 0.91, 0.76, 0.73, 0.69, 0.81, 0.67,
    0.59, 0.61, 0.48, 0.59, 0.57, 0.53, 0.58, 0.57, 0.56,
    0.43, 0.57, 0.60
  )
)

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