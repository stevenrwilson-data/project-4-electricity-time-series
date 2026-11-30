## ===========================================================================
## Steven R Wilson data portfolio: shared ggplot2 chart theme
## Matches the site: navy field, sand titles, salmon text, site palette.
## Same settings as srw-charts.mplstyle, so R and Python charts match.
##
## Use in every R chart script:
##     source("path/to/srw-charts-theme.R")
##     ggplot(df, aes(x, y, colour = group)) + geom_point() +
##       theme_srw() + scale_colour_srw()
##
## Requires the Montserrat font installed on the machine that draws the chart.
## ===========================================================================

library(ggplot2)

srw_colors <- c(
  field   = "#041f2c",  # page background
  panel   = "#062836",  # plot area
  sand    = "#e0d68a",  # titles
  salmon  = "#f7a399",  # body text, axis labels
  tick    = "#e8c9bf",  # tick labels
  frame   = "#3d5560"   # axis lines, ticks, legend border
)

srw_palette <- c("#e0d68a", "#f7a399", "#7cc6b4", "#c4a64a", "#b86c6c", "#6fa8c9")

theme_srw <- function(base_size = 11, base_family = "Montserrat") {
  theme_minimal(base_size = base_size, base_family = base_family) %+replace%
    theme(
      plot.background   = element_rect(fill = srw_colors[["field"]], colour = NA),
      panel.background  = element_rect(fill = srw_colors[["panel"]], colour = NA),
      text              = element_text(colour = srw_colors[["salmon"]]),
      plot.title        = element_text(colour = srw_colors[["sand"]], face = "bold",
                                       size = rel(1.27), hjust = 0.5,
                                       margin = margin(b = 12)),
      plot.subtitle     = element_text(colour = srw_colors[["salmon"]], hjust = 0.5,
                                       margin = margin(b = 10)),
      axis.title        = element_text(colour = srw_colors[["salmon"]]),
      axis.text         = element_text(colour = srw_colors[["tick"]], size = rel(0.91)),
      axis.line         = element_line(colour = srw_colors[["frame"]], linewidth = 0.4),
      axis.ticks        = element_line(colour = srw_colors[["frame"]], linewidth = 0.4),
      panel.grid.major.y = element_line(colour = alpha(srw_colors[["salmon"]], 0.12),
                                        linewidth = 0.4),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      legend.background = element_rect(fill = srw_colors[["panel"]],
                                       colour = srw_colors[["frame"]]),
      legend.key        = element_rect(fill = NA, colour = NA),
      legend.text       = element_text(colour = srw_colors[["salmon"]], size = rel(0.91)),
      legend.title      = element_text(colour = srw_colors[["sand"]]),
      strip.text        = element_text(colour = srw_colors[["sand"]], face = "bold"),
      plot.margin       = margin(14, 14, 14, 14)
    )
}

scale_colour_srw <- function(...) scale_colour_manual(values = srw_palette, ...)
scale_fill_srw   <- function(...) scale_fill_manual(values = srw_palette, ...)

## Save at the same size and resolution as the Python charts
ggsave_srw <- function(filename, plot = last_plot(), width = 8, height = 5, dpi = 200) {
  ggsave(filename, plot, width = width, height = height, dpi = dpi,
         bg = srw_colors[["field"]])
}
