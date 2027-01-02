# Colours and theme of all plots

plot_colours <- c(
  blue = "#257de0", orange = "#f47230", aqua = "#00b894", purple = "#b0347f", grey = "#9a9a9a"
)
plot_text <- "#333333"
plot_grid <- "#e6e6e6"

theme_subspace <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.grid.major = ggplot2::element_line(colour = plot_grid, linewidth = 0.3),
      panel.grid.minor = ggplot2::element_blank(),
      text = ggplot2::element_text(colour = plot_text),
      axis.text = ggplot2::element_text(colour = plot_text),
      axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 7)),
      axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 7)),
      strip.text = ggplot2::element_text(colour = plot_text),
      plot.subtitle = ggplot2::element_text(size = 9.5),
      plot.caption = ggplot2::element_text(size = 8.5, hjust = 0),
      legend.position = "bottom"
    )
}

has_ggplot2 <- function() requireNamespace("ggplot2", quietly = TRUE)

need_ggplot2 <- function() {
  if (!has_ggplot2()) {
    stop(
      "Plots need the package 'ggplot2'. Install it with install.packages(\"ggplot2\").",
      call. = FALSE
    )
  }
}

# used inside `ggplot2::aes()`
utils::globalVariables(".data")
