decade_colours <- c(
  "1920" = "#3F66D6",
  "1930" = "#E0343A",
  "1940" = "#F58231",
  "1950" = "#D4A800",
  "1960" = "#3CB44B",
  "1970" = "#00B5CC",
  "1980" = "#9B30C4",
  "1990" = "#FF69B4",
  "2000" = "#A0693A",
  "2010" = "#00897B",
  "2020" = "#8A8A8A"
)

plot_palettes <- list(
  light = list(
    ink = "#212529",
    muted = "#D0D4D8",
    grid = "#E6E8EB",
    recession = "#6C757D",
    series = c("#0072B2", "#D55E00"),
    diverging = c(low = "#2166AC", mid = "#F7F7F7", high = "#B2182B")
  ),
  dark = list(
    ink = "#E9ECEF",
    muted = "#4B5259",
    grid = "#343A40",
    recession = "#ADB5BD",
    series = c("#56B4E9", "#E69F00"),
    diverging = c(low = "#4393C3", mid = "#2B3035", high = "#D6604D")
  )
)

plot_palette <- function(mode) {
  if (!mode %in% names(plot_palettes)) stop("Unknown colour mode: ", mode)
  plot_palettes[[mode]]
}

theme_macro <- function(mode = "light") {
  palette <- plot_palette(mode)
  theme_minimal(base_size = 13) +
    theme(
      text = element_text(colour = palette$ink),
      axis.text = element_text(colour = palette$ink),
      panel.grid.major = element_line(colour = palette$grid),
      panel.grid.minor = element_blank(),
      plot.background = element_rect(fill = NA, colour = NA),
      panel.background = element_rect(fill = NA, colour = NA),
      plot.title = element_text(face = "bold"),
      legend.position = "bottom"
    )
}

scale_colour_decade <- function(...) {
  scale_colour_manual(values = decade_colours, drop = FALSE, ...)
}

assert_decades_have_colours <- function(decades) {
  missing_decades <- setdiff(as.character(unique(decades)), names(decade_colours))
  if (length(missing_decades) > 0) {
    stop("No colour defined for decade(s) ", paste(missing_decades, collapse = ", "),
         ". Add them to decade_colours in R/plot_style.R.")
  }
}
