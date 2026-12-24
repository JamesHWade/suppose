# Palette and typography drawn from the package hex sticker.
suppose_theme <- function() {
  bslib::bs_theme(
    version = 5,
    bg = "#fbf8ff",
    fg = "#3b163f",
    primary = "#633b83",
    secondary = "#79508d",
    base_font = c("Avenir Next", "Avenir", "system-ui", "sans-serif"),
    heading_font = c("Avenir Next", "Avenir", "system-ui", "sans-serif"),
    "headings-font-weight" = "700",
    "border-color" = "#dfd3ec",
    "input-bg" = "#ffffff",
    "card-bg" = "#fffdf8",
    "border-radius" = "0.65rem"
  )
}

suppose_brand_mark <- function() {
  shiny::addResourcePath(
    "suppose-brand",
    system.file("www", package = "suppose")
  )
  shiny::tags$img(
    src = "suppose-brand/suppose-logo.png",
    alt = "Suppose: a fox watching dandelion seeds",
    width = 86,
    height = 100,
    class = "suppose-brand-mark"
  )
}

# A stylesheet or script from inst/www/<name>/, which Shiny serves once per page.
suppose_dependency <- function(name, stylesheet = NULL, script = NULL) {
  htmltools::htmlDependency(
    paste0("suppose-", name),
    as.character(utils::packageVersion("suppose")),
    src = file.path("www", name),
    package = "suppose",
    stylesheet = stylesheet,
    script = script
  )
}

# Shared by the plots that place text among their marks.
plot_background <- "#fbf8ff"

plot_theme <- function() {
  ink <- "#3b163f"
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      legend.position = "none",
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      plot.background = ggplot2::element_rect(
        fill = plot_background,
        colour = NA
      ),
      plot.title = ggplot2::element_text(face = "bold", colour = "#633b83"),
      plot.title.position = "plot",
      plot.subtitle = ggplot2::element_text(colour = ink),
      plot.caption = ggplot2::element_text(hjust = 0, colour = "#68606a"),
      plot.caption.position = "plot",
      strip.text = ggplot2::element_text(hjust = 0, face = "bold", colour = ink)
    )
}

# Text on the background color, so that no line runs through it. The argument that
# hides its border changed in ggplot2 4.0.0.
plot_label <- function(...) {
  no_border <- if (utils::packageVersion("ggplot2") >= "4.0.0") {
    list(border.colour = NA)
  } else {
    list(label.size = 0)
  }
  do.call(
    ggplot2::geom_label,
    c(
      list(
        ...,
        size = 3.3,
        fill = plot_background,
        label.padding = ggplot2::unit(0.1, "lines")
      ),
      no_border
    )
  )
}
