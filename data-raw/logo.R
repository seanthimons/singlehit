## Hex logo: 1854 Soho streets and cholera deaths from John Snow's map behind an
## exponential dose-response curve that passes through the Broad Street pump,
## in the "night" palette.
##
## Run with source("data-raw/logo.R"). It writes:
## - dev/logo/logo.png (gitignored): the full-size logo, 1039 x 1200 pixels;
## - man/figures/logo.png: the package logo for the README and pkgdown site,
##   scaled to 240 pixels high;
## - app/inst/app/www/logo.png: the same 240-pixel logo for the Shiny app sidebar;
## - app/inst/app/www/favicon.ico: the Shiny app favicon at 16, 32, and 48 pixels.
##
## The map data are the Snow.streets, Snow.pumps, and Snow.deaths tables from the
## HistData package. The first run downloads them as CSV files into
## dev/logo/snow/ and later runs reuse those copies.
## The wordmark uses the Open Sans font. If it is not installed, the script
## downloads it from Google Fonts for the current R session.

out_dir <- here::here("dev", "logo")
snow_dir <- file.path(out_dir, "snow")
dir.create(snow_dir, showWarnings = FALSE, recursive = TRUE)

read_snow <- function(table) {
  file <- file.path(snow_dir, paste0(table, ".csv"))
  if (!file.exists(file)) {
    url <- paste0("https://vincentarelbundock.github.io/Rdatasets/csv/HistData/", table, ".csv")
    ## Download to a temporary file so a failed download leaves no partial copy.
    download <- tempfile(fileext = ".csv")
    on.exit(unlink(download), add = TRUE)
    status <- tryCatch(
      utils::download.file(url, download, quiet = TRUE),
      error = function(e) cli::cli_abort("Could not download {.url {url}}.", parent = e)
    )
    if (status != 0L) {
      cli::cli_abort("Could not download {.url {url}} (status {status}).")
    }
    if (!file.copy(download, file)) {
      cli::cli_abort("Could not write {.path {file}}.")
    }
  }
  utils::read.csv(file)
}

streets <- read_snow("Snow.streets")
pumps <- read_snow("Snow.pumps")
deaths <- read_snow("Snow.deaths")

hexagon <- function(radius) {
  angle <- (c(90, 150, 210, 270, 330, 30, 90)) * pi / 180
  sf::st_polygon(list(cbind(radius * cos(angle), radius * sin(angle))))
}
poly_df <- function(radius) as.data.frame(sf::st_coordinates(hexagon(radius)))
clip_path <- function(xy, radius) {
  line <- sf::st_intersection(sf::st_sfc(sf::st_linestring(xy)), hexagon(radius))
  as.data.frame(sf::st_coordinates(line))
}

inner_radius <- 0.925

## Map units per hex unit, and where the pump lands in hex coordinates.
map_scale <- 6.2
pump_at <- c(0.06, 0.15)
pump <- pumps[pumps$label == "Broad St", c("x", "y")]
to_hex <- function(x, y) {
  cbind((x - pump$x) / map_scale + pump_at[1], (y - pump$y) / map_scale + pump_at[2])
}

street_lines <- lapply(split(streets, streets$street), function(s) sf::st_linestring(to_hex(s$x, s$y)))
street_lines <- sf::st_intersection(sf::st_sfc(street_lines), hexagon(inner_radius))
street_lines <- sf::st_cast(street_lines[!sf::st_is_empty(street_lines)], "MULTILINESTRING")
street_xy <- as.data.frame(sf::st_coordinates(street_lines))
street_xy$id <- interaction(street_xy$L1, street_xy$L2)

death_xy <- as.data.frame(to_hex(deaths$x, deaths$y))
names(death_xy) <- c("x", "y")
keep <- sf::st_within(sf::st_as_sf(death_xy, coords = c("x", "y")), hexagon(0.9), sparse = FALSE)[, 1]
death_xy <- death_xy[keep, ]

## Exponential model on a log-dose axis, placed so the median infectious dose
## (P = 0.5) sits on the pump. `decade` is the hex width of one log10 unit.
decade <- 0.42
curve_height <- 0.94
u <- seq(-4, 4, length.out = 800)
p <- -expm1(-log(2) * 10^u)
curve_df <- clip_path(cbind(pump_at[1] + u * decade, pump_at[2] + (p - 0.5) * curve_height), 0.95)

## Fade the map out behind the wordmark.
fade_top <- seq(-0.32, -0.46, length.out = 10)
fade_df <- do.call(
  rbind,
  lapply(seq_along(fade_top), function(i) {
    band <- sf::st_polygon(list(cbind(c(-1, 1, 1, -1, -1), c(-1, -1, fade_top[i], fade_top[i], -1))))
    cbind(as.data.frame(sf::st_coordinates(sf::st_intersection(band, hexagon(inner_radius)))[, 1:2]), band = i)
  })
)

ring_df <- rbind(cbind(poly_df(1), part = 1), cbind(poly_df(inner_radius), part = 2))

systemfonts::require_font("Open Sans", verbose = FALSE)
systemfonts::register_variant("wordmark", "Open Sans", weight = "ultrabold")

draw_logo <- function(pal, file) {
  plot <- ggplot2::ggplot() +
    ggplot2::geom_polygon(ggplot2::aes(.data$X, .data$Y), data = poly_df(inner_radius), fill = pal$bg) +
    ggplot2::geom_path(
      ggplot2::aes(.data$X, .data$Y, group = .data$id),
      data = street_xy,
      colour = pal$streets,
      linewidth = 0.55,
      lineend = "round"
    ) +
    ggplot2::geom_point(ggplot2::aes(.data$x, .data$y), data = death_xy, colour = pal$cases, size = 0.5, alpha = 0.8) +
    ggplot2::geom_polygon(
      ggplot2::aes(.data$X, .data$Y, group = .data$band),
      data = fade_df,
      fill = pal$bg,
      alpha = 0.2
    ) +
    ggplot2::geom_path(ggplot2::aes(.data$X, .data$Y), data = curve_df, colour = pal$bg, linewidth = 6.2) +
    ggplot2::geom_path(ggplot2::aes(.data$X, .data$Y), data = curve_df, colour = pal$curve, linewidth = 3.4) +
    ggplot2::annotate("point", x = pump_at[1], y = pump_at[2], size = 17.5, colour = pal$bg) +
    ggplot2::annotate(
      "point",
      x = pump_at[1],
      y = pump_at[2],
      size = 14.5,
      shape = 21,
      stroke = 1.4,
      colour = pal$accent,
      fill = pal$bg
    ) +
    ggplot2::annotate("point", x = pump_at[1], y = pump_at[2], size = 8.2, colour = pal$accent) +
    ggplot2::geom_polygon(ggplot2::aes(.data$X, .data$Y, subgroup = .data$part), data = ring_df, fill = pal$border) +
    ggplot2::annotate(
      "text",
      x = 0,
      y = -0.565,
      label = "singlehit",
      family = "wordmark",
      size = 9.6,
      colour = pal$text
    ) +
    ggplot2::coord_fixed(xlim = c(-sqrt(3) / 2, sqrt(3) / 2), ylim = c(-1, 1), expand = FALSE) +
    ggplot2::theme_void()

  ragg::agg_png(file, width = 1039, height = 1200, res = 300, background = "transparent")
  print(plot)
  invisible(grDevices::dev.off())
}

night <- list(
  bg = "#102A33",
  border = "#287D8E",
  streets = "#24505C",
  cases = "#3F8090",
  curve = "#F4E1D2",
  accent = "#F2A03D",
  text = "#F4E1D2"
)

logo_file <- file.path(out_dir, "logo.png")
draw_logo(night, logo_file)
logo <- magick::image_read(logo_file)

small <- magick::image_scale(logo, "x240")
magick::image_write(small, here::here("man", "figures", "logo.png"))
magick::image_write(small, here::here("app", "inst", "app", "www", "logo.png"))

## Pad the hexagon to a square before scaling it to each favicon size.
square <- magick::image_extent(logo, "1200x1200", color = "none")
favicon <- magick::image_join(lapply(c(16, 32, 48), function(size) {
  magick::image_scale(square, paste0(size, "x", size))
}))
magick::image_write(favicon, here::here("app", "inst", "app", "www", "favicon.ico"), format = "ico")

cli::cli_alert_success("Wrote the logo to {.path man/figures/logo.png} and the app logo and favicon.")
