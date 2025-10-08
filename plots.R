suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(stringr); library(purrr); library(tidyr); library(grid); library(ggh4x)
})

# 1) add once at the top with your other libs
# install.packages("lemon")  # if not installed yet
library(lemon)

# Ensure output folder
out_dir <- "images"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)


# --- Variables to plot ---
vars_to_plot <- c(
  "precipitation","temperature","max_temperature","min_temperature",
  "relative_humidity","wind_speed","wind_gust"
)

# --- Pretty names + units ---
pretty_var <- function(v) dplyr::case_when(
  v == "max_temperature"   ~ "Maximum Temperature",
  v == "min_temperature"   ~ "Minimum Temperature",
  v == "relative_humidity" ~ "Relative Humidity",
  v == "wind_speed"        ~ "Wind Speed",
  v == "wind_gust"         ~ "Wind Gust",
  TRUE ~ stringr::str_to_title(gsub("_"," ", v))
)

# Adjust units if yours differ
unit_for <- function(v) {
  u <- c(
    precipitation     = "mm",
    temperature       = "°C",
    max_temperature   = "°C",
    min_temperature   = "°C",
    relative_humidity = "%",
    wind_speed        = "m/s",
    wind_gust         = "m/s"
  )
  if (!v %in% names(u)) "" else u[[v]]
}

label_with_unit <- function(v) {
  u <- unit_for(v)
  if (nchar(u)) paste0(pretty_var(v), " (", u, ")") else pretty_var(v)
}

# --- Binning + frequency (shared x across locations) ---
compute_bins <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 2) return(range(x) + c(-0.5, 0.5))
  r  <- range(x); bw <- 2 * IQR(x, na.rm = TRUE) / (length(x)^(1/3))
  if (!is.finite(bw) || bw <= 0) bw <- diff(r) / 30
  br <- seq(r[1], r[2], by = bw); if (length(br) < 2) br <- seq(r[1], r[2], length.out = 5)
  br
}

build_freq_df <- function(data, var_name) {
  stopifnot("location" %in% names(data))
  if (!var_name %in% names(data)) return(NULL)
  x <- suppressWarnings(as.numeric(data[[var_name]])); x <- x[is.finite(x)]
  if (!length(x)) return(NULL)
  
  br   <- compute_bins(x)
  mids <- (br[-length(br)] + br[-1]) / 2
  
  freq_df <- data %>%
    transmute(location, value = suppressWarnings(as.numeric(.data[[var_name]]))) %>%
    filter(is.finite(value)) %>%
    mutate(bin = findInterval(value, br, rightmost.closed = TRUE, all.inside = TRUE)) %>%
    filter(bin >= 1 & bin <= length(mids)) %>%
    group_by(location, bin) %>%
    summarise(freq = n(), .groups = "drop") %>%
    mutate(x_mid = mids[bin])
  
  list(freq = freq_df, xlims = range(br), xbreak = pretty(range(br), n = 7))
}




plot_freq_by_location <- function(freq_info, var_name) {
  if (is.null(freq_info) || nrow(freq_info$freq) == 0) return(NULL)
  y_max    <- max(freq_info$freq$freq, na.rm = TRUE)
  y_breaks <- pretty(c(0, y_max), n = 6)
  
  ggplot(freq_info$freq, aes(x = x_mid, y = freq)) +
    geom_point(size = 1.6, color = "#2C7FB8", alpha = 0.9) +
    geom_line(linewidth = 0.5, color = "#2C7FB8", alpha = 0.9) +
    
    ggh4x::facet_wrap2(~ location, scales = "fixed", axes = "x") +
    scale_x_continuous(breaks = freq_info$xbreak,
                       limits = freq_info$xlims,
                       expand = expansion(mult = 0.01)) +
    scale_y_continuous(breaks = y_breaks,
                       limits = c(0, max(y_breaks)),
                       expand = expansion(mult = 0.02)) +
    labs(
      title = paste0(pretty_var(var_name), " per Location"),
      x = label_with_unit(var_name),
      y = "Days"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title       = element_text(face = "bold"),
      strip.text       = element_text(face = "bold", size = 13),  # bigger location titles
      panel.grid.minor = element_blank(),
      panel.border     = element_rect(color = "grey35", fill = NA, linewidth = 0.6),
      axis.ticks       = element_line(),
      axis.ticks.length= unit(2, "pt"),
      panel.spacing    = unit(0.8, "lines")
    )
}

# --- Generate one PDF per variable into ./images ---
out_dir <- "images"; if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

purrr::walk(vars_to_plot, function(v) {
  if (!v %in% names(df)) { message("Skipping missing variable: ", v); return(invisible(NULL)) }
  df[[v]] <- suppressWarnings(as.numeric(df[[v]]))
  info <- build_freq_df(df, v); if (is.null(info) || is.null(info$freq) || nrow(info$freq) == 0) { message("No data for ", v); return(invisible(NULL)) }
  
  p <- plot_freq_by_location(info, v); if (is.null(p)) { message("Plot failed for ", v); return(invisible(NULL)) }
  
  file_stub <- paste0(gsub(" ", "_", tolower(pretty_var(v))), "_per_location")
  ggsave(file.path(out_dir, paste0(file_stub, ".pdf")), p,
         device = cairo_pdf, width = 11.69, height = 8.27, limitsize = FALSE) # A4 landscape
})