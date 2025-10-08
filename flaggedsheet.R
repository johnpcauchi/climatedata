suppressPackageStartupMessages({
  library(dplyr); library(janitor); library(stringr); library(tidyr)
  library(readr); library(writexl); library(purrr); library(tools)
})

# ---------------- 0) Prep & helpers ----------------
out_dir <- "flagdata"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

clean_excel_text <- function(x) {
  if (is.null(x)) return(x)
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("[\\x00-\\x08\\x0B\\x0C\\x0E-\\x1F\\x7F]", " ", x, perl = TRUE)
  x <- iconv(x, from = "", to = "UTF-8", sub = " ")
  x
}

to_num <- function(v) suppressWarnings(as.numeric(v))

drop_list_cols <- function(df) {
  is_list <- vapply(df, is.list, logical(1))
  if (any(is_list)) df <- df[, !is_list, drop = FALSE]
  df
}

sanitize_df <- function(df) {
  df <- drop_list_cols(df)
  df <- df %>%
    mutate(across(where(is.logical), ~ ifelse(is.na(.), NA_character_, ifelse(.,"TRUE","FALSE"))))
  df <- df %>%
    mutate(across(where(is.character), clean_excel_text))
  df
}

# SIMPLIFIED: Extract locality from source_file
# Just remove "Daily", underscores, and .csv extension
derive_locality <- function(src) {
  if (is.null(src) || length(src) == 0) return(NA_character_)
  
  src <- as.character(src)
  
  # Get just the filename
  src <- basename(src)
  
  # Remove .csv extension
  src <- str_remove(src, "\\.csv$")
  
  # Remove "Daily" prefix (case insensitive)
  src <- str_remove(src, "(?i)^daily[_-]*")
  
  # Replace underscores and hyphens with spaces
  src <- str_replace_all(src, "[_-]", " ")
  
  # Trim whitespace
  src <- str_squish(src)
  
  # Return NA for empty strings
  src[!nzchar(src)] <- NA_character_
  
  return(src)
}

# ---------------- 1) Start from df_all ----------------
stopifnot(exists("df_all"))
df_all <- df_all %>% janitor::clean_names()

vars_needed <- c(
  "precipitation","temperature","max_temperature","min_temperature",
  "relative_humidity","wind_speed","wind_gust","pressure","wind_direction"
)
missing <- setdiff(vars_needed, names(df_all))
if (length(missing)) df_all[missing] <- NA_real_

if (!"source_file" %in% names(df_all)) df_all$source_file <- NA_character_

df_all <- df_all %>% mutate(across(all_of(vars_needed), to_num))

# ---------------- DEBUG: Check source_file ----------------
message("=== DEBUGGING SOURCE FILES ===")
message("First 20 unique source_file values:")
print(head(unique(df_all$source_file), 20))
message("Testing derive_locality on first few:")
test_files <- head(unique(df_all$source_file), 10)
test_localities <- derive_locality(test_files)
for (i in seq_along(test_files)) {
  message(sprintf("  '%s' -> '%s'", test_files[i], test_localities[i]))
}
message("==============================")

# ---------------- 2) Thresholds ----------------
thr <- list(
  precip_min = 0, precip_max = 200,
  t_mean_min = -2, t_mean_max = 45,
  t_min_min = -2, t_min_max = 45,
  t_max_min = -2, t_max_max = 50,
  rh_min = 0, rh_max = 100,
  ws_min = 0, ws_max = 50,
  wg_min = 0, wg_max = 80,
  press_min = 900, press_max = 1100,
  wdir_min = 0, wdir_max = 360,
  t_range_max = 35
)

# ---------------- 3) Flags + messages ----------------
df_allflagged <- df_all %>%
  mutate(
    # Precipitation
    flag_precip = if_else(is.na(precipitation), 0L,
                          as.integer(precipitation < thr$precip_min | precipitation > thr$precip_max)),
    category_precip = "Precipitation",
    msg_precip = case_when(
      is.na(precipitation) ~ "",
      precipitation < thr$precip_min ~ paste0("precip<0 (", precipitation, " mm)"),
      precipitation > thr$precip_max ~ paste0("precip>", thr$precip_max, " (", precipitation, " mm)"),
      TRUE ~ ""
    ),
    
    # Mean T
    flag_tmean = if_else(is.na(temperature), 0L,
                         as.integer(temperature < thr$t_mean_min | temperature > thr$t_mean_max)),
    category_tmean = "Temperature",
    msg_tmean = case_when(
      is.na(temperature) ~ "",
      temperature < thr$t_mean_min ~ paste0("meanT<", thr$t_mean_min, " (", temperature, " C)"),
      temperature > thr$t_mean_max ~ paste0("meanT>", thr$t_mean_max, " (", temperature, " C)"),
      TRUE ~ ""
    ),
    
    # Tmin
    flag_tmin = if_else(is.na(min_temperature), 0L,
                        as.integer(min_temperature < thr$t_min_min | min_temperature > thr$t_min_max)),
    category_tmin = "Temperature",
    msg_tmin = case_when(
      is.na(min_temperature) ~ "",
      min_temperature < thr$t_min_min ~ paste0("Tmin<", thr$t_min_min, " (", min_temperature, " C)"),
      min_temperature > thr$t_min_max ~ paste0("Tmin>", thr$t_min_max, " (", min_temperature, " C)"),
      TRUE ~ ""
    ),
    
    # Tmax
    flag_tmax = if_else(is.na(max_temperature), 0L,
                        as.integer(max_temperature < thr$t_max_min | max_temperature > thr$t_max_max)),
    category_tmax = "Temperature",
    msg_tmax = case_when(
      is.na(max_temperature) ~ "",
      max_temperature < thr$t_max_min ~ paste0("Tmax<", thr$t_max_min, " (", max_temperature, " C)"),
      max_temperature > thr$t_max_max ~ paste0("Tmax>", thr$t_max_max, " (", max_temperature, " C)"),
      TRUE ~ ""
    ),
    
    # Cross-checks
    flag_tmin_gt_tmax = as.integer(!is.na(min_temperature) & !is.na(max_temperature) &
                                     min_temperature > max_temperature),
    category_tmin_gt_tmax = "Temperature",
    msg_tmin_gt_tmax = if_else(flag_tmin_gt_tmax == 1L,
                               paste0("Tmin>Tmax (", min_temperature, ">", max_temperature, " C)"), ""),
    
    flag_tmean_outside = as.integer(!is.na(temperature) & !is.na(min_temperature) & !is.na(max_temperature) &
                                      (temperature < min_temperature | temperature > max_temperature)),
    category_tmean_outside = "Temperature",
    msg_tmean_outside = if_else(flag_tmean_outside == 1L,
                                paste0("meanT outside [Tmin,Tmax] (", temperature, " vs ",
                                       min_temperature, "-", max_temperature, " C)"), ""),
    
    flag_trange_big = as.integer(!is.na(max_temperature) & !is.na(min_temperature) &
                                   (max_temperature - min_temperature > thr$t_range_max)),
    category_trange_big = "Temperature",
    msg_trange_big = if_else(flag_trange_big == 1L,
                             paste0("Tmax-Tmin>", thr$t_range_max, " (",
                                    round(max_temperature - min_temperature, 1), " C)"), ""),
    
    # RH
    flag_rh = if_else(is.na(relative_humidity), 0L,
                      as.integer(relative_humidity < thr$rh_min | relative_humidity > thr$rh_max)),
    category_rh = "Humidity",
    msg_rh = case_when(
      is.na(relative_humidity) ~ "",
      relative_humidity < thr$rh_min ~ paste0("RH<0 (", relative_humidity, " %)"),
      relative_humidity > thr$rh_max ~ paste0("RH>100 (", relative_humidity, " %)"),
      TRUE ~ ""
    ),
    
    # Wind speed
    flag_ws = if_else(is.na(wind_speed), 0L,
                      as.integer(wind_speed < thr$ws_min | wind_speed > thr$ws_max)),
    category_ws = "Wind",
    msg_ws = case_when(
      is.na(wind_speed) ~ "",
      wind_speed < thr$ws_min ~ paste0("WindSpeed<0 (", wind_speed, " m/s)"),
      wind_speed > thr$ws_max ~ paste0("WindSpeed>", thr$ws_max, " (", wind_speed, " m/s)"),
      TRUE ~ ""
    ),
    
    # Gust
    flag_wg = if_else(is.na(wind_gust), 0L,
                      as.integer(wind_gust < thr$wg_min | wind_gust > thr$wg_max)),
    category_wg = "Wind",
    msg_wg = case_when(
      is.na(wind_gust) ~ "",
      wind_gust < thr$wg_min ~ paste0("WindGust<0 (", wind_gust, " m/s)"),
      wind_gust > thr$wg_max ~ paste0("WindGust>", thr$wg_max, " (", wind_gust, " m/s)"),
      TRUE ~ ""
    ),
    
    # Gust should be >= speed
    flag_gust_lt_speed = as.integer(!is.na(wind_gust) & !is.na(wind_speed) & wind_gust < wind_speed),
    category_gust_lt_speed = "Wind",
    msg_gust_lt_speed = if_else(flag_gust_lt_speed == 1L,
                                paste0("Gust<Speed (", wind_gust, "<", wind_speed, " m/s)"), ""),
    
    # Pressure
    flag_press = if_else(is.na(pressure), 0L,
                         as.integer(pressure < thr$press_min | pressure > thr$press_max)),
    category_press = "Pressure",
    msg_press = case_when(
      is.na(pressure) ~ "",
      pressure < thr$press_min ~ paste0("Pressure<", thr$press_min, " (", pressure, " hPa)"),
      pressure > thr$press_max ~ paste0("Pressure>", thr$press_max, " (", pressure, " hPa)"),
      TRUE ~ ""
    ),
    
    # Wind dir
    flag_wdir = if_else(is.na(wind_direction), 0L,
                        as.integer(wind_direction < thr$wdir_min | wind_direction > thr$wdir_max)),
    category_wdir = "Wind",
    msg_wdir = case_when(
      is.na(wind_direction) ~ "",
      wind_direction < thr$wdir_min ~ paste0("WindDir<0 (", wind_direction, " deg)"),
      wind_direction > thr$wdir_max ~ paste0("WindDir>360 (", wind_direction, " deg)"),
      TRUE ~ ""
    )
  )

# ----- 3b) Build row-wise message safely -----
df_allflagged <- df_allflagged %>%
  rowwise() %>%
  mutate(
    dataflag = {
      msgs <- c_across(starts_with("msg_"))
      msgs <- msgs[!is.na(msgs) & nzchar(msgs)]
      if (length(msgs)) paste(msgs, collapse = "; ") else NA_character_
    }
  ) %>%
  ungroup()

# ----- 3c) any_flag + consolidated category -----
flag_cols <- grep("^flag_", names(df_allflagged), value = TRUE)
cat_cols <- sub("^flag_", "category_", flag_cols)

missing_cat <- setdiff(cat_cols, names(df_allflagged))
if (length(missing_cat)) df_allflagged[missing_cat] <- NA_character_

df_allflagged$any_flag <- as.integer(rowSums(df_allflagged[flag_cols], na.rm = TRUE) > 0)

df_allflagged$category <- vapply(seq_len(nrow(df_allflagged)), function(i) {
  f <- as.integer(df_allflagged[i, flag_cols, drop = TRUE])
  f[is.na(f)] <- 0L
  idx <- which(f == 1L)
  if (length(idx) == 0) return(NA_character_)
  cats <- unlist(df_allflagged[i, cat_cols[idx], drop = TRUE], use.names = FALSE)
  cats <- unique(cats[!is.na(cats) & nzchar(cats)])
  if (length(cats)) paste(cats, collapse = "; ") else NA_character_
}, character(1))

# ----- 3d) Derive locality from source_file ONLY -----
message("Deriving locality from source_file...")
df_allflagged <- df_allflagged %>%
  mutate(locality = derive_locality(source_file))

# Fallback for any NAs
df_allflagged <- df_allflagged %>%
  mutate(locality = ifelse(is.na(locality) | !nzchar(locality), "Unknown", locality))

# DEBUG: Check localities after derivation
message("=== LOCALITIES AFTER DERIVATION ===")
locality_table <- table(df_allflagged$locality, useNA = "always")
print(locality_table)
message(paste0("Total unique localities: ", length(unique(df_allflagged$locality))))
message("===================================")

# ---------------- 4) Summaries ----------------
flag_summary <- df_allflagged %>%
  summarise(across(starts_with("flag_"), ~ sum(. == 1, na.rm = TRUE))) %>%
  pivot_longer(everything(), names_to = "flag", values_to = "n_rows") %>%
  arrange(desc(n_rows))
print(flag_summary)

flag_by_locality <- df_allflagged %>%
  group_by(locality) %>%
  summarise(across(starts_with("flag_"), ~ sum(. == 1, na.rm = TRUE)), .groups = "drop")
readr::write_csv(flag_by_locality, file.path(out_dir, "flag_counts_by_locality.csv"))
print(head(flag_by_locality, 10))

# ---------------- 5) Sanitize BEFORE writing ----------------
df_allflagged_xl <- sanitize_df(df_allflagged)

# ---------------- 6) Save main flagged dataset ----------------
write_xlsx(df_allflagged_xl, path = file.path(out_dir, "Malta_all_sites_flagged.xlsx"))
message("✅ Wrote: ", file.path(out_dir, "Malta_all_sites_flagged.xlsx"))

# ---------------- 7) Per-locality workbook ----------------
date_col <- NULL
for (cand in c("date", "date_iso", "date_time", "datetime")) {
  if (cand %in% names(df_allflagged)) {
    date_col <- cand
    break
  }
}

if (is.null(date_col)) {
  df_allflagged$..date_tmp <- NA_character_
  date_col <- "..date_tmp"
}

make_sheet_name <- function(x) {
  y <- gsub("[:\\\\/?*\\[\\]]", "", x)  # Remove Excel-banned chars
  y <- str_squish(y)
  if (!nzchar(y)) y <- "Unknown"
  substr(y, 1, 31)
}

localities <- sort(unique(df_allflagged$locality))
localities <- localities[!is.na(localities) & nzchar(localities)]

message(paste0("\n=== CREATING PER-LOCALITY WORKBOOK ==="))
message(paste0("Found ", length(localities), " unique localities:"))
message(paste(localities, collapse = ", "))

# Create a list of data frames for each locality
loc_sheets <- list()

for (loc in localities) {
  message(paste0("\n  Processing locality: '", loc, "'"))
  
  loc_flags <- df_allflagged %>%
    filter(locality == loc, any_flag == 1)
  
  message(paste0("    Found ", nrow(loc_flags), " flagged rows"))
  
  if (nrow(loc_flags) == 0) {
    message("    Skipping (no flags)")
    next
  }
  
  loc_output <- loc_flags %>%
    transmute(
      date = .data[[date_col]],
      source_file = if ("source_file" %in% names(.)) .data[["source_file"]] else NA_character_,
      category = .data[["category"]],
      dataflag = .data[["dataflag"]]
    ) %>%
    sanitize_df()
  
  sheet_name <- make_sheet_name(loc)
  
  # Ensure unique names
  i <- 1
  original_name <- sheet_name
  while (sheet_name %in% names(loc_sheets)) {
    i <- i + 1
    sheet_name <- substr(paste0(original_name, i), 1, 31)
  }
  
  message(paste0("    Adding sheet: '", sheet_name, "' with ", nrow(loc_output), " rows"))
  loc_sheets[[sheet_name]] <- loc_output
}

# Write all sheets using writexl
if (length(loc_sheets) > 0) {
  write_xlsx(loc_sheets, path = file.path(out_dir, "Malta_flags_by_locality.xlsx"))
  message("\n✅ Created workbook with ", length(loc_sheets), " location sheets:")
  message("   File: ", file.path(out_dir, "Malta_flags_by_locality.xlsx"))
  message("   Sheets: ", paste(names(loc_sheets), collapse = ", "))
  message("   Each sheet shows: date, source_file, category, and issue descriptions.")
} else {
  message("\n⚠️ No flagged records found - no per-location workbook created")
}

# ---------------- 8) Optional summary CSV ----------------
readr::write_csv(flag_summary, file.path(out_dir, "flag_summary_counts.csv"))
message("\n✅ Wrote: ", file.path(out_dir, "flag_summary_counts.csv"))
message("🎉 Done.")