# --- Load packages ---
library(readr)
library(dplyr)
library(purrr)

# --- 1) Point to your data folder ---
data_dir <- "Data"

# --- 2) List all CSV files ---
files <- list.files(data_dir, pattern = "\\.csv$", full.names = TRUE)
print(files)

# --- 3) Read them all in (force all columns to character) ---
dfs <- lapply(
  files,
  function(f) readr::read_csv(
    f,
    col_types = readr::cols(.default = readr::col_character()),
    na = c("", "NA", "N/A", "NaN", "null", "-", "—"),
    trim_ws = TRUE,
    guess_max = 200000
  )
)

# --- 4) (unchanged) Check column names ---
colnames_list <- lapply(dfs, names)
print(colnames_list)
all_equal_cols <- all(sapply(colnames_list, function(x) identical(x, colnames_list[[1]])))
if (!all_equal_cols) {
  message("⚠️ Column names are not identical across all files. Please check differences above.")
} else {
  message("✅ All files have identical column names.")
}

# --- 5) Bind them into one dataset (now safe) ---
df_all <- dplyr::bind_rows(dfs, .id = "source_file")

# Add a source column with file names (useful later)
df_all$source_file <- basename(files)[as.integer(df_all$source_file)]

# --- 5a) Convert measurement columns to numeric ---
# Keep these as character: file/date/location
non_numeric <- intersect(names(df_all), c("source_file","Date","date","location"))
num_candidates <- setdiff(names(df_all), non_numeric)

df_all <- df_all %>%
  dplyr::mutate(across(all_of(num_candidates), ~ suppressWarnings(as.numeric(.))))

# --- 5b) Parse/validate dates and flag weird ones ---
library(lubridate)
date_col <- names(df_all)[tolower(names(df_all)) == "date"]
if (length(date_col) == 0) stop("No 'Date' column found.")
date_col <- date_col[1]

df_all <- df_all %>%
  dplyr::mutate(.date_raw = .data[[date_col]])

parsed <- suppressWarnings(parse_date_time(
  df_all$.date_raw,
  orders = c("dmy","d/m/Y","d-m-Y","d.m.Y", "ymd","Y-m-d", "mdy","m/d/Y","m-d-Y"),
  exact = FALSE, quiet = TRUE, tz = "UTC"
))
df_all <- df_all %>% dplyr::mutate(date_iso = as_date(parsed))

# Report impossible or out-of-range dates
weird_dates <- df_all %>%
  dplyr::mutate(
    invalid_combo  = !is.na(.date_raw) & grepl("\\d", .date_raw) & is.na(date_iso),
    year_out_range = !is.na(date_iso) & (year(date_iso) < 1900 | year(date_iso) > 2100)
  ) %>%
  dplyr::filter(invalid_combo | year_out_range) %>%
  dplyr::transmute(source_file, date_raw = .date_raw, date_parsed = date_iso,
                   reason = dplyr::case_when(
                     invalid_combo ~ "Invalid day/month (parse failed)",
                     year_out_range ~ "Year out of range (<1900 or >2100)"
                   ))

readr::write_csv(weird_dates, file.path(data_dir, "invalid_dates_report.csv"))
message("🕵️ Date check: ", nrow(weird_dates), " suspicious rows written to Data/invalid_dates_report.csv")

# (Optional) If you want to replace the original 'Date' column with the clean ISO date:
# df_all <- df_all %>% dplyr::select(-.date_raw) %>% dplyr::rename(Date = date_iso)

# --- 6) Save combined dataset ---
readr::write_csv(df_all, file.path(data_dir, "Malta_all_sites.csv"))

# --- 7) Quick preview ---
dplyr::glimpse(df_all)