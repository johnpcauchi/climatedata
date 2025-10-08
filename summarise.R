# --- Packages ---
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(janitor)
  library(lubridate)
  library(officer)
  library(flextable)
  library(readr)
})

# ---------- 1) Start from your existing df_all ----------
# df_all  # <- already in memory

# a) Make a safe working copy and standardise names
df <- df_all |>
  # keep original names for the .docx output if you want;
  # we’ll store a lookup so we can show pretty labels later
  mutate(.orig_names = paste(names(df_all), collapse = "||")) |>
  clean_names()

# b) Derive location from source_file (Daily_Bengħajsa.csv -> Bengħajsa)
if (!"location" %in% names(df)) {
  df <- df |>
    mutate(location = source_file |>
             basename() |>
             str_remove("^Daily[_-]") |>
             str_remove("\\.csv$") |>
             str_replace_all("_", " "))
}

# c) Parse Date (sample shows dd/mm/yyyy)
if ("date" %in% names(df)) {
  # handle both dd/mm/yyyy and yyyy-mm-dd gracefully
  df <- df |>
    mutate(date = suppressWarnings(
      if_else(str_detect(date, "/"), dmy(date), ymd(date))
    ))
}

# ---------- 2) Decide which variables to summarise ----------
# Keep numeric columns that are actual measurements
# --- 2) Decide which variables to summarise ---

drop_cols <- c("source_file", "date", "location")

# Force all other columns to numeric where possible
df <- df %>%
  mutate(across(!all_of(drop_cols), ~ suppressWarnings(as.numeric(.))))

# Pick numeric columns (everything except the drop list)
num_cols <- df %>%
  select(-any_of(drop_cols)) %>%
  select(where(is.numeric)) %>%
  names()

print(num_cols)


# Optional: pretty labels (use original headers where available)
# Map snake_case back to a nicer title (fallback to title case)
pretty_label <- function(x) {
  # If your original names matter exactly, replace with a manual map here
  x |>
    str_replace_all("_", " ") |>
    str_to_title()
}

# --- Build per-location summaries ---
summ <- df %>%
  select(location, all_of(num_cols)) %>%
  pivot_longer(-location, names_to = "variable", values_to = "value") %>%
  group_by(location, variable) %>%
  summarise(
    n       = sum(!is.na(value)),
    missing = sum(is.na(value)),
    min     = suppressWarnings(min(value, na.rm = TRUE)),
    q1      = suppressWarnings(quantile(value, 0.25, na.rm = TRUE, type = 7)),
    median  = suppressWarnings(median(value, na.rm = TRUE)),
    q3      = suppressWarnings(quantile(value, 0.75, na.rm = TRUE, type = 7)),
    max     = suppressWarnings(max(value, na.rm = TRUE)),
    iqr = round(q3 - q1, 2),
    mean    = round(mean(value, na.rm = TRUE), 2),
    sd      = round(sd(value, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(location, variable) %>%
  mutate(variable = str_to_title(gsub("_", " ", variable)))

# --- Word document: LANDSCAPE + styling ---
out_file <- file.path("Data", "Malta_PerLocation_Summary.docx")

sect_land <- prop_section(page_size = page_size(orient = "landscape"))
doc <- read_docx()
doc <- body_set_default_section(doc, sect_land)

if ("date" %in% names(df)) {
  date_range <- df %>% summarise(min_date = min(date, na.rm = TRUE),
                                 max_date = max(date, na.rm = TRUE))
  doc <- doc %>%
    body_add_par("Malta – Per‑Location Descriptive Summary", style = "heading 1") %>%
    body_add_par(sprintf("Period: %s to %s",
                         format(date_range$min_date, "%Y-%m-%d"),
                         format(date_range$max_date, "%Y-%m-%d")))
} else {
  doc <- doc %>%
    body_add_par("Malta – Per‑Location Descriptive Summary", style = "heading 1")
}
doc <- doc %>%
  body_add_par("Statistics per variable: N, Missing, Min, Q1, Median, Q3, Max, IQR, Mean, SD.") %>%
  body_add_par(" ")

cols_stats <- c("min","q1","median","q3","max")   # boxed group
cols_right <- c("n","missing","min","q1","median","q3","max","iqr","mean","sd")

b <- fp_border(color = "black", width = 1)

for (loc in unique(summ$location)) {
  tab <- summ %>% filter(location == loc) %>%
    select(variable, n, missing, min, q1, median, q3, max, iqr, mean, sd)
  
  ft <- flextable(tab) %>%
    theme_vanilla() %>%
    autofit() %>%
    fontsize(size = 9, part = "all") %>%
    align(j = cols_right, align = "right", part = "all") %>%
    colformat_num(digits = 3) %>%                # default for all numeric
    colformat_num(j = c("mean","sd"), digits = 2) %>%  # override mean & sd
    bg(j = c("n","missing"), bg = "#eeeeee", part = "all")
  
  # Draw a box around the percentile block (header + body)
  # ---- Draw a box around the percentile block (header + body) ----
  b <- fp_border(color = "black", width = 1)
  
  # Left border on the first percentile column
  ft <- border(ft, j = cols_stats[1], i = NULL, border.left = b, part = "header")
  ft <- border(ft, j = cols_stats[1], i = NULL, border.left = b, part = "body")
  
  # Right border on the last percentile column
  ft <- border(ft, j = cols_stats[length(cols_stats)], i = NULL, border.right = b, part = "header")
  ft <- border(ft, j = cols_stats[length(cols_stats)], i = NULL, border.right = b, part = "body")
  
  # Top & bottom borders across the whole percentile group
  ft <- hline_top(ft,    j = cols_stats, border = b, part = "header")
  ft <- hline_bottom(ft, j = cols_stats, border = b, part = "header")
  ft <- hline_top(ft,    j = cols_stats, border = b, part = "body")
  ft <- hline_bottom(ft, j = cols_stats, border = b, part = "body")
  
  doc <- doc %>%
    body_add_par(value = paste0("Location: ", loc), style = "heading 2") %>%
    body_add_flextable(ft) %>%
    body_add_par(" ")
}

print(doc, target = out_file)
message("✅ Written: ", out_file)