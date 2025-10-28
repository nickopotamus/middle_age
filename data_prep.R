# Builds a local cache for the Shiny app from ONS life tables (UK 2021–2023)
# prepare_cache(download_if_missing = TRUE) reuses existing file
# download_ons_workbook(overwrite = TRUE); prepare_cache() forces new

library(tidyverse)
library(readxl)
library(stringr)
library(jsonlite)
library(digest)

# Config - update if new ONS data ####
DATA_DIR    <- "data"
XLSX_PATH   <- file.path(DATA_DIR, "ons_nlt_uk_2021_2023.xlsx")
TARGET_SHEET <- "2021-2023"
RDS_OUT     <- file.path(DATA_DIR, "life_tables_uk_2021_2023.rds")
META_OUT    <- file.path(DATA_DIR, "life_tables_uk_2021_2023.meta.json")
ONS_XLSX_URL <- "https://www.ons.gov.uk/file?uri=/peoplepopulationandcommunity/birthsdeathsandmarriages/lifeexpectancies/datasets/nationallifetablesunitedkingdomreferencetables/current/nltuk198020213.xlsx"
SOURCE_NAME <- "ONS National life tables: UK, 2021–2023 (period life expectancy)"
DATA_VERSION <- "uk_2021_2023_v3"

# Helper functions ####

.dir_create <- function(p) if (!dir.exists(p)) dir.create(p, recursive = TRUE, showWarnings = FALSE)

download_ons_workbook <- function(
    url = ONS_XLSX_URL,
    dest = XLSX_PATH,
    overwrite = FALSE
) {
  .dir_create(dirname(dest))
  
  if (file.exists(dest) && !overwrite) {
    message("✔ Workbook already exists at: ", dest)
    return(dest)
  }
  
  message("⬇ Downloading ONS workbook…")
  utils::download.file(url, destfile = dest, mode = "wb", quiet = FALSE)
  message("✔ Downloaded to: ", dest)
  return(dest)
}

# Parsing for side-by-side Male/Female tables
.parse_period_sheet_side_by_side <- function(path, sheet) {
  raw <- suppressMessages(readxl::read_excel(path, sheet = sheet, col_names = FALSE))
  if (!nrow(raw)) stop("Empty sheet: ", sheet)
  
  raw_chr <- as.data.frame(lapply(raw, function(col) tolower(as.character(col))))
  counts_age <- apply(raw_chr, 1, function(row) sum(row == "age", na.rm = TRUE))
  header_row <- which(counts_age >= 2)[1]
  if (is.na(header_row)) stop("Could not find dual-age header in sheet: ", sheet)
  
  age_cols <- which(raw_chr[header_row, ] == "age")
  if (length(age_cols) < 2) stop("Found fewer than two 'age' columns in sheet: ", sheet)
  
  left_start  <- age_cols[1]
  right_start <- age_cols[2]
  
  w <- 6  # age, mx, qx, lx, dx, ex
  nm <- c("age","mx","qx","lx","dx","ex")
  data_rows <- (header_row + 1):nrow(raw)
  
  slice_tbl <- function(start_col, sex_label) {
    tbl <- raw[data_rows, start_col:(start_col + w - 1), drop = FALSE]
    names(tbl) <- nm
    tbl |>
      mutate(
        sex = sex_label,
        across(c(age, ex), ~ suppressWarnings(as.numeric(.x)))
      ) |>
      select(age, sex, ex) |>
      filter(!is.na(age), !is.na(ex))
  }
  
  bind_rows(
    slice_tbl(left_start,  "Male"),
    slice_tbl(right_start, "Female")
  ) |>
    arrange(sex, age) |>
    distinct(sex, age, .keep_all = TRUE)
}

# Cache Builder
prepare_cache <- function(
    xlsx_path = XLSX_PATH,
    sheet = TARGET_SHEET,
    download_if_missing = TRUE
) {
  .dir_create(DATA_DIR)
  
  if (!file.exists(xlsx_path)) {
    if (download_if_missing) {
      message("Workbook missing — attempting download.")
      download_ons_workbook(dest = xlsx_path)
    } else {
      stop("Workbook not found: ", xlsx_path)
    }
  }
  
  message("📄 Parsing sheet: ", sheet)
  tbl <- .parse_period_sheet_side_by_side(xlsx_path, sheet)
  
  tbl <- tbl |>
    filter(age >= 0, age <= 110, ex >= 0, ex <= 200)
  
  saveRDS(tbl, RDS_OUT)
  
  meta <- list(
    source_name   = SOURCE_NAME,
    workbook_file = basename(xlsx_path),
    sheet         = sheet,
    data_version  = DATA_VERSION,
    built_at_utc  = format(Sys.time(), tz = "UTC"),
    rds = basename(RDS_OUT),
    sha256 = list(
      rds  = digest(file = RDS_OUT, algo = "sha256"),
      xlsx = digest(file = xlsx_path, algo = "sha256")
    )
  )
  writeLines(prettify(toJSON(meta, auto_unbox = TRUE), indent = 2), META_OUT)
  
  message("✅ Cache built:")
  message("• ", RDS_OUT)
  message("• ", META_OUT)
  
  invisible(tbl)
}

# Public loader for Shiny app
load_life_tables <- function() readRDS(RDS_OUT)

# Run script directly
if (sys.nframe() == 0) prepare_cache()
