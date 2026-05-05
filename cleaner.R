#!/usr/bin/env Rscript

# Make the CSV reusable: fix numeric columns once, save cleaned file.

# ---- Set working directory to script location ----

get_script_path <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- "--file="
  script_path <- sub(file_arg, "", args[grep(file_arg, args)])
  
  if (length(script_path) > 0) {
    return(dirname(normalizePath(script_path)))
  }
  
  # fallback for RStudio
  if (requireNamespace("rstudioapi", quietly = TRUE)) {
    return(dirname(rstudioapi::getActiveDocumentContext()$path))
  }
  
  stop("Cannot determine script path.")
}

setwd(get_script_path())
cat("Working directory set to:", getwd(), "\n")


library(readr)
library(dplyr)

setwd

library(readr)
library(dplyr)


raw_path   <- "ue_project.csv"
clean_path <- "ue_project.csv"

# 1) Read raw CSV (keep text as text)
df <- readr::read_csv(raw_path, show_col_types = FALSE)


# 2) Convert selected columns to numeric safely
to_num <- function(x) readr::parse_number(gsub(",", ".", x))

df_clean <- df %>%
  mutate(
    n_people_2026  = to_num(as.character(n_people_2026)),
    pop_den_2022  = to_num(as.character(pop_den_2022)),
    disp_income  = to_num(as.character(disp_income)),
    rent_50sqm   = to_num(as.character(rent_50sqm)),
    amenities    = to_num(as.character(amenities)),
    salary_2023  = to_num(as.character(salary_2023))
    # add more columns here if needed
  )

# 3) Save cleaned CSV (this is the one you reuse forever)
readr::write_csv(df_clean, clean_path, na = "")

# 4) Quick check
stopifnot(
  is.numeric(df_clean$n_people_2026),
  is.numeric(df_clean$pop_den_2022),
  is.numeric(df_clean$disp_income),
  is.numeric(df_clean$rent_50sqm),
  is.numeric(df_clean$amenities),
  is.numeric(df_clean$salary_2023)
)

message(paste("Saved reusable file:", clean_path))
rm(df,df_clean,clean_path)

