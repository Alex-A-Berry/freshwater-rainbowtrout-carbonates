# scripts/00_setup.R
# Purpose: load packages + define file paths for the project

rm(list = ls())  # optional (clears workspace)

# Packages ----
library(here)
library(tidyverse)
library(readxl)
library(janitor)
library(lubridate)
library(dplyr)
library(patchwork)
library(car)
library(broom)
library(rstatix)
library(writexl)

# Paths ----
project_root <- here::here()

data_raw <- here::here("data_raw")
data_processed <- here::here("data_processed")
outputs <- here::here("outputs")
tac_folder <- here::here("data_raw", "TAC")

# Create output folders if needed ----
dir.create(data_processed, showWarnings = FALSE, recursive = TRUE)
dir.create(outputs, showWarnings = FALSE, recursive = TRUE)

# Quick check ----
if (!dir.exists(data_raw)) {
  stop("data_raw folder not found. Expected at: ", data_raw)
}

if (!dir.exists(tac_folder)) {
  warning("TAC folder not found. Expected at: ", tac_folder)
}

list.files(data_raw)
if (dir.exists(tac_folder)) list.files(tac_folder)