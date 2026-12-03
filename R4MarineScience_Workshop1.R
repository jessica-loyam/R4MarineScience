
#Step 1.4: Ingesting Data into R ####

## a) Loading required packages  ####
library(tidyverse)
library(readxl)
## b) Import CSV file ####
benthic_cover <- read_csv(here::here("data/workshop1/reef_cover_log.csv"))
## c) Import TSV file ####
acoustic_stream <- read_tsv(here::here("data/workshop1/acoustic_telemetry_stream.txt"))
## d) Import excel file; specific sheet ####
fisheries_annual <- read_excel(here::here("data/workshop1/fish_catch_data.xlsx"), sheet = "Commercial_2026")