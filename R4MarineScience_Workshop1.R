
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


# 1.4.1 Ingesting Data into R; Dealing with messy data ####

## a) Import survey data (messy data) ####
mangrove_data <- read_csv(file = here::here("data/workshop1/mangrove_survey_raw.csv"))
## b) Using arguments to alter import instructions; replacing values with NA ####
mangrove_data <- read_csv(
  here::here("data/workshop1/mangrove_survey_raw.csv"),
  skip = 5, # Skip the first 5 lines of field notes
  na = c(".","NA","9999","ND","blank")) # Convert known text alts to true NA




# 1.5 data frame architectures: Tibbles verses legacy tables ####

## a) Turning modern tibble into legacy base R data frame ####
benthic_cover_df <- as.data.frame(benthic_cover)
## b) view data frame ####
print(benthic_cover_df)
## c) View alternative data frame; Modern tidyverse ####
print(benthic_cover)


