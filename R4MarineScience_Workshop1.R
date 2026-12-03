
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



#Step 1.5 data frame architectures: Tibbles verses legacy tables ####

## a) Turning modern tibble into legacy base R data frame ####
benthic_cover_df <- as.data.frame(benthic_cover)
## b) view data frame ####
print(benthic_cover_df)
## c) View alternative data frame; Modern tidyverse ####
print(benthic_cover)



#Step 1.6 Wrangling out ecological signals using Palmer Penguins ####

## a) Install packages  ####
# install.packages("palmerpenguins")
## b) Load packages  ####
library(palmerpenguins)
data("penguins")
## c) Examine dataset structure  ####
glimpse(penguins) # tidyverse version (from dplyr package)
str(penguins) # base R version
## d) Statistical overview; exploratory summary matrix  ####
summary(penguins)



# Step 1.7 Foundational grammar: Slicing, filtering, sorting, and transforming ####
# This sections introduces functionla verbs to shape tables 

# 1.7.1 Isolating attributes with select() ####

## a) Vertically slice data by name ####
morphology_metrics <- select(penguins, species, bill_length_mm, bill_depth_mm, body_mass_g) 
glimpse(morphology_metrics)
## b) Selecting by a shorterned string by using colon ####
spatial_block <- select(penguins, species:island)
## c) Discarding certain field using (-) ####
clean_scientific_fields <- select(penguins, -year)

# 1.7.2 Shifting rows with filter() ####

## a) Isolate observation to a single group ####
adelie_cohort <- filter(penguins, species == "Adelie")
## b) Filtering according to threshold for numerical fields ####
# Below target is body mass over the 4500 boundary threshold 
heavy_penguins <- filter(penguins, body_mass_g > 4500)
## c) Filter according to multiple conditional parameters ####
biscoe_gentoo <- filter(
  penguins, species == "Gentoo" & 
    island == "Biscoe")
## d)  Matching muliple targets ####
sub_islands <- filter(penguins, island %in% c("Dream", "Torgersen"))

