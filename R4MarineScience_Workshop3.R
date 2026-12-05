# Workshop 3: Advanced data wrangling: Extracting ecological signals from noisy systems ####

# Part 3: Plot Deconstruction ####

## a) inspect excel sheets ####
## Load package for reading Excel files
library(readxl)
## Identify available sheets
excel_sheets("data/workshop3/global_fisheries_catch.xlsx")

## b) Import and inspect data ####
# Import the original data used to create Figure 2
catch_raw <- read_excel(
  "data/workshop3/global_fisheries_catch.xlsx",
  sheet = "Fig. 2 data"
)
