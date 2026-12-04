# Workshop 2: Advanced data wrangling: Extracting ecological signals from noisy systems ####

# Step 2.2 Tidy data ####
# Tidying data into tidy formats 

## a) Load tidyverse ####
library(tidyverse)
## b) loading tables ####
table1 
table2
table3
## c) compute rate per 10,000 ####
table1 %>% 
  mutate(rate = cases / population * 10000)
## d) Compute cases per year  ####
table1 %>% 
  count(year, wt = cases)

## e) Visualise changes over time ####
ggplot(table1, aes(year, cases)) + 
  geom_line(aes(group = country), colour = "grey50") + 
  geom_point(aes(colour = country))



# Step 2.3 Pivoting data to make it tidy ####
# To fix these we will pivot our data (i.e. move it around) into tidy form using two functions in tidyr: 
# pivot_longer() to lengthen data and pivot_wider() to widen data. 



# Step 2.4 Lengthening datdset ####

## a) View billboard data ####
billboard
## b) tidy the billboard dataset; pivot_longer() ####
billboard |> 
  pivot_longer(
    cols = starts_with("wk"), 
    names_to = "week", 
    values_to = "rank"
  )
## c) ask pivot_longer to remove NA ####
billboard |> 
  pivot_longer(
    cols = starts_with("wk"), 
    names_to = "week", 
    values_to = "rank",
    values_drop_na = TRUE
  )
## d) Exploring more on what pivoting can do (using example) ####
df <- tribble(
  ~id,  ~bp1, ~bp2,
  "A",  100,  120,
  "B",  140,  115,
  "C",  120,  125
)
## e) Tidy data using pivot df longer ####
df |> 
  pivot_longer(
    cols = bp1:bp2,
    names_to = "measurement",
    values_to = "value"
  )



# Step 2.5 Widening datasets ####

## a) Open dataset from Centers of Medicare and Medicaid (dataset from R4DS) ####
## look at cms_patient_experience
cms_patient_experience
## b) Tidy data using pivot wider ####
cms_patient_experience |> 
  pivot_wider(
    names_from = measure_cd,
    values_from = prf_rate
  )
## c) Tidy data even more ####
## Tell pivot_wider which col has values that identifies rows 
cms_patient_experience |> 
  pivot_wider(
    id_cols = starts_with("org"),
    names_from = measure_cd,
    values_from = prf_rate
  )
## d) Understanding mpre into pivot_wider ####
## using another example on blood pressure measurements 
df <- tribble(
  ~id, ~measurement, ~value,
  "A",        "bp1",    100,
  "B",        "bp1",    140,
  "B",        "bp2",    115, 
  "A",        "bp2",    120,
  "A",        "bp3",    105
)
## e) Tidy data using pivot wider ####
## taking names from the measurement col
## and values from the value col
df |> 
  pivot_wider(
    names_from = measurement,
    values_from = value
  )
## f) View measuresments ####
## View before pivoting 
df |> 
  distinct(measurement) |> 
  pull()
## g) select measurement and value from the dataframe ####
df |> 
select(-measurement, -value) |> 
  distinct()
## h) pivoting using oivot_wider(); combines results 
## generates an empty dataframe 
df |> 
  select(-measurement, -value) |> 
  distinct() |> 
  mutate(x = NA, y = NA, z = NA)



# Step 2.6 Pivoting exercises using Palmer Penguins ####

## "Lengthening data with pivot_longer()" ####
## plot them together easily using facet_wrap(), we need them stacked into just two columns

## a) gathering those columns into a "longer" format ####
library(palmerpenguins)
## b) Create a long version of the penguins dataset
penguins_long <- penguins |>
  pivot_longer(
    cols = c(bill_length_mm, bill_depth_mm, flipper_length_mm, body_mass_g),
    names_to = "measurement_type",
    values_to = "value"
  )
## View the result
head(penguins_long)
## c) Visualizing distributions ####
penguins_long |>
  drop_na(value) |>
  ggplot(aes(x = value, fill = species)) +
  geom_histogram(bins = 30, alpha = 0.7, colour = "black") +
  facet_wrap(~ measurement_type, scales = "free_x") +
  theme_minimal() +
  labs(
    title = "Morphometric distributions across penguin species",
    x = "Measurement value",
    y = "Frequency"
  )

## "Widening data with pivot_wider()" ####

## d) calculate the mean body mass for each species on each island ####
## using group_by() and summarise().
mass_summary <- penguins |>
  drop_na(body_mass_g) |>
  group_by(species, island) |>
  summarise(mean_mass = mean(body_mass_g))
head(mass_summary)
## e) use pivot_wider() to pull the island names up into columns ####
## creating a clean matrix of species by island.
mass_matrix <- mass_summary |>
  pivot_wider(
    names_from = island,
    values_from = mean_mass
  )
head(mass_matrix)



# Step 2.7 Separating and uniting data tables ####

## a) view data ####
table3
## b) split the rate column up into two variables ####
table3 %>% 
  separate(rate, into = c("cases", "population"))
## c) specific character to separate a column ####
table3 %>% 
  separate(rate, into = c("cases", "population"), sep = "/")
## d) convert them to better types using convert = TRUE ####
## see them listed as integer types(<int>)
table3 %>% 
  separate(rate, into = c("cases", "population"), convert = TRUE)
## e) separate the last two digits of each year ####
## makes data less tidy, but is useful in other cases.
table3 %>% 
  separate(year, into = c("century", "year"), sep = 2)

## "Using unite()" ####
## perform the inverse of separate() we will use unite()

## a) Rejoin century and year columns ####
table5 %>% 
  unite(new, century, year, sep = "")



# Step 2.8 Wrangling strings and dates ####

## "Standardising text with stringr" ####

## a) Load tidyverse ####
##library(tidyverse)
## b) A remarkably messy data frame of field sites ####
messy_sites <- tibble(
  site_id = c(" Nelly Bay", "nelly_bay", "NELLY BAY", " Geoffrey_Bay ", "geoffrey bay")
)
## c) Using stringr within mutate to standardize the text ####
clean_sites <- messy_sites |>
  mutate(
    ### 1. Convert everything to lowercase ####
    site_clean = str_to_lower(site_id),
    ### 2. Replace any spaces with underscores ####
    site_clean = str_replace_all(site_clean, pattern = " ", replacement = "_"),
    ### 3. Trim any leading or trailing whitespace (invisible spaces at the ends) ####
    site_clean = str_trim(site_clean)
  )
print(clean_sites)

## "Mastering time with lubridate" ####

## a) load library ####
# library(lubridate)
# Parsing different date formats
date_1 <- dmy("25/12/2026")
date_2 <- ymd("2026-12-25")
# R now recognizes these as identical Date objects
date_1 == date_2
## b) parse exact timestamps ####
## For high-frequency marine data, such as acoustic telemetry or CTD profiles
## appending _hms (hours, minutes, seconds) to our functions.
# A tibble of raw sensor data with a messy character timestamp
sensor_data <- tibble(
  raw_time = c("14-05-2026 08:30:00", "14-05-2026 08:45:00", "14-05-2026 09:00:00"),
  temperature = c(24.5, 24.6, 24.4)
)
## c) Converting character strings to true POSIXct datetime objects ####
sensor_clean <- sensor_data |>
  mutate(
    true_time = dmy_hms(raw_time)
  )

print(sensor_clean)



# Step 2.9 Rational data: Joining tables ####
## a) Bring these tables together based on a common identifying column (aka key) ####
## Table 1: Biological observation data ####
observations <- tibble(
  site_code = c("NB", "GB", "MI", "NB", "HB"),
  species = c("Trout", "Snapper", "Trout", "Cod", "Trout"),
  count = c(5, 2, 1, 3, 8)
)
## Table 2: Spatial metadata ####
site_metadata <- tibble(
  site_code = c("NB", "GB", "MI", "RP", "WP"),
  zone = c("Marine National Park", "Conservation Park", "Habitat Protection", "General Use", "Other Use"),
  lat = c(-19.16, -19.15, -19.14, -19.12, -19.11)
)
  
## "The workhorse: left_ and right_join()" ####
## Joining metadata to our observations 
joined_data <- observations |>
  left_join(site_metadata, by = join_by(site_code))
print(joined_data)

## "The strict filter: inner_join()" ####
## keeps rows that have complete matches in both tables
matched_data <- observations |>
  inner_join(site_metadata, by = join_by(site_code))
glimpse(matched_data)

## "The detective: anti_join()" ####
## filters your left table to only show rows that do not have a match in the right table.
## Which observations are missing from our metadata dictionary?
missing_context <- observations |>
  anti_join(site_metadata, by = join_by(site_code))



# Step 2.10 Handling missing values ####

## "Converting legacy errors with na_if()" ####
## a) Raw data from an old temperature logger
logger_data <- tibble(
  depth_m = c(10, 20, 30, 40),
  temp_c = c(24.5, 24.1, -999, 23.5)) # -999 is a known sensor error code
## b) Convert the -999 error codes to true NA values
fixed_logger <- logger_data |>
  mutate(temp_c = na_if(temp_c, -999))
print(fixed_logger)

## "Replacing missing values with coalesce()" ####
## use dplyr::coalesce() inside a mutate() to hunt down every NA in a specific column and replace it with a 0 
## a) Simulate some count data
shark_counts <- tibble(
  site = c("Reef_A", "Reef_B", "Reef_C"),
  shark_count = c(3, NA, 5)) # The NA here actually means 0 sharks were seen
## b) Replace NA with 0 
shark_fixed <- shark_counts |>
  mutate(shark_count = coalesce(shark_count, 0))
print(shark_fixed)
## c) Calculating CPUE
## identifying NAN in a calculations 
cpue_data <- tibble(
  site = c("Bay_1", "Bay_2"),
  catch = c(10, 0),
  effort_hours = c(2, 0))
## d) Calculating CPUE (catch / effort) ####
cpue_calc <- cpue_data |>
  mutate(
    cpue = catch / effort_hours)
print(cpue_calc)

## " Implicit missing values and the zero-data framework: complete()" ####
## a) catch log of coral trout; lists only what was caught
raw_catch <- tibble(
  site = c("Reef_1", "Reef_1", "Reef_2"),
  species = c("Pmaculatus", "Pleopardus", "Pmaculatus"),
  count = c(5, 2, 8))
## b) use tidyr::complete() to build a zero-data framework
# Force inclusion of hidden zero-catch data
full_catch_matrix <- raw_catch |>
  complete(site, species, fill = list(count = 0))

print(full_catch_matrix)

##"The nuclear option:drop_na()"####
## A)Remove entire row; drop_na()
sensor_log <- tibble(
  day = 1:4,
  salinity = c(35.2, 35.1, NA, 35.3)
)
# Remove any row where salinity is missing
clean_log <- sensor_log |>
  drop_na(salinity)



# Step 2.11 Practical Exercises: Penguins, Pivots, and Joining Data ####

## Exercise 1: Cleaning the messy metadata ####
## a) Run the following code to generate your colleague's messy metadata table in your environment:
# Make sure packages are loaded
##library(tidyverse)
##library(palmerpenguins)
##The messy metadata provided by your colleague
island_metadata <- tibble(
  island_name = c(" biscoe", "Dream ", "Torgersen"),
  station_install = c("15/01/2003", "22-03-2004", "05/11/2001"),
  latitude = c(-64.81, -64.73, -64.76)
)
print(island_metadata)
## b) Task: Create a new object called clean_metadata
##library(lubridate)
## Clean island names and convert installation dates
clean_metadata <- island_metadata |>
  mutate(
    island_name = str_trim(island_name),
    island_name = str_to_title(island_name),
    station_install = dmy(station_install)
  )
## View cleaned metadata
print(clean_metadata)


## Exercise 2: The Relational Join ####
## a) Join the penguins dataset with the cleaned island metadata
penguins_spatial <- penguins |>
  left_join(clean_metadata, by = join_by(island == island_name))
## View the joined dataset
head(penguins_spatial)
## b) Calculate maximum body mass by species and island
max_mass_matrix <- penguins_spatial |>
  drop_na(body_mass_g) |>
  group_by(species, island) |>
  summarise(
    max_mass = max(body_mass_g),
    .groups = "drop"
  ) |>
  pivot_wider(
    names_from = island,
    values_from = max_mass
  )
## View the wide summary matrix
max_mass_matrix


# Step 2.12 Keystone exercise: Estuary Fish Survey - Data Rescue Mission ####

## Phase 1: Ingestion and Decontamination ####
## a) load packages
## library(tidyverse)
## library(readxl)
## library(lubridate)
## b) Import catch log
## Define the file path
catch_path <- "data/workshop2/estuary_catch_log.xlsx"
## Identify all worksheets in the Excel file
catch_sheets <- excel_sheets(catch_path)
catch_sheets
## c) Combine all excel worksheets
##  AI prompt: How can I import all worksheets from an Excel
## file and combine them into a single data frame using tidyverse?
## Read and combine all worksheets
catch_raw <- catch_sheets |>
  map(\(sheet) read_excel(catch_path, sheet = sheet)) |>
  list_rbind()
## Inspect the imported catch data
head(catch_raw)
glimpse(catch_raw)
## d) string standardisation 
## inspect data 
unique(catch_raw$site)
unique(catch_raw$species)
## Standardise site and species names and convert sampling dates
catch_clean <- catch_raw |>
  mutate(
    site = str_squish(site),
    site = str_to_lower(site),
    site = str_replace_all(site, " ", "_"),
    species = str_squish(species),
    species = str_to_lower(species),
    species = str_replace_all(species, " ", "_"),
    date = as.Date(date)
  )
## Inspect cleaned data
glimpse(catch_clean)
## e) Import remaining dataset
## Import spatial metadata
metadata_raw <- read_csv("data/workshop2/estuary_metadata.csv")
## Import species dictionary
dictionary_raw <- read_csv("data/workshop2/species_dictionary.csv")
## Import water quality sensor data
sonde_raw <- read_csv("data/workshop2/estuary_sonde_data.csv")
## Inspect imported data
glimpse(metadata_raw)
glimpse(dictionary_raw)
glimpse(sonde_raw)
## f) Clean spatial metadata
## Standardise site names
metadata_clean <- metadata_raw |>
  mutate(
    site_name = str_squish(site_name),
    site_name = str_to_lower(site_name),
    site_name = str_replace_all(site_name, " ", "_")
  )
metadata_clean
## g) Clean species dictionary 
# Standardise common species names
dictionary_clean <- dictionary_raw |>
  mutate(
    common_name = str_squish(common_name),
    common_name = str_to_lower(common_name),
    common_name = str_replace_all(common_name, " ", "_"),
    scientific_name = str_squish(scientific_name)
  )
dictionary_clean
## h) Cleaning sonde data
## inspect data for hardware readings 
sum(sonde_raw$turbidity == -999, na.rm = TRUE)
## clean dataset
# Standardise site names, parse timestamps and remove hardware errors
sonde_clean <- sonde_raw |>
  mutate(
    site = str_squish(site),
    site = str_to_lower(site),
    site = str_replace_all(site, " ", "_"),
    timestamp = dmy_hm(timestamp, tz = "Australia/Brisbane"),
    turbidity = na_if(turbidity, -999)
  )
glimpse(sonde_clean)


## Phase 2: The Rational Architecture ####
## a) summarise daily water quality 
## Calculate daily mean temperature and salinity for each site
sonde_daily <- sonde_clean |>
  mutate(date = as.Date(floor_date(timestamp, unit = "day"),
                        tz = "Australia/Brisbane")) |>
  group_by(site, date) |>
  summarise(
    mean_temperature = mean(temperature, na.rm = TRUE),
    mean_salinity = mean(salinity, na.rm = TRUE),
    .groups = "drop"
  )
## b) Taxonomic translation
## Join the species dictionary to the catch dataset
catch_taxonomy <- catch_clean |>
  left_join(dictionary_clean,
            by = join_by(species == common_name))
## Inspect the joined dataset
glimpse(catch_taxonomy)
## c) The grand join 
## Attach spatial coordinates and estuary zones
catch_spatial <- catch_taxonomy |>
  left_join(metadata_clean,
            by = join_by(site == site_name))
glimpse(catch_spatial)
## Attach daily water quality measurements
estuary_master <- catch_spatial |>
  left_join(sonde_daily,
            by = join_by(site, date)) |>
  select(-species)
glimpse(estuary_master)


## Phase 3: The Zero-Catch Framework ####
## a) Check sampling coverage 
## Identify recorded sampling dates for each site
sampling_coverage <- estuary_master |>
  group_by(site) |>
  summarise(
    sampling_days = n_distinct(date),
    .groups = "drop"
  )
sampling_coverage
## Count unique site-date combinations
estuary_master |>
  distinct(site, date) |>
  nrow()
## b) Complete the zero-catch framework
## AI prompt: How can I use complete() and coalesce()
## to create zero-catch records for every species at each sampled site and date?
estuary_complete <- estuary_master |>
  select(site, date, scientific_name, count) |>
  complete(
    nesting(site, date),
    scientific_name
  ) |>
  mutate(count = coalesce(count, 0))
glimpse(estuary_complete)
## c) Reattach spatial and environmental information
## Attach spatial metadata and daily water quality
estuary_final <- estuary_complete |>
  left_join(metadata_clean,
            by = join_by(site == site_name)) |>
  left_join(sonde_daily,
            by = join_by(site, date))
glimpse(estuary_final)


## Phase 4: Statistical extractions ####
## a) Order estuary zones
## Arrange zones according to their spatial position
estuary_final <- estuary_final |>
  mutate(
    zone = factor(
      zone,
      levels = c("Upstream", "Middle", "Downstream", "Marine")
    )
  )
levels(estuary_final$zone)
## b) Calculate summary statistics
## Calculate mean, SD and SE of fish counts and salinity
## for each scientific taxon across estuary zones
estuary_summary <- estuary_final |>
  group_by(scientific_name, zone) |>
  summarise(
    n = n(),
    mean_count = mean(count),
    sd_count = sd(count),
    se_count = sd_count / sqrt(n),
    avg_salinity = mean(mean_salinity),
    sd_salinity = sd(mean_salinity),
    se_salinity = sd_salinity / sqrt(n),
    .groups = "drop"
  )
print(estuary_summary, width = Inf)


## Phase 5: Visual Communication THE FUN PART!####
## a) Create a multi-panel plot ####
## Visualise fish abundance along the salinity gradient
estuary_plot <- estuary_final |>
  ggplot(aes(x = mean_salinity,
             y = count,
             colour = zone)) +
  geom_point(size = 2, alpha = 0.6) +
  facet_wrap(~scientific_name, ncol = 2) +
  labs(
    title = "Fish Abundance Along the Ross River Estuary",
    x = "Daily Mean Salinity",
    y = "Daily Fish Count",
    colour = "Estuary Zone"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "italic"),
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )
estuary_plot
