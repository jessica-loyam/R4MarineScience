# Workshop 1: Introduction ####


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



# 1.7.3 Ordering sequences with arrange() ####

## a) Sort by ascending ####
lightest_first <- arrange(penguins, body_mass_g)
## b) Sort by descending via desc() ####
heaviest_first <- arrange(penguins, desc(body_mass_g))
## c) Nested sorting (by group), sorted by descending length ####
stratified_morphology <- arrange(penguins, species, desc(bill_length_mm))

# 1.7.4 Introducing pipes (|>) ####
# Instead of creating variables for another string, using pipe passes data through transformations in a single linear flow.

# 1.7.5 Computing new attributes with mutate() ####

## a) Calculate morphological ratio ####
penguin_ratios <- penguins |>
  mutate(body_mass_kg = body_mass_g / 1000, # Convert grams to kilograms
         bill_ratio = bill_length_mm / bill_depth_mm # Bill ratio
  )
glimpse(penguin_ratios)



# Step 1.8 Data aggregation and ecological summarisation ####
# Viewing the data as a whole to identify the story such as allometry
# Achieved by using both group_by() and summarise()
# Groups according to interest then summaerising these groups 

## a) Grouping by species  ####
grouped_penguins <- group_by(penguins, species)
## b) Generating summary metrix from these groups ####
species_mass_summary <- summarise(
  grouped_penguins,
  mean_mass_g = mean(body_mass_g)
)
## c) Delearing missing values to be dropped using na.rm = True  ####
biological_signal <- penguins %>%
  group_by(species, sex) %>%
  summarise(
    sample_size = n(), # Count total individuals per category
    mean_mass_g = mean(body_mass_g, na.rm = TRUE), # Calculate mean ignoring missing cells
    sd_mass_g = sd(body_mass_g, na.rm = TRUE) # Standard deviation calculation
  )



# Step 1.9 Intergrating grammar with visual diagnostics in qmd ####
# Challenge: Visualizing body size and shape 

## a) Summary table  ####
# Calculate mean body mass for each species and island
# Use; pipe data to group_by() and summarise()
library(ggplot2)
summary_table <- penguins %>%
  group_by(species, island) %>%
  summarise(
    sample_size = n(), # Count total individuals per category
    mean_mass_g = mean(body_mass_g, na.rm = TRUE), # Calculate mean ignoring missing cells
    sd_mass_g = sd(body_mass_g, na.rm = TRUE) # Standard deviation calculation
  )
summary_table
## b) Visualization  ####
# use; pipe same dataset into ggplot(); 
# create boxplot; body_mass_g by species
# island map to fill or facet_wrap()
penguins_boxplot <- penguins %>%
  ggplot(aes(
    x = species, 
    y = body_mass_g, 
    fill = island)) +
  geom_boxplot() +
  labs(
    x = "Penguin Species", 
    y = "Body Mass (g)", 
    fill = "island"
  ) +
  theme_minimal ()


# 1.9.1 Wrangling and plotting in parallel ####

# 1.9.2 Piping directly to visualization ####

## a) Piping summarise to ggplot() ####
# Pipe directly from aggregation to plotting with error bars
mass_compare_plot <- penguins |>
  group_by(species, island) |>
  summarise(
    mean_mass = mean(body_mass_g, na.rm = TRUE),
    sd_mass = sd(body_mass_g, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) |>
  ggplot(aes(x = species, y = mean_mass, colour = island)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean_mass - sd_mass,
                    ymax = mean_mass + sd_mass), 
                width = 0.2) +
  labs(title = "Mean Body Mass by Species and Island",
       subtitle = "Error bars represent standard deviation", 
       y = "Mean Body Mass",
       x = "Species") +
  theme_minimal()

mass_compare_plot
## b) Create a new plot ####
# swapping sd_mass (standard deviation) for standard error; 
# divide sd by the square root of n (sd/sqrt(n))
 mass_summary_table_se <- penguins |>
  group_by(species, island) |>
  summarise(
    mean_mass = mean(body_mass_g, na.rm = TRUE),
    sd_mass = sd(body_mass_g, na.rm = TRUE),
    n = sum(!is.na(body_mass_g)),
    se_mass = sd_mass/sqrt(n),
    .groups = "drop"
  ) 
mass_compare_plot_se <-  mass_summary_table_se |>
  ggplot(aes(x = species, y = mean_mass, colour = island)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean_mass - se_mass,
                    ymax = mean_mass + se_mass), 
                width = 0.2) +
  labs(title = "Mean Body Mass by Species and Island",
       subtitle = "Error bars represent standard error", 
       y = "Mean Body Mass",
       x = "Species") +
  theme_minimal()

mass_compare_plot_se



# Step 1.10 Saving, exporting, and version milestone ####

## a) Create output directories if they don't exist ####
if (!dir.exists("outputs/figures")) dir.create("outputs/figures") # folder for figs
if (!dir.exists("outputs/tables")) dir.create("outputs/tables") # folder for tables
if (!dir.exists("Rdata")) dir.create("Rdata") # folder for Rdata objects

# From Challenge 1 and 2  ####

## a) Tables  ####
# CSV; colleborators that dont use R
# Exporting summary table as  universal text file (CSV)
write_csv(summary_table,"outputs/tables/penguin_species_summary_table.csv")
## b) RDS object; preserves my exact vector configs (i.e. numeric type definitions, col type) ####
saveRDS(summary_table, "outputs/tables/penguin_species_summary_table.rds")
## c) Figures ####
# ggplot built-function; ggsave()
ggsave("outputs/figures/mass_boxplot.png",
       plot = penguins_boxplot,
       width = 120, 
       height = 120,
       units = "mm",
       dpi = 300)

# From Challenge; last two ####

## a) Tables ####
# CSV; colleborators that dont use R
# Exporting summary table as  universal text file (CSV)
write_csv(mass_summary_table_se,"outputs/tables/penguin_species_mass_summary.csv")
## b) RDS object; preserves my exact vector configs (i.e. numeric type definitions, col type) ####
saveRDS(mass_summary_table_se, "outputs/tables/penguin_species_mass_summary.rds")
## c) Figures  ####
# ggplot built-function; ggsave()
ggsave("outputs/figures/mass_compare_plot.png",
       plot = mass_compare_plot_se,
       width = 120, 
       height = 120,
       units = "mm",
       dpi = 300)


