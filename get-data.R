library(tidyverse)
library(tidycensus)
library(tigris)

# api info
v24 <- load_variables(2024, "acs5")
view(v24)

# variables 
v24 |>
  filter(str_detect(name, "B14002")) |>
  View()

# school enrollment by state
school_states <- get_acs(
  geography = "state", 
  table = "B14002", 
  year = 2024, 
  survey = "acs5"
  )

school_state <- school_states |>
  mutate(
    school_type = case_match(variable, 
                             "B14002_008" ~ "Public",
                             "B14002_011" ~ "Public",
                             "B14002_014" ~ "Public",
                             "B14002_017" ~ "Public",
                             "B14002_032" ~ "Public",
                             "B14002_035" ~ "Public",
                             "B14002_038" ~ "Public",
                             "B14002_041" ~ "Public",
                             "B14002_009" ~ "Private",
                             "B14002_012" ~ "Private",
                             "B14002_015" ~ "Private",
                             "B14002_018" ~ "Private",
                             "B14002_033" ~ "Private",
                             "B14002_036" ~ "Private",
                             "B14002_039" ~ "Private",
                             "B14002_042" ~ "Private"
                             )
  ) |>
  filter (!is.na(school_type))

view(school_state)

# table
school_state <- school_state|>
  group_by(GEOID, NAME, school_type) |>
  summarize(enrollment = sum(estimate),
            .groups = "drop")

View(school_state_combined)

# total school enrollment
school_total <- school_state |>
  group_by(GEOID, NAME) |>
  summarize(total_enrollment = sum(enrollment))

# public enrollment percentage
public_school <- school_state |>
  filter(school_type == "Public") |>
  left_join(school_total, by = c("GEOID", "NAME")) |>
  mutate(percent = enrollment / total_enrollment * 100,
         year = 2024)

view(public_school)

# enrollment by county
get_school_county <- function(school_year) {
  
  school_counties <- get_acs(
    geography = "county",
    table = "B14002",
    year = school_year,
    survey = "acs5"
  )
  
  # school enrollment by county
  school_county <- school_counties |>
    mutate(
      school_type = case_match(variable,
                               "B14002_008" ~ "Public",
                               "B14002_011" ~ "Public",
                               "B14002_014" ~ "Public",
                               "B14002_017" ~ "Public",
                               "B14002_032" ~ "Public",
                               "B14002_035" ~ "Public",
                               "B14002_038" ~ "Public",
                               "B14002_041" ~ "Public",
                               "B14002_009" ~ "Private",
                               "B14002_012" ~ "Private",
                               "B14002_015" ~ "Private",
                               "B14002_018" ~ "Private",
                               "B14002_033" ~ "Private",
                               "B14002_036" ~ "Private",
                               "B14002_039" ~ "Private",
                               "B14002_042" ~ "Private"
      )
    ) |>
    filter(!is.na(school_type))
  
  # county enrollment by type of school
  school_county <- school_county |>
    group_by(GEOID, NAME, school_type) |>
    summarize(enrollment = sum(estimate),
              .groups = "drop")
  
  # total enrollment by county
  county_total <- school_county |>
    group_by(GEOID, NAME) |>
    summarize(total_enrollment = sum(enrollment),
              .groups = "drop")
  
  # public school enrollment percentage per county
  public_county <- school_county |>
    filter(school_type == "Public") |>
    left_join(county_total, by = c("GEOID", "NAME")) |>
    mutate(percent = enrollment / total_enrollment * 100,
           year = school_year)
  
  return(public_county)
}

county_2024 <- get_school_county(2024)

View(county_2024)

# county enrollment 2009-2024
county_years_combined <- bind_rows(
  get_school_county(2009),
  get_school_county(2010),
  get_school_county(2011),
  get_school_county(2012),
  get_school_county(2013),
  get_school_county(2014),
  get_school_county(2015),
  get_school_county(2016),
  get_school_county(2017),
  get_school_county(2018),
  get_school_county(2019),
  get_school_county(2020),
  get_school_county(2021),
  get_school_county(2022),
  get_school_county(2023),
  get_school_county(2024)
)

View(county_years_combined)

# public school enrollment by county (avg)
county_average <- county_years_combined |>
  group_by(GEOID) |>
  summarize(avg_percent = mean(percent, na.rm = TRUE),
            .groups = "drop")

View(county_average)

# county map
county_map <- counties(cb = TRUE, year = 2024) |>
  left_join(county_average, by = "GEOID") |>
  filter(!is.na(avg_percent))

# map parameters
county_colors <- colorNumeric(
  palette = "mako",
  domain = county_map$avg_percent
)

# Interactive county map
leaflet(county_map) |>
  setView(lng = -98, lat = 39, zoom = 4) |>
  addPolygons(
    fillColor = ~county_colors(avg_percent),
    fillOpacity = 1,
    color = "black",
    weight = 0.5,
    label = ~paste(NAME, round(avg_percent, 2), "%"),
    layerId = ~GEOID
  ) |>
  addLegend(
    pal = county_colors,
    values = ~avg_percent,
    title = "Public Enrollment (%)"
  )

# county data 
saveRDS(county_years_combined, "county_years_combined.rds")
saveRDS(county_map, "county_map.rds")