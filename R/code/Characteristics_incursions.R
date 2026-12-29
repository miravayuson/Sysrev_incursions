library(tidyverse)
library(knitr)
library(writexl)

all_incursions <- read.csv(
  "data/all_incursions.csv",
  stringsAsFactors = FALSE)

domestic_incursions <- all_incursions %>%
  filter(
    str_to_lower(str_squish(Species)) %in%
      c("dog", "cat", "dog, fox, marten"))

vaccination_summary <- domestic_incursions %>%
  mutate(
    Vaccination = str_squish(Vaccination),
    Vaccination = na_if(Vaccination, ""),
    Vaccination = replace_na(Vaccination, "Not specified"),
    Vaccination = factor(
      Vaccination,
      levels = c(
        "Vaccinated",
        "Recently vaccinated",
        "Unvaccinated",
        "Not specified"))) %>%
  count(Continent, Vaccination) %>%
  pivot_wider(
    names_from = Vaccination,
    values_from = n,
    values_fill = 0,
    names_expand = TRUE) %>%
  arrange(Continent)

# Domestic incursions by continent

summarise_by_continent <- function(data, variable) {
  data %>%
    mutate(
      {{ variable }} := replace_na(
        na_if(str_squish(as.character({{ variable }})), ""),
        "Not specified")) %>%
    count(Continent, {{ variable }}) %>%
    pivot_wider(
      names_from = {{ variable }},
      values_from = n,
      values_fill = 0) %>%
    arrange(Continent)}

continent_summary <- domestic_incursions %>%
  count(Continent, name = "Total_incursions") %>%
  arrange(Continent)

origin_summary <- domestic_incursions %>%
  count(Origin_continent, name = "Source") %>%
  arrange(Origin_continent)

vaccination_summary <- summarise_by_continent(
  domestic_incursions, Vaccination)

age_summary <- summarise_by_continent(
  domestic_incursions, Age_class)

incursion_type_summary <- summarise_by_continent(
  domestic_incursions, Type_of_incursion)

phylogenetic_summary <- summarise_by_continent(
  domestic_incursions, Phylogenetic_analysis)

secondary_spread_summary <- summarise_by_continent(
  domestic_incursions, Local_transmission)

cross_species_summary <- summarise_by_continent(
  domestic_incursions, Unusual_cs_transmission)

borders_summary <- domestic_incursions %>%
  separate_longer_delim(
    Borders_crossed,
    delim = ",") %>%
  mutate(
    Borders_crossed = str_to_lower(
      str_squish(Borders_crossed)),
    Borders_crossed = na_if(Borders_crossed, ""),
    Borders_crossed = replace_na(
      Borders_crossed, "not specified"),
    Borders_crossed = recode(
      Borders_crossed,
      "in-country" = "Within country",
      "international" = "International (no shared borders)",
      "international (shared border)" = "International (transboundary)",
      "intercontinental" = "Intercontinental",
      "not specified" = "Not specified")) %>%
  
  count(Continent, Borders_crossed) %>%
  pivot_wider(
    names_from = Borders_crossed,
    values_from = n,
    values_fill = 0) %>%
  arrange(Continent) %>%
  select(
    Continent,
    `Within country`,
    `International (no shared borders)`,
    `International (transboundary)`,
    Intercontinental)

movement_summary <- domestic_incursions %>%
  mutate(
    Mode_of_travel = str_to_lower(
      str_squish(Mode_of_travel)),
    Mode_of_travel = recode(
      Mode_of_travel,
      "by land (presumed)" = "By land",
      "by water (presuemd)" = "By water",
      "by water (presumed)" = "By water",
      "by land/water (presumed)" = "By land, By water",
      "by air (presumed)" = "By air",
      "by air, land" = "By air, By land",
      "by air, land/water (presumed)" = "By air, By land, By water",
      "by air/land (presumed)" = "By air, By land",
      "by air/water (presumed)" = "By air, By water",
      "by land (presumed), air/water (presumed)" = "By land, By air, By water",
      "by land, air/water (presumed)" = "By land, By air, By water",
      "by water, land" = "By water, By land",
      "by air, other" = "By air, By land, By water",
      "by air" = "By air",
      "by land" = "By land",
      "by water" = "By water",
      "unknown" = "Unknown",
      "not specified" = "Unknown"),
    Mode_of_travel = na_if(Mode_of_travel, ""),
    Mode_of_travel = replace_na(Mode_of_travel, "Unknown")) %>%

  separate_longer_delim(
    Mode_of_travel,
    delim = ",") %>%
  
  mutate(
    Mode_of_travel = str_squish(Mode_of_travel)) %>%

  count(Continent, Mode_of_travel) %>%
  pivot_wider(
    names_from = Mode_of_travel,
    values_from = n,
    values_fill = 0) %>%
  arrange(Continent)

movement_summary <- movement_summary %>%
  select(
    Continent,
    `By air`,
    `By land`,
    `By water`,
    Unknown)

write_xlsx(
  list(
    "Total incursions" = continent_summary,
    "Incursion sources" = origin_summary,
    "Vaccination status" = vaccination_summary,
    "Age class" = age_summary,
    "Incursion type" = incursion_type_summary,
    "Phylogenetic analysis" = phylogenetic_summary,
    "Secondary spread" = secondary_spread_summary,
    "Cross-species transmission" = cross_species_summary,
    "Borders crossed" = borders_summary,
    "Form of movement" = movement_summary),
  "figures/Table1.csv")

# Wildlife incursions by continent

all_incursions <- read.csv(
  "data/all_incursions.csv",
  stringsAsFactors = FALSE)

wildlife_incursions <- all_incursions %>%
  filter(
    str_to_lower(str_squish(Species)) %in%
      c("dog, fox, marten", "anteater", "arctic fox", "badger", "coyote", "ethiopian wolf", "formosan ferret-badger", "fox", "golden jackal", "jackal", "otter", "raccoon", "raccoon dog", "red fox", "sable", "skunk" ))

summarise_by_continent <- function(data, variable) {
  
  data %>%
    mutate(
      {{ variable }} := replace_na(
        na_if(str_squish(as.character({{ variable }})), ""),
        "Not specified"
      )
    ) %>%
    count(Continent, {{ variable }}) %>%
    pivot_wider(
      names_from = {{ variable }},
      values_from = n,
      values_fill = 0) %>%
    arrange(Continent)}

continent_summary <- wildlife_incursions %>%
  count(Continent, name = "Total_incursions") %>%
  arrange(Continent)

origin_summary <- wildlife_incursions %>%
  count(Origin_continent, name = "Source") %>%
  arrange(Origin_continent)

incursion_type_summary <- summarise_by_continent(
  wildlife_incursions, Type_of_incursion)

phylogenetic_summary <- summarise_by_continent(
  wildlife_incursions, Phylogenetic_analysis)

secondary_spread_summary <- summarise_by_continent(
  wildlife_incursions, Local_transmission)

cross_species_summary <- summarise_by_continent(
  wildlife_incursions, Unusual_cs_transmission)

borders_summary <- wildlife_incursions %>%
  separate_longer_delim(
    Borders_crossed,
    delim = ",") %>%
  mutate(
    Borders_crossed = str_to_lower(
      str_squish(Borders_crossed)),
    Borders_crossed = na_if(Borders_crossed, ""),
    Borders_crossed = replace_na(
      Borders_crossed, "not specified"),
    Borders_crossed = recode(
      Borders_crossed,
      "in-country" = "Within country",
      "international" = "International (no shared borders)",
      "international (shared border)" = "International (transboundary)",
      "intercontinental" = "Intercontinental",
      "not specified" = "Not specified")) %>%
  
  count(Continent, Borders_crossed) %>%
  pivot_wider(
    names_from = Borders_crossed,
    values_from = n,
    values_fill = 0) %>%
  arrange(Continent) %>%
  select(
    Continent,
    `Within country`,
    `International (no shared borders)`,
    `International (transboundary)`,
    Intercontinental)

movement_summary <- wildlife_incursions %>%
  mutate(
    Mode_of_travel = str_to_lower(
      str_squish(Mode_of_travel)),
    Mode_of_travel = recode(
      Mode_of_travel,
      "by land (presumed)" = "By land",
      "by water (presuemd)" = "By water",
      "by water (presumed)" = "By water",
      "by land/water (presumed)" = "By land, By water",
      "by air (presumed)" = "By air",
      "by air, land" = "By air, By land",
      "by air, land/water (presumed)" = "By air, By land, By water",
      "by air/land (presumed)" = "By air, By land",
      "by air/water (presumed)" = "By air, By water",
      "by land (presumed), air/water (presumed)" = "By land, By air, By water",
      "by land, air/water (presumed)" = "By land, By air, By water",
      "by water, land" = "By water, By land",
      "by air, other" = "By air, By land, By water",
      "by water (frozen)" = "By water",
      "by land, water (frozen)" = "By land, By water",
      "by air" = "By air",
      "by land" = "By land",
      "by water" = "By water",
      "unknown" = "Unknown",
      "not specified" = "Unknown"),
    Mode_of_travel = na_if(Mode_of_travel, ""),
    Mode_of_travel = replace_na(Mode_of_travel, "Unknown")) %>%
  
  separate_longer_delim(
    Mode_of_travel,
    delim = ",") %>%
  
  mutate(
    Mode_of_travel = str_squish(Mode_of_travel)) %>%

  count(Continent, Mode_of_travel) %>%
  pivot_wider(
    names_from = Mode_of_travel,
    values_from = n,
    values_fill = 0) %>%
  arrange(Continent)

for (category in c("By air", "By land", "By water", "Unknown")) {
  if (!category %in% names(movement_summary)) {
    movement_summary[[category]] <- 0L}}

movement_summary <- movement_summary %>%
  select(
    Continent,
    `By air`,
    `By land`,
    `By water`,
    Unknown,
    everything())

write_xlsx(
  list(
    "Total incursions" = continent_summary,
    "Incursion sources" = origin_summary,
    "Incursion type" = incursion_type_summary,
    "Phylogenetic analysis" = phylogenetic_summary,
    "Secondary spread" = secondary_spread_summary,
    "Cross-species transmission" = cross_species_summary,
    "Borders crossed" = borders_summary,
    "Form of movement" = movement_summary),
  "figures/Table2.csv")