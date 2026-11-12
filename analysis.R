library(tidyverse)
library(readxl)
library(sf)
library(ggrepel)
library(ggspatial)
library(cowplot)
library(showtext)

# Regiser fonts. For replication, you might consider adjusting based on your own system/preferences

font_add(
  family = "Arial Narrow",
  regular = "ARIALN.TTF",
  bold = "ARIALNB.TTF",
  italic = "ARIALNI.TTF",
  bolditalic = "ARIALNBI.TTF"
)
showtext_auto()

# Text size in the PNG copies of the figures depends on this matching their dpi
showtext_opts(dpi = 300)

source("helpers/rank_force_regex.R", encoding = "UTF-8")
source("helpers/table_4.R")

# Read in the processed csv file:
# Update placeholder with the actual timestamp that was used in the
# filename when saving the processed data frame in process_data.R

placeholder <- "2026-10-24"

paste0("processed_data/mediazona_cases_processed_", placeholder, ".csv") |>
  read_csv(guess_max = 100000) |>
  mutate(
    # Five rank groups of the rank reference table
    rank_large_f = rank_large_factor(match(rank_large_f, rank_large_levels()) - 1L),
    # Six groups for figures, tables and the ordered models
    rank_group_f = rank_group_factor(as.integer(rank_large_f) - 1L, rank_num),
    # CSV import loses factor levels; keep the reference age cohort explicit.
    age_group = factor(age_group, levels = c("<25", "25-29", "30-34", "35-39", "40+", "Missing")),
    age_group2 = factor(age_group2, levels = c("<30", "30-39", "40+", "Missing")),
    # Buryat, Tuvan and Yakut are the only indigenous Siberian groups in the classifier.
    # BelRusUkr (Eastern Slavic) is the reference category.
    ethnic_group = fct_collapse(agr_ethnos, Siberian = c("Buryat", "Tuvan", "Yakut")) |>
      fct_relevel("BelRusUkr"),
    name_group = case_when(
      agr_ethnos == "BelRusUkr" ~ "Eastern Slavic",
      is.na(agr_ethnos) | agr_ethnos == "INVALID" ~ NA_character_,
      T ~ "Non-Eastern Slavic"
    )
  ) -> mz_natl_ranks_ethn_type

# Men aged 18-54 by region on 1 January 2022 (Rosstat, with the 2020 census results)

read_excel("ancillary_data/Chisl_polvozr_01-01-2022_VPN-2020.xlsx", sheet = "М_Г+С") |>  # Men, urban + rural
  janitor::clean_names() |>
  # Keep regions only, drop federal district totals
  filter(!str_detect(cislennost_naselenia_po_polu_i_vozrastu_po_sub_ektam_rossijskoj_federacii_na_1_anvara_2022_goda, "федеральный округ")) |>
  # Columns 24-61 are ages 18-55
  select(c(1, 24:(24+37))) |>
  type_convert() |>
  mutate(
    # Ages 18-54
    total_military_age = rowSums(across(c(2:38)))
  ) |>
  select(1, total_military_age) |>
  rename(fed_unit = cislennost_naselenia_po_polu_i_vozrastu_po_sub_ektam_rossijskoj_federacii_na_1_anvara_2022_goda) |>
  # Clean up missing/total rows
  filter(!str_detect(fed_unit, "Российская Федерация|Мужчины|переписи населения|1 16 – 61 лет|2 62 года и более")) |>
  # Explicitly avoid double counting
  filter(!fed_unit %in% c("Архангельская область", "Тюменская область")) |>
  mutate(
    fed_unit = str_remove(fed_unit, " без автономии|г. | без автономий"),
    fed_unit = str_replace(fed_unit, "–", "-"),
    fed_unit = str_trim(str_squish(fed_unit)),
    fed_unit = case_when(
      fed_unit == "Кемеровская область - Кузбасс" ~ "Кемеровская область",
      fed_unit == "Ханты-Мансийский авт. округ - Югра" ~ "Ханты-Мансийский автономный округ - Югра",
      fed_unit == "Карачаево-Черкесская Республика" ~ "Республика Карачаево-Черкесия",
      fed_unit == "Республика Северная Осетия - Алания" ~ "Республика Северная Осетия-Алания",
      TRUE ~ fed_unit
    )
  ) -> male_18_54_by_region

# Deaths per 100,000 men aged 18-54, by region

mz_natl_ranks_ethn_type |>
  count(region, federal_district) |>
  inner_join(male_18_54_by_region, by = c("region" = "fed_unit")) |>
  mutate(casualty_per_100k = (n / total_military_age) * 100000) -> casualty_by_region


                    #################
                    # F I G U R E S #
                    #################


#####################################################
# Figure 4: flow chart of the data generation process
#####################################################

tibble(
  step = 1:9,
  label = c(
    "Russian military-age population (Societal Base Population)",
    "Recruitment / conscription / contract service",
    "Assignment to branch, unit, occupation",
    "Promotion / rank accumulation",
    "Deployment and combat exposure",
    "Killed in action",
    "Publicly documented (on 3-6 month delay)",
    "Confirmation of death, entered into Mediazona",
    "De-Identification, Name Recognition, Rank Missingness Assessed"
  ),
  y = 9.4 - (step - 1) * 1.1
) -> flow_steps

ggplot() +
  # Highlighted step and the war box
  annotate("rect", xmin = 1.15, xmax = 5.05, ymin = 4.7, ymax = 5.3, fill = "#d9d9d9", color = "black", linewidth = 0.4) +
  annotate("rect", xmin = 5.75, xmax = 9.95, ymin = 4.62, ymax = 5.38, fill = "#d9d9d9", color = "black", linewidth = 0.4) +
  geom_text(data = flow_steps, aes(x = 3.1, y = y, label = label), family = "Arial Narrow", size = 5) +
  geom_segment(
    data = flow_steps |> filter(step < 9),
    aes(x = 3.1, xend = 3.1, y = y - 0.32, yend = y - 1.1 + 0.32),
    arrow = arrow(length = unit(0.1, "cm"), type = "closed"),
    linewidth = 0.3
  ) +
  # Vertical dividers above and below the war box
  annotate("segment", x = 6.4, xend = 6.4, y = 9.8, yend = 5.9, linewidth = 0.4) +
  annotate("segment", x = 6.4, xend = 6.4, y = 4.1, yend = 0.2, linewidth = 0.4) +
  annotate("text", x = 7.85, y = 5, label = "2022 RUSSO-UKRAINE WAR", family = "Arial Narrow", size = 6.5) +
  annotate("text", x = 7.85, y = 8.4, label = "Data Generation\nProcess For DSB (2025)", family = "Arial Narrow", size = 6.5, lineheight = 0.9) +
  annotate("text", x = 7.85, y = 6.9, label = "[Data Leak Likely Originated In\nFar Eastern Military District, 2017]", family = "Arial Narrow", size = 3.5) +
  annotate("text", x = 7.85, y = 3.1, label = "Data Generation\nProcess For DBS (2026)", family = "Arial Narrow", size = 6.5, lineheight = 0.9) +
  annotate("text", x = 7.85, y = 1.9, label = "[Data Scraping CAO 7.27.2026]", family = "Arial Narrow", size = 3.5) +
  coord_cartesian(xlim = c(0, 10), ylim = c(0, 10), expand = FALSE) +
  theme_void() +
  theme(plot.background = element_rect(fill = "white", color = "black", linewidth = 0.8))

ggsave("figures_and_tables/figure_4_flow_chart_data_generation.pdf", width = 10, height = 5.8, device = cairo_pdf)
ggsave("figures_and_tables/figure_4_flow_chart_data_generation.png", width = 10, height = 5.8, dpi = 300, bg = "white")


#####################################################
# Figure 1: map of deaths per 100,000 men aged 18-54 by region
#####################################################

reg_lookup_tab <- read_csv("ancillary_data/bbc_mediazona_geography.csv")

russia_outline <- st_read("ancillary_data/shapefiles/RU_polar_epsg_3576.shp") |>
  left_join(reg_lookup_tab, by = "ID_1") |>
  left_join(casualty_by_region, by = c("RU_NAME" = "region")) |>
  mutate(
    share_category = cut(
      casualty_per_100k,
      breaks = c(0, 300, 600, 900, 1200, 1500, 2500),
      labels = c("<= 300]", "(300 - 600]", "(600 - 900]", "(900 - 1200]", "(1200 - 1500]", "(1500+"),
      include.lowest = TRUE
    ),
    # Regions without a rate (no recorded deaths or no population match) go to the lowest class
    share_category = replace_na(share_category, "<= 300")
  )

russia_fed_district_outline <- st_read("ancillary_data/shapefiles/RU_fed_distr_epsg_3576.shp") |>
  mutate(
    centroid = st_centroid(geometry),
    x = st_coordinates(centroid)[, 1],
    y = st_coordinates(centroid)[, 2]
  )

### Build main and inset maps

ggplot(data = russia_outline) +
  geom_sf(aes(fill = share_category), color = "#383535", linewidth = 0.2) +
  geom_sf(data = russia_fed_district_outline, fill = NA,
          color = "black", linewidth = 0.2) +
  geom_text_repel(
    data = russia_fed_district_outline,
    aes(x = x, y = y, label = toupper(NAME)),
    family = "Arial Narrow",
    size = 8,
    color = "black",
    box.padding = 0.5,
    point.padding = 0.5,
    bg.color = "white",
    bg.r = 0.15,
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c("#d3d3d3", "#a9a9a9", "#808080", "#5c5b5b", "#4d4d4d", "#3a3a3a"),
    name = "Deaths per 100,000 men aged 18-54",
    guide = guide_legend(
      override.aes = list(size = 2, shape = 15, stroke = 0.1)
    )
  ) +
  labs(
    caption = "Crimea and Sevastopol are internationally recognized as part of Ukraine. Russia illegally occupied and annexed these territories in 2014"
  ) +
  annotation_scale(
    location = "br",
    style = "ticks",
    text_family = "Arial Narrow",
    text_cex = 1.5,
    line_width = 0.4,
    height = unit(0.2, "cm"),
    width_hint = 0.15,
    pad_x = unit(0.5, "cm"),
    pad_y = unit(0.3, "cm")
  ) +
  theme_minimal() +
  theme(
    text = element_text(family = "Arial Narrow"),
    plot.caption = element_text(size = 20, hjust = 1, face = "italic"),
    legend.title = element_text(size = 22),
    legend.title.position = "top",
    legend.text = element_text(size = 20),
    legend.position = c("top"),
    legend.justification = "center",
    legend.direction = "horizontal",
    legend.box = "vertical",
    legend.box.just = "center",
    legend.spacing.y = unit(0.05, "cm"),
    legend.byrow = TRUE,
    legend.key.size = unit(1, "cm"),
    legend.key.width = unit(1, "cm"),
    legend.key.height = unit(0.6, "cm"),
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank()
  ) -> map_main

## Rotate inset layers

rotate_sf <- function(sf_object, angle) {
  radians <- angle * pi / 180
  rotation_matrix <- matrix(
    c(cos(radians), sin(radians), -sin(radians), cos(radians)),
    nrow = 2, ncol = 2
  )
  st_geometry(sf_object) <- st_geometry(sf_object) * rotation_matrix
  sf_object
}

rotated_map <- rotate_sf(russia_outline, angle = -69)

rotate_sf(russia_fed_district_outline, angle = -69) |>
  mutate(
    centroid = st_centroid(geometry),
    x = st_coordinates(centroid)[, 1],
    y = st_coordinates(centroid)[, 2],
    y = case_when(
      NAME == "Central" ~ -3697507.0,
      T ~ y
    ),
    NAME = case_when(
      NAME %in% c("Far East", "Siberia") ~ NA_character_,
      T ~ as.character(NAME)
    )
  ) -> rotated_map_fd

ggplot(data = rotated_map) +
  geom_sf(aes(fill = share_category), color = "#383535", linewidth = 0.2) +
  geom_sf(data = rotated_map_fd, fill = NA, color = "black", linewidth = 0.2) +
  scale_fill_manual(
    values = c("#d3d3d3", "#a9a9a9", "#808080", "#5c5b5b", "#4d4d4d", "#3a3a3a")
  ) +
  geom_text_repel(
    data = rotated_map_fd,
    aes(x = x, y = y, label = toupper(NAME)),
    family = "Arial Narrow",
    size = 5,
    color = "black",
    box.padding = 0.5,
    point.padding = 0.5,
    bg.color = "white",
    bg.r = 0.15,
    fontface = "bold",
    max.overlaps = 1
  ) +
  coord_sf(
    xlim = c(-335307, 2796789),
    ylim = c(-4700000, -2000000)
  ) +
  annotate(
    geom = "text",
    x = 0,
    y = -4400000,
    label = "European Russia and\nthe North Caucasus",
    family = "Arial Narrow",
    size = 4.5,
    color = "black",
    fontface = "bold"
  ) +
  annotation_scale(
    location = "bl",
    style = "ticks",
    text_family = "Arial Narrow",
    line_width = 1,
    height = unit(0.15, "cm")
  ) +
  theme_void() +
  theme(
    legend.position = "none",
    text = element_text(family = "Arial Narrow"),
    plot.background = element_rect(fill = "white", color = "black", linewidth = 1)
  ) -> map_inset

# Combine maps

map_casualty_per_male_pop <- ggdraw() +
  draw_plot(map_main, x = 0.1, y = 0, width = 0.9, height = 0.97) +
  draw_plot(map_inset, x = 0.01, y = 0.55, width = 0.3, height = 0.5)

map_casualty_per_male_pop

ggsave("figures_and_tables/figure_1_map_casualty_per_male_pop.pdf", dpi = 300, width = 7015, height = 4960, units = "px", device = cairo_pdf)
ggsave("figures_and_tables/figure_1_map_casualty_per_male_pop.png", dpi = 300, width = 7015, height = 4960, units = "px", bg = "white")

#################################################################
# Figure 2: rank groups by force type
#################################################################

mz_natl_ranks_ethn_type |>
  filter(force_type != "No data", !is.na(rank_group_f)) |>
  count(force_type, rank_group_f) |>
  group_by(force_type) |>
  mutate(
    prop = n / sum(n),
    # Force type label with the number of records behind each bar
    force_label = paste0(force_type, " (N = ", scales::comma(sum(n)), ")")
  ) |>
  ungroup() |>
  mutate(
    # Largest force type on top
    force_label = fct_reorder(force_label, n, .fun = sum),
    rank_group_f = fct_rev(rank_group_f),
    prop_label = if_else(prop < 0.01, "", scales::percent(prop, accuracy = 1, suffix = ""))
  ) |>
  ggplot(aes(force_label, prop, fill = rank_group_f)) +
  geom_col(position = "stack") +
  geom_text(
    # group keeps the labels stacked in the same order as the bars;
    # white labels on the dark officer fills, black on the light ones
    aes(
      group = rank_group_f,
      label = prop_label,
      color = if_else(rank_group_f %in% c("Junior officers", "Senior officers", "General officers"), "white", "black")
    ),
    position = position_stack(vjust = 0.5),
    family = "Arial Narrow", size = 3,
    show.legend = FALSE,
    na.rm = TRUE
  ) +
  scale_color_identity() +
  scale_fill_manual(
    values = c(
      "Enlisted" = "#d9d9d9",
      "Sergeants" = "#bdbdbd",
      "Warrant officers" = "#969696",
      "Junior officers" = "#737373",
      "Senior officers" = "#252525",
      "General officers" = "#000000"
    ),
    name = "Rank group"
  ) +
  labs(caption = "Percent of records within each force type. Records with missing rank or force type are excluded.") +
  coord_flip() +
  theme_bw() +
  # reverse legend order to match stack order
  guides(fill = guide_legend(reverse = TRUE)) +
  theme(
    legend.position = "top",
    legend.title = element_blank(),
    legend.text = element_text(family = "Arial Narrow", size = 10),
    plot.caption = element_text(family = "Arial Narrow", size = 8),
    axis.text.y = element_text(family = "Arial Narrow", size = 11),
    axis.title = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.x = element_blank()
  )

ggsave("figures_and_tables/figure_2_rank_by_force_type.pdf", width = 8.5, height = 3, dpi = 600, device = cairo_pdf)
ggsave("figures_and_tables/figure_2_rank_by_force_type.png", width = 8.5, height = 3, dpi = 300, bg = "white")


                    ###############
                    # T A B L E S #
                    ###############

total_number_of_records <- nrow(mz_natl_ranks_ethn_type)

#####################################################
## Table 1: missing values by variable
#####################################################

tibble(
  Description = c(
    "Total number of records",
    "Missing in rank variable",
    "Missing in the type of forces",
    "Missing in region variable",
    "Missing in the date of birth (DOB) variable"
  ),
  n = c(
    total_number_of_records,
    sum(is.na(mz_natl_ranks_ethn_type$rank_large_f)),
    sum(mz_natl_ranks_ethn_type$force_type == "No data"),
    sum(mz_natl_ranks_ethn_type$federal_district == "Unknown"),
    # Dates of birth that do not parse as day-month-year count as missing
    sum(is.na(lubridate::dmy(mz_natl_ranks_ethn_type$birth, quiet = T)))
  )
) |>
  mutate(`%` = round(100 * n / total_number_of_records, 1)) -> table_missing_values

table_missing_values

write_csv(table_missing_values, "figures_and_tables/table_1_missing_values.csv")

#####################################################
## Table 2: population and deaths by ethnic group
#####################################################

# 2020 census, volume 5, table 8: largest nationalities by age and sex, Russia as a whole

read_excel(
  "ancillary_data/Tom5_tab8_VPN-2020.xlsx", sheet = "Российская Федерация",
  col_names = FALSE, col_types = "text", .name_repair = "unique_quiet"
) |>
  select(label = 1, total = 2, men = 3) |>
  mutate(
    # The source uses long dashes
    label = str_replace_all(str_squish(label), "–", "-"),
    # Each block starts with the ethnicity, on the row before "в том числе в возрасте, лет:"
    block_start = lead(str_detect(label, "^в том числе"), default = FALSE),
    ethnicity = if_else(block_start, label, NA_character_)
  ) |>
  fill(ethnicity) |>
  filter(!is.na(ethnicity), !is.na(label)) |>
  mutate(
    across(c(total, men), ~ as.numeric(if_else(.x == "-", "0", .x))),
    ethnicity = str_squish(str_remove(ethnicity, "\\s*\\(.*$"))
  ) |>
  group_by(ethnicity) |>
  # Age bands of men; 18-19 year olds are estimated as 40% of the 15-19 band
  summarise(
    population = total[block_start],
    men_18_54 = round(men[label == "15 - 19"] * 0.4, 2) +
      sum(men[label %in% c("20 - 24", "25 - 29", "30 - 34", "35 - 39", "40 - 44", "45 - 49", "50 - 54")])
  ) |>
  # Subgroups are already counted in Russians, Tatars and Mordva
  filter(!ethnicity %in% c("Казаки", "Кряшены", "Мордва-эрзя")) -> census_ethnicity

# Everyone with a known nationality in this table is the 100% for the census shares
census_known <- census_ethnicity |> summarise(across(c(population, men_18_54), sum))

# Census nationalities behind each group of the Bessudnov et al. classifier
classifier_groups <- c(
  "Русские" = "BelRusUkr", "Украинцы" = "BelRusUkr", "Белорусы" = "BelRusUkr",
  "Татары" = "BashTat", "Башкиры" = "BashTat", "Крымские татары" = "BashTat",
  "Чеченцы" = "CheDagIng", "Ингуши" = "CheDagIng", "Аварцы" = "CheDagIng", "Даргинцы" = "CheDagIng",
  "Кумыки" = "CheDagIng", "Лезгины" = "CheDagIng", "Лакцы" = "CheDagIng", "Табасараны" = "CheDagIng",
  "Ногайцы" = "CheDagIng", "Агулы" = "CheDagIng", "Рутульцы" = "CheDagIng",
  "Кабардинцы" = "KabAdKarBalOs", "Адыгейцы" = "KabAdKarBalOs", "Черкесы" = "KabAdKarBalOs",
  "Карачаевцы" = "KabAdKarBalOs", "Балкарцы" = "KabAdKarBalOs", "Осетины" = "KabAdKarBalOs",
  "Армяне" = "Armenian", "Азербайджанцы" = "Azerbaijani", "Грузины" = "Georgian",
  "Казахи" = "KazKyr", "Киргизы" = "KazKyr", "Таджики" = "TajUzb", "Узбеки" = "TajUzb",
  "Буряты" = "Buryat", "Тувинцы" = "Tuvan", "Якуты" = "Yakut",
  "Калмыки" = "Kalmyk", "Молдаване" = "Moldovan", "Евреи" = "Jewish"
)

classifier_group_labels <- c(
  "BelRusUkr" = "Eastern Slavic (Belarusian, Russian, Ukrainian)",
  "BashTat" = "Tatar or Bashkir",
  "CheDagIng" = "Chechen, Dagestani or Ingush",
  "KabAdKarBalOs" = "Kabardin, Adyghe, Karachay, Balkar or Ossetian",
  "Armenian" = "Armenian",
  "Azerbaijani" = "Azerbaijani",
  "Georgian" = "Georgian",
  "KazKyr" = "Kazakh or Kyrgyz",
  "TajUzb" = "Tajik or Uzbek",
  "Buryat" = "Buryat",
  "Tuvan" = "Tuvan",
  "Yakut" = "Yakut",
  "Kalmyk" = "Kalmyk",
  "Moldovan" = "Moldovan",
  "Jewish" = "Jewish"
)

# Deaths by classifier group: all records with a valid prediction
mz_natl_ranks_ethn_type |>
  filter(!is.na(name_group)) |>
  count(classifier_group = as.character(agr_ethnos), name = "deaths") -> deaths_by_group

# Nationalities without a classifier group are not shown, but count in the census 100%
census_ethnicity |>
  mutate(classifier_group = classifier_groups[ethnicity]) |>
  filter(!is.na(classifier_group)) |>
  group_by(classifier_group) |>
  summarise(across(c(population, men_18_54), sum)) |>
  left_join(deaths_by_group, by = "classifier_group") |>
  arrange(desc(men_18_54)) |>
  mutate(classifier_group = classifier_group_labels[classifier_group]) |>
  bind_rows(
    census_known |>
      mutate(classifier_group = "All with known nationality", deaths = sum(deaths_by_group$deaths))
  ) |>
  transmute(
    Group = classifier_group,
    Population = population,
    `% of population` = round(100 * population / census_known$population, 2),
    `Men 18-54` = round(men_18_54),
    `% of men 18-54` = round(100 * men_18_54 / census_known$men_18_54, 2),
    `Deaths documented by Mediazona` = deaths,
    `% of deaths` = round(100 * deaths / sum(deaths_by_group$deaths), 2)
  ) -> table_population_deaths_by_group

table_population_deaths_by_group

write_csv(table_population_deaths_by_group, "figures_and_tables/table_2_population_deaths_by_group.csv")

#####################################################
## Table 3: deaths by federal district
#####################################################

# Men aged 18-54 and deaths in the regions matched to the Rosstat table
casualty_by_region |>
  group_by(federal_district) |>
  summarise(deaths_matched = sum(n), men_18_54 = sum(total_military_age)) |>
  mutate(
    pct_men_18_54 = round(100 * men_18_54 / sum(men_18_54), 1),
    deaths_per_100k = round(100000 * deaths_matched / men_18_54)
  ) -> population_by_district

mz_natl_ranks_ethn_type |>
  mutate(
    federal_district = case_when(
      federal_district %in% c("Abroad", "DNR/LNR", "Foreigners", "Unknown") ~ "Other",
      T ~ federal_district
    )
  ) |>
  count(federal_district) |>
  mutate(pct_of_records = round(100 * n / sum(n[federal_district != "Other"]), 1)) |>
  left_join(population_by_district |> select(federal_district, pct_men_18_54, deaths_per_100k), by = "federal_district") |>
  arrange(federal_district == "Other", desc(n)) -> table_deaths_by_district

table_deaths_by_district

write_csv(table_deaths_by_district, "figures_and_tables/table_3_deaths_by_district.csv")

#####################################################
## Table 4: rank groups by name group (Bessudnov et al. classifier)
#####################################################

mz_natl_ranks_ethn_type |>
  filter(!is.na(rank_group_f), !is.na(name_group)) |>
  count(name_group, rank_group_f) |>
  group_by(name_group) |>
  mutate(pct = 100 * n / sum(n)) |>
  ungroup() |>
  bind_rows(
    mz_natl_ranks_ethn_type |>
      filter(!is.na(rank_group_f), !is.na(name_group)) |>
      count(name_group) |>
      mutate(rank_group_f = "Total", pct = 100)
  ) |>
  mutate(
    rank_group_f = fct_relevel(as.character(rank_group_f), c(rank_group_levels(), "Total")),
    cell = paste0(scales::comma(n), " (", sprintf("%.1f", pct), "%)")
  ) |>
  select(`Rank group` = rank_group_f, name_group, cell) |>
  pivot_wider(names_from = name_group, values_from = cell) |>
  arrange(`Rank group`) -> table_rank_by_name_group

table_rank_by_name_group

write_csv(table_rank_by_name_group, "figures_and_tables/table_4_rank_by_name_group.csv")


                    ###############
                    # M O D E L S #
                    ###############

# Linear probability models of officer status (junior, senior or general officer = 1)
# with region fixed effects and standard errors clustered by region (reviewer comments 13 and 14).
# The sample has known officer status, a home region in Russia (regional variables
# exist only for Russian regions) and a valid Bessudnov et al. prediction.
# Inferred sex and the Memorial score are not used (reviewer comments 17 and 21).

mz_natl_ranks_ethn_type |>
  filter(!is.na(officer), !is.na(quintile), !is.na(ethnic_group), ethnic_group != "INVALID") |>
  mutate(ethnic_group = fct_drop(ethnic_group)) -> model_sample

army_navy_other <- model_sample |> filter(force_type %in% c("Army", "Navy", "Other"))

lpm_nese <- fixest::feols(
  officer ~ nese_bessudnov + force_type + age_group2 + millionaires | region,
  data = model_sample, cluster = ~region
)

lpm_nese_age <- fixest::feols(
  officer ~ age_group2 * nese_bessudnov + force_type + millionaires | region,
  data = model_sample, cluster = ~region
)

lpm_groups <- fixest::feols(
  officer ~ ethnic_group + force_type + age_group2 + millionaires | region,
  data = model_sample, cluster = ~region
)

lpm_groups_army_navy_other <- fixest::feols(
  officer ~ ethnic_group + force_type + age_group2 + millionaires | region,
  data = army_navy_other, cluster = ~region
)

# Senior or general officers against junior officers, by group (Models 5 and 6).
# Officers whose rank level is unknown drop out.

model_sample |>
  filter(rank_large_f %in% c("Junior officers", "Senior officers", "General officers")) |>
  mutate(senior = as.integer(rank_large_f %in% c("Senior officers", "General officers"))) -> officer_sample

lpm_senior <- fixest::feols(
  senior ~ ethnic_group + force_type + age_group2 + millionaires | region,
  data = officer_sample, cluster = ~region
)

lpm_senior_army_navy_other <- fixest::feols(
  senior ~ ethnic_group + force_type + age_group2 + millionaires | region,
  data = officer_sample |> filter(force_type %in% c("Army", "Navy", "Other")), cluster = ~region
)

# Models 1-4: officer status; Models 5-6: senior or general officer among officers
lpm_models <- list(
  "Model 1" = lpm_nese,
  "Model 2" = lpm_nese_age,
  "Model 3" = lpm_groups,
  "Model 4" = lpm_groups_army_navy_other,
  "Model 5" = lpm_senior,
  "Model 6" = lpm_senior_army_navy_other
)

# The senior officer models on their own, for the data annex
senior_models <- list("Model 1" = lpm_senior, "Model 2" = lpm_senior_army_navy_other)

# Data annex: the same models with regional variables instead of region fixed effects,
# on the same records, with standard errors clustered by region

regional_models <- map(lpm_models, function(lpm) {
  fixest::feols(
    update(formula(lpm, type = "linear"), . ~ . + quintile + national_republics + ethn_category),
    data = fixest::fixest_data(lpm, sample = "estimation"),
    cluster = ~region
  )
})

# Robustness: the same specifications as ordered logits of the six rank groups,
# with region dummies. Records with officer status but an unknown officer level drop out.
# Regions where everyone has the same rank group give infinite region coefficients,
# so they are dropped, as the fixed effects in the linear models do with singletons.
# Only Models 1-4 have ordered versions: Models 5 and 6 are already within the officer ranks.

ordered_models <- map(lpm_models[paste("Model", 1:4)], function(lpm) {
  fixest::fixest_data(lpm, sample = "estimation") |>
    filter(!is.na(rank_group_f)) |>
    group_by(region) |>
    filter(n_distinct(rank_group_f) > 1) |>
    ungroup() |>
    # Empty levels make the Hessian singular
    droplevels() -> ordered_data

  ordinal::clm(
    update(formula(lpm, type = "linear"), rank_group_f ~ . + region),
    data = ordered_data
  )
})

# Save without data: lean fixest objects and ordered models without the model frame
dir.create("models/manuscript", showWarnings = F)

iwalk(lpm_models, function(model, name) {
  summary(model, lean = TRUE) |>
    write_rds(paste0("models/manuscript/lpm_", str_replace(tolower(name), " ", "_"), ".rds"))
})

iwalk(regional_models, function(model, name) {
  summary(model, lean = TRUE) |>
    write_rds(paste0("models/manuscript/regional_", str_replace(tolower(name), " ", "_"), ".rds"))
})

iwalk(senior_models, function(model, name) {
  summary(model, lean = TRUE) |>
    write_rds(paste0("models/manuscript/senior_", str_replace(tolower(name), " ", "_"), ".rds"))
})

iwalk(ordered_models, function(model, name) {
  model$model <- NULL
  write_rds(model, paste0("models/manuscript/ordered_", str_replace(tolower(name), " ", "_"), ".rds"))
})

#####################################################
## Table 5: regression table
#####################################################

lpm_table <- generate_table_4(lpm_models, fit = "R2", scale = 100, digits = 2)

lpm_table$table

write_csv(lpm_table$table, "figures_and_tables/table_5_regression_lpm.csv")
write_csv(lpm_table$coefficients, "figures_and_tables/table_5_regression_lpm_coefficients.csv")
write_csv(lpm_table$controls, "figures_and_tables/table_5_regression_lpm_controls.csv")
writeLines(
  c("Linear probability models. Models 1-4: officer status (junior, senior or general officer = 1). Models 5-6: senior or general officer against junior officers. Coefficients and region-clustered standard errors in percentage points. Jewish-classified names are in the models but not reported.", lpm_table$note),
  "figures_and_tables/table_5_regression_lpm_note.txt"
)

#####################################################
## Proportional odds checks for the ordered models
#####################################################

# The ordered models assume that a variable shifts every step of the rank ladder by the
# same amount. Two checks, for the NESE score (Model 1) and the groups (Models 3 and 4):
# 1. Likelihood ratio test (Brant-type) of the ordered model against one in which the
#    variable may differ at each step (nominal effects in ordinal::clm). Senior and
#    general officers are merged: with 18 general officers the model with step-specific
#    effects does not converge.
# 2. Binary logits at each cut-point, with the same controls and region fixed effects.

proportional_odds_test <- function(lpm, variable, model_name) {
  fixest::fixest_data(lpm, sample = "estimation") |>
    filter(!is.na(rank_group_f)) |>
    mutate(rank_group_5 = factor(fct_collapse(rank_group_f, `Senior or general officers` = c("Senior officers", "General officers")), ordered = TRUE)) |>
    group_by(region) |>
    filter(n_distinct(rank_group_5) > 1) |>
    ungroup() |>
    droplevels() -> test_data

  controls <- "force_type + age_group2 + millionaires + region"
  proportional <- ordinal::clm(as.formula(paste("rank_group_5 ~", variable, "+", controls)), data = test_data)
  step_specific <- ordinal::clm(as.formula(paste("rank_group_5 ~", controls)), nominal = as.formula(paste("~", variable)), data = test_data)
  test <- anova(proportional, step_specific)

  tibble(
    model = model_name,
    variable = variable,
    n = nobs(proportional),
    lr = test$LR.stat[2],
    df = test$df[2],
    p = test$`Pr(>Chisq)`[2],
    converged = proportional$convergence$code == 0 & step_specific$convergence$code == 0
  )
}

bind_rows(
  proportional_odds_test(lpm_models[["Model 1"]], "nese_bessudnov", "Model 1"),
  proportional_odds_test(lpm_models[["Model 3"]], "ethnic_group", "Model 3"),
  proportional_odds_test(lpm_models[["Model 4"]], "ethnic_group", "Model 4")
) -> proportional_odds_tests

proportional_odds_tests

write_csv(proportional_odds_tests, "figures_and_tables/table_ordered_proportional_odds_tests.csv")

cutpoint_logits <- function(lpm, variable, sample) {
  data <- fixest::fixest_data(lpm, sample = "estimation") |> filter(!is.na(rank_group_f))
  map(c("Sergeants", "Warrant officers", "Junior officers", "Senior officers"), function(cut) {
    data |>
      mutate(above = as.integer(as.integer(rank_group_f) >= match(cut, levels(rank_group_f)))) -> cut_data
    model <- fixest::feglm(
      as.formula(paste("above ~", variable, "+ force_type + age_group2 + millionaires | region")),
      data = cut_data, family = binomial, cluster = ~region
    )
    fixest::coeftable(model) |>
      as_tibble(rownames = "term") |>
      filter(str_starts(term, variable)) |>
      transmute(sample = sample, cut = paste(cut, "or above"), term, estimate = Estimate, se = `Std. Error`, p = `Pr(>|z|)`, n = nobs(model))
  }) |>
    list_rbind()
}

bind_rows(
  cutpoint_logits(lpm_models[["Model 1"]], "nese_bessudnov", "All force types"),
  cutpoint_logits(lpm_models[["Model 3"]], "ethnic_group", "All force types"),
  cutpoint_logits(lpm_models[["Model 4"]], "ethnic_group", "Army, Navy and Other")
) -> cutpoint_results

write_csv(cutpoint_results, "figures_and_tables/table_ordered_cutpoint_logits.csv")

#####################################################
## Figure 3: group differences among officers, senior vs junior officers
#####################################################

# Groups shown in the figure. The smaller groups are in the models but not plotted.
group_names <- c(
  "BelRusUkr" = "Eastern Slavic",
  "BashTat" = "Tatar or Bashkir",
  "CheDagIng" = "Chechen, Ingush, Dagestani",
  "KabAdKarBalOs" = "Kabardin, Adyghe, Karachay, Balkar, Ossetian",
  "KazKyr" = "Kazakh, Kyrgyz",
  "TajUzb" = "Tajik, Uzbek",
  "Siberian" = "Indigenous Siberian (Buryat, Tuvan, Yakut)"
)

# Each group's coefficient minus the coefficient of a reference group from the same model,
# in percentage points, with 95% intervals from the region-clustered covariance (t with
# region-cluster df). Eastern Slavic names are the model's own reference, with coefficient 0
# and no variance.
reference_contrasts <- function(model, reference, sample) {
  b <- c("ethnic_groupBelRusUkr" = 0, coef(model))
  v <- rbind(0, cbind(0, vcov(model)))
  rownames(v)[1] <- "ethnic_groupBelRusUkr"
  colnames(v)[1] <- "ethnic_groupBelRusUkr"
  critical <- qt(0.975, fixest::degrees_freedom(model, type = "t"))
  reference_term <- paste0("ethnic_group", reference)
  groups <- paste0("ethnic_group", setdiff(names(group_names), reference))

  tibble(
    group = str_remove(groups, "ethnic_group"),
    estimate = b[groups] - b[[reference_term]],
    se = sqrt(diag(v)[groups] + v[reference_term, reference_term] - 2 * v[groups, reference_term])
  ) |>
    transmute(
      group,
      # Intervals before rescaling the estimate: transmute works column by column
      conf_low = 100 * (estimate - critical * se),
      conf_high = 100 * (estimate + critical * se),
      estimate = 100 * estimate,
      sample = sample,
      reference = paste("Against", group_names[[reference]], "names")
    )
}

bind_rows(
  reference_contrasts(lpm_senior, "BelRusUkr", "All force types"),
  reference_contrasts(lpm_senior_army_navy_other, "BelRusUkr", "Army, Navy and Other"),
  reference_contrasts(lpm_senior, "BashTat", "All force types"),
  reference_contrasts(lpm_senior_army_navy_other, "BashTat", "Army, Navy and Other")
) -> senior_differences

# Rows ordered by the number of records, the largest group on top
model_sample |>
  count(group = as.character(ethnic_group)) |>
  filter(group %in% names(group_names)) |>
  arrange(n) |>
  pull(group) -> senior_group_order

senior_differences |>
  mutate(group_name = factor(group_names[group], levels = group_names[senior_group_order])) |>
  ggplot(aes(x = estimate, y = group_name, color = sample)) +
  # The reference group of each panel
  geom_vline(xintercept = 0, color = "black", linewidth = 0.3) +
  geom_pointrange(
    aes(xmin = conf_low, xmax = conf_high),
    position = position_dodge(width = 0.6, orientation = "y"),
    size = 0.25, linewidth = 0.4
  ) +
  scale_color_manual(values = c("All force types" = "black", "Army, Navy and Other" = "grey60"), name = NULL) +
  facet_wrap(vars(reference), ncol = 2) +
  labs(
    x = "Difference from the reference group, percentage points (95% CI)",
    y = NULL
  ) +
  theme_bw() +
  theme(
    text = element_text(family = "Arial Narrow"),
    axis.text.y = element_text(size = 10),
    legend.position = "top",
    strip.background = element_blank(),
    strip.text = element_text(size = 11),
    panel.grid.minor = element_blank()
  )

ggsave("figures_and_tables/figure_3_group_differences_senior.pdf", width = 10, height = 4.5, device = cairo_pdf)
ggsave("figures_and_tables/figure_3_group_differences_senior.png", width = 10, height = 4.5, dpi = 300, bg = "white")
