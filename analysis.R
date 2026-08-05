library(tidyverse)
library(sf)
library(classInt)
library(ggrepel)
library(ggforce)
library(ggspatial)
library(cowplot)


# Read in the processed csv file: 
# Update placeholder with the actual timestamp that was used in the
# filename when saving the processed data frame in process_data.R

placeholder <- "2026-08-04"

mz_natl_ranks_ethn_type <- paste0("processed_data/mediazona_cases_processed_", placeholder, ".csv") |> read_csv() |> 
  mutate(
    # Make depvar ordered, and a factor
    rank_large_f = as_factor(rank_large_f),
    # Move BelRusUkr in the beginning, so that it's base category
    agr_ethnos = fct_relevel(agr_ethnos, "BelRusUkr")
  )


                    #################
                    # F I G U R E S #
                    #################


#####################################################
# Figure 2: shows the geographic distribution of KIAs
#####################################################

mil_infrastructure <- st_read("ancillary_data/shapefiles/RU_mun_centroids_w_counts.shp") |>
  filter(NUMPOINTS > 0)

reg_lookup_tab <- read_csv("ancillary_data/bbc_mediazona_geography.csv")

breaks_points <- classIntervals(mil_infrastructure$NUMPOINTS, n = 5, style = "jenks")

breaks_points$brks <- c(1, 2, 5, 10, 20, 70)

mil_infrastructure$size_category <- cut(
  mil_infrastructure$NUMPOINTS,
  breaks = breaks_points$brks,
  labels = c("1", "2-5", "6-10", "11-20", ">20"),
  include.lowest = TRUE
)

mil_infrastructure$size_category <- factor(
  mil_infrastructure$size_category,
  levels = c("1", "2-5", "6-10", "11-20", ">20"),
  ordered = TRUE
)

mil_infrastructure_main <- mil_infrastructure |>
  filter(!NAME_1 %in% c("Moscow City", "Moskva"))

size_values <- c(
  "1" = 0.5,
  "2-5" = 1,
  "6-10" = 2,
  "11-20" = 4,
  ">20" = 5
)

#####################################################

mz_natl_ranks_ethn_type |>
  count(region) |>
  mutate(proportion = n/sum(n, na.rm = T)) -> casualty_by_region

russia_outline <- st_read("ancillary_data/shapefiles/RU_polar_epsg_3576.shp") |> 
  left_join(
    reg_lookup_tab, by = "ID_1"
  ) |> 
  left_join(
    casualty_by_region, by = c("RU_NAME" = "region")
  ) |> 
  mutate(
    n = case_when(
      RU_NAME == "Ненецкий автономный округ" ~ 0,
      T ~ n
    ),
    proportion = case_when(
      RU_NAME == "Ненецкий автономный округ" ~ 0,
      T ~ proportion
    )
  ) |> 
  mutate(
    centroid = st_centroid(geometry),
    x = st_coordinates(centroid)[, 1],
    y = st_coordinates(centroid)[, 2]
  )

russia_fed_district_outline <- st_read("ancillary_data/shapefiles/RU_fed_distr_epsg_3576.shp") |> 
  mutate(
    centroid = st_centroid(geometry),
    x = st_coordinates(centroid)[, 1],
    y = st_coordinates(centroid)[, 2]
  )

breaks <- classIntervals(russia_outline$proportion, n = 5, style = "jenks")

breaks$brks <- c(0.001, 0.01, 0.02, 0.03, 0.04, 0.05)

russia_outline$share_category <- cut(
  russia_outline$proportion,
  breaks = breaks$brks,
  labels = c("<= 0.1%", "(0.1% - 1%]", "(1% - 2]%", "(2% - 3]%", "> 3%"),
  include.lowest = TRUE
)

russia_outline$share_category[is.na(russia_outline$share_category)] <- "<= 0.1%"

### Build main and inset maps

ggplot(data = russia_outline) +
geom_sf(aes(fill = share_category), color = "#383535", linewidth = 0.2) +
  geom_sf(data = russia_fed_district_outline, fill = NA,
          color = "black", linewidth = 0.2) +
  geom_sf(
    data = mil_infrastructure_main,
    aes(size = size_category),
    shape = 21, fill = "#7d8b8f", alpha = 0.35,
    stroke = 0.1
  ) +
  geom_text_repel(
    data = russia_fed_district_outline,
    aes(x = x, y = y, label = toupper(NAME)),
    family = "Arial Narrow",
    size = 5,
    color = "black",
    box.padding = 0.5,
    point.padding = 0.5,
    bg.color = "white",
    bg.r = 0.15,
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c("#d3d3d3", "#a9a9a9", "#808080", "#5c5b5b", "#4d4d4d"),
    name = "Share within the dataset",
    guide = guide_legend(
      override.aes = list(size = 2, shape = 15, stroke = 0.1)
    )
  ) +
labs(
    caption = "Crimea and Sevastopol are internationally recognized as part of Ukraine. Russia illegally occupied and annexed these territories in 2014.\nMilitary infrastructure in Moscow and the Moscow Oblast are displayed only on the inset map"
  ) +
  scale_size_manual(
    values = size_values,
    drop = FALSE,
    name = "Aggregate number of military infrastructure\nper municipal division",
    guide = guide_legend(
      override.aes = list(shape = 21, fill = "#7d8b8f", alpha = 0.35, stroke = 0.1)
    )
  ) +
  theme_minimal() +
  theme(
    text = element_text(family = "Arial Narrow"),
    plot.title = element_text(size = 16, face = "bold", hjust = 1),
    plot.subtitle = element_text(size = 10),
    plot.caption = element_text(size = 12, hjust = 0.8, face = "italic"),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 10),
    legend.position = c("top"),
    legend.direction = "horizontal",
    legend.box = "vertical",
    legend.box.just = "left",
    legend.spacing.y = unit(0.05, "cm"),
    legend.byrow = TRUE,
    legend.key.size = unit(0.6, "cm"),
    legend.key.width = unit(0.6, "cm"),
    legend.key.height = unit(0.1, "cm"),
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank()
  ) -> figure_1_main

## Rotate inset layers

rotate_sf <- function(sf_object, angle) {
  radians <- angle * pi / 180
  rotation_matrix <- matrix(
    c(cos(radians), sin(radians), -sin(radians), cos(radians)),
    nrow = 2, ncol = 2
  )
  st_geometry(sf_object) <- st_geometry(sf_object) * rotation_matrix
  return(sf_object)
}

rotated_map <- rotate_sf(russia_outline, angle = -69)

mil_infrastructure_rotated <- rotate_sf(mil_infrastructure, angle = -69)

rotated_map_fd <- rotate_sf(russia_fed_district_outline, angle = -69) |> 
  mutate(
    centroid = st_centroid(geometry),
    x = st_coordinates(centroid)[, 1],
    y = st_coordinates(centroid)[, 2],
    y = case_when(
      NAME == "Central" ~ -3697507.0,
      T ~ y
    )
  ) |> 
  mutate(
    NAME = case_when(
      NAME %in% c("Far East", "Siberia") ~ NA_character_,
      T  ~ as.character(NAME)
    )
  )

figure_1_inset <- ggplot(data = rotated_map) +
  geom_sf(aes(fill = share_category), color = "#383535", linewidth = 0.2)+
  geom_sf(
    data = mil_infrastructure_rotated,
    aes(size = size_category),
    shape = 21, fill = "#7d8b8f", alpha = 0.35, stroke = 0.1
  ) +
  geom_sf(data = rotated_map_fd, fill = NA, color = "black", linewidth = 0.2) +
  scale_fill_manual(
    values = c("#d3d3d3", "#a9a9a9", "#808080", "#5c5b5b", "#4d4d4d"),
    name = "Share within the dataset (natural breaks)"
  )+
  scale_size_manual(values = size_values, drop = FALSE) +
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
    x = -0,
    y = -4400000,
    label = "European Russia and\nthe North Caucasus",
    family = "Arial Narrow",
    size = 4.5,
    color = "black",
    fontface = "bold",
    hjust = 0.5,
    vjust = 0.5
  ) +
  theme_void() +
  theme(
    legend.position = "none",
    text = element_text(family = "Arial Narrow"),
    plot.background = element_rect(fill = "white", color = "black", linewidth = 1)
  ) 

# figure_1_inset

# Combine maps

figure_1 <- ggdraw() +
  draw_plot(figure_1_main, x = 0.1, y = 0, width = 0.97, height = 0.97) +
  draw_plot(figure_1_inset, x = 0.01, y = 0.55, width = 0.3, height = 0.5)

figure_1

ggsave("figures_and_tables/figure_2.pdf", dpi = 300, width = 7015, height = 4960, units = "px", device = cairo_pdf)

#################################################################
# Figure 3: Shows the distribution of KIA by rank and force type
#################################################################

mz_natl_ranks_ethn_type |> 
  filter(force_type != "No data") |> 
  count(force_type, name = "count_to_sort") |> 
  arrange(desc(count_to_sort)) -> force_type_counts_sort

mz_natl_ranks_ethn_type |> count(rank_large_f, force_type) |> 
  filter(force_type != "No data", !is.na(rank_large_f)) |>
  group_by(force_type) |>
  left_join(
    force_type_counts_sort, by = "force_type"
  ) |>
  mutate(
    prop = n/sum(n),
    force_type = factor(force_type, levels = force_type_counts_sort$force_type),
    force_type = fct_rev(force_type),
    rank_large_f = fct_rev(rank_large_f),
    prop_label = if_else(prop < 0.01, "", scales::percent(prop, accuracy = 1, suffix = ""))
  ) |>
  ggplot(aes(force_type, prop, fill = rank_large_f)) +
  geom_col(position = "stack") +
  geom_text(
    aes(label = prop_label),
    position = position_stack(vjust = 0.5),
    family = "Arial Narrow", size = 3,
    color = "black",
    show.legend = FALSE,
    na.rm = TRUE
  ) +
  scale_fill_manual(
    # use texture fill of colors to differentiate ranks
    values = c(
      "Enlisted" = "#d3d3d3",
      "Sergeants" = "#a9a9a9",
      "Junior officers" = "#808080",
      "Senior officers" = "#5c5b5b",
      "General officers" = "#4d4d4d"
    ),
    name = "Rank group"
  ) + 
  coord_flip() +
  theme_bw() +
  # reverse legend order to match stack order
  guides(fill = guide_legend(reverse = TRUE)) +
  theme(
    legend.position = "top",
    legend.title = element_blank(),
    legend.text = element_text(family = "Arial Narrow", size = 10),
    axis.text.y = element_text(family = "Arial Narrow", size = 11),
    axis.title = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.x = element_blank(),
    strip.text = element_text(family = "Arial Narrow", size = 14),
    strip.placement = "outside",
    strip.background = element_blank()
  )

ggsave("figures_and_tables/figure_3.pdf", width = 8.5, height = 3, dpi = 600, device = cairo_pdf)


########################################################################################
# Figure 4: distribution of ranks in KIA by ethnic group (uses the Bessudnov classifier)
########################################################################################

mz_natl_ranks_ethn_type |>
mutate(
  prob_95pct = case_when(
    ethn_non_e_slavs >= 0.95 ~ 1,
    is.na(ethn_non_e_slavs) ~ 0,
    T ~ 2
  ),
  prob_95pct = factor(prob_95pct, levels = c(0, 1, 2), labels = c("Not classified", "Eastern Slav", "National minority")),
  ethnos_group = case_when(
    agr_ethnos == "BelRusUkr" ~ "Eastern Slavs",
    T ~ "Others (Ethnic Soldiers)"
  )
) |> 
filter(!is.na(rank_large_f)) |>
group_by(rank_large_f, ethnos_group) |>
count() |> 
ungroup() |> 
pivot_wider(names_from = rank_large_f, values_from = n) |> 
mutate(
  total = rowSums(
    across(
      c(`Enlisted`, `Sergeants`, `Junior officers`, `Senior officers`, `General officers`), ~ .),
    na.rm = TRUE
  )
) |> 
arrange(desc(total)) |>
mutate(
) |> 
group_by(
  ethnos_group
) |> 
summarize(
  `Enlisted` = sum(`Enlisted`, na.rm = TRUE),
  `Sergeants` = sum(`Sergeants`, na.rm = TRUE),
  `Junior officers` = sum(`Junior officers`, na.rm = TRUE),
  `Senior officers` = sum(`Senior officers`, na.rm = TRUE),
  `General officers` = sum(`General officers`, na.rm = TRUE),
) |> 
pivot_longer(
  cols = -ethnos_group,
  names_to = "rank",
  values_to = "count"
) |> 
mutate(
  rank = fct_relevel(rank, c("Enlisted", "Sergeants", "Junior officers", "Senior officers", "General officers"))
)-> figure_3_data

figure_3_data |> 
  group_by(
    ethnos_group
  ) |> 
  mutate(
    prop = count/sum(count)
  )

move_left_ranks <- c("General officers", "Senior officers", "Junior officers", "Sergeants")

plot_df <- figure_3_data %>%
  group_by(ethnos_group) %>%
  mutate(
    prop  = count / sum(count),
    pop_pos = prop * 0.5,
    pop_neg = prop * -0.5,
    count_label = count
  ) %>%
  ungroup()

# Label positions (bars stay fixed; only labels move)
label_df <- plot_df %>%
  mutate(
    # default label position at center line
    label_y = 0,
    label_color = "white",
    # move selected ranks to left
    label_y = if_else(rank %in% move_left_ranks, pop_neg - 0.1, label_y),
    label_color = if_else(rank %in% move_left_ranks, "black", label_color),

    # leader line start/end (only for moved labels)
    seg_x = rank,
    seg_y = 0,
    seg_yend = if_else(rank %in% move_left_ranks, label_y, NA_real_)
  )

ggplot(plot_df) +
  geom_col(aes(rank, pop_pos), fill = "#5c5b5b") +
  geom_col(aes(rank, pop_neg), fill = "#5c5b5b") +
  # count labels (use precomputed y and color)
  geom_text(
    data = label_df,
    aes(x = rank, y = label_y, label = scales::comma(count_label), color = label_color),
    position = position_dodge(width = -1),
    family = "Arial Narrow", size = 3,
    show.legend = FALSE,
    na.rm = TRUE
  ) +
  scale_color_identity() +
  facet_wrap(~ethnos_group) +
  coord_flip() +
  labs(caption = "Using Bessudnov classifier") +
  theme_bw() +
  theme(
    legend.position = "none",
    plot.caption = element_text(family = "Arial Narrow", size = 7),
    axis.text.y = element_text(family = "Arial Narrow", size = 11),
    axis.title = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.x = element_blank(),
    strip.text = element_text(family = "Arial Narrow", size = 14),
    strip.placement = "outside",
    strip.background = element_blank()
  )

ggsave("figures_and_tables/figure_4.pdf", width = 8.5, height = 3, dpi = 600, device = cairo_pdf)

################
# Descriptives #
################

mz_natl_ranks_ethn_type |> 
  count(age_group) |> 
  mutate(
    prop = n/sum(n)
  ) |> 
  write.csv(row.names = F)

mz_natl_ranks_ethn_type |>   mutate(
    birth_date = lubridate::dmy(birth)
  ) |> 
  count(birth_date) |> 
  arrange(desc(birth_date))

mz_natl_ranks_ethn_type |> 
  mutate(
    death_date = lubridate::dmy(death)
  ) |> 
  count(death_date) |> 
  arrange(desc(death_date))

mz_natl_ranks_ethn_type |> 
  count(rank_large_f) |> 
  mutate(
    prop = n/sum(n)
  ) |> 
write.csv(row.names = F)

mz_natl_ranks_ethn_type |> 
  count(force_type) |> 
  mutate(
    prop = n/sum(n)
  ) |> 
write.csv(row.names = F)

mz_natl_ranks_ethn_type |>
  filter(force_type != "No data") |>
  count(force_type) |> 
  mutate(
    prop = n/sum(n)
  ) |>
write.csv(row.names = F)

mz_natl_ranks_ethn_type |> 
  count(federal_district) |>
  mutate(proportion = n/sum(n, na.rm = T)) |> 
  write.csv(row.names = F)

mz_natl_ranks_ethn_type |> 
count(region) |> 
mutate(
  prop = n/sum(n)
) |> 
write.csv(row.names = F)

mz_natl_ranks_ethn_type |> 
count(agr_ethnos) |> 
mutate(
  prop = n/sum(n)
) |> 
write.csv(row.names = F)


############
## Models ##
############

# Note on modeling: you'll need packages `ordinal`, `MASS`, `modelsummary`, and `marginaleffects` installed to run the models below.
# Running these models takes considerable amount of time. For replication purpoises,
# we have saved model objects in folder "Model" and build tables according to those

null_model_fe <- ordinal::clmm(rank_large_f ~  1 + (1|region), data = mz_natl_ranks_ethn_type |> filter(!is.na(rank_large_f)))
summary(null_model_fe)
write_rds(null_model_fe, "models/model_0.rds")

model_1 <- MASS::polr(rank_large_f~force_type + ethn_non_e_slavs + sex, data = mz_natl_ranks_ethn_type, Hess = TRUE)
summary(model_1)
write_rds(model_1, "models/model_1.rds")

model_2 <- ordinal::clmm(rank_large_f~force_type + ethn_non_e_slavs + sex + (1|region), data = mz_natl_ranks_ethn_type |> filter(!is.na(rank_large_f)))
summary(model_2)
write_rds(model_2, "models/model_2.rds")
modelsummary::modelsummary(model_2, statistic = "statistic", ci_method="wald", fmt = "%.2f", stars = c(`***` = 0.001, `**` = 0.01, `*` = 0.05, `.` = 0.1), filename = "tables/mod_2.md")

model_3 <- MASS::polr(rank_large_f~force_type + nese_bessudnov + sex, data = mz_natl_ranks_ethn_type, Hess = TRUE)
summary(model_3)
write_rds(model_3, "models/model_3.rds")

model_4 <- ordinal::clmm(rank_large_f~force_type + nese_bessudnov + sex + (1|region), data = mz_natl_ranks_ethn_type)
summary(model_4)
write_rds(model_4, "models/model_4.rds")

model_5 <- MASS::polr(rank_large_f~force_type + age_group2*ethn_non_e_slavs + sex + quintile + millionaires + ethn_category + national_republics, data = mz_natl_ranks_ethn_type, Hess = TRUE)
summary(model_5)
write_rds(model_5, "models/model_5.rds")

model_6 <- MASS::polr(rank_large_f~force_type + age_group2*nese_bessudnov + sex + quintile + millionaires + ethn_category + national_republics + age_group2, data = mz_natl_ranks_ethn_type, Hess = TRUE)
summary(model_6)
write_rds(model_6, "models/model_6.rds")

model_7 <- MASS::polr(
  rank_large_f ~ force_type + agr_ethnos + ethn_category + quintile + 
    millionaires + national_republics + age_group2,
  data = mz_natl_ranks_ethn_type, Hess = TRUE
)

write_rds(model_7, "models/model_7.rds")

modelsummary::modelsummary(model_7, statistic = "statistic", ci_method="wald", fmt = "%.2f")

model_8 <- MASS::polr(
  rank_large_f ~ force_type + agr_ethnos + ethn_category + quintile + 
    millionaires + national_republics + age_group2,
  data = mz_natl_ranks_ethn_type |> filter(force_type %in% c("Army", "Navy", "Other")), Hess = TRUE
)

summary(model_8)

modelsummary::modelsummary(model_8, statistic = "statistic", ci_method="wald", fmt = "%.2f")

write_rds(model_8, "models/model_8.rds")

## Model 9 for observations that were present in the leak referenced in the PSA article
## We withold data due to privacy concerns, but the code is present for transparency

model_9 <- MASS::polr(
  rank_large_f ~ force_type + agr_ethnos + ethn_category + quintile + 
    millionaires + national_republics + age_group2,
  data = present_in_leak, Hess = TRUE
)

summary(model_9)

modelsummary::modelsummary(model_8, statistic = "statistic", ci_method="wald", fmt = "%.2f")

write_rds(model_9, "models/model_9.rds")



                    ###############
                    # T A B L E S #
                    ###############

################################################
## Table 1: Distribution of missing variables ##
################################################

total_number_of_records <- nrow(mz_natl_ranks_ethn_type)

missing_in_rank <- paste0(
  mz_natl_ranks_ethn_type |> filter(is.na(rank_large_f)) |> nrow(), " (", round((mz_natl_ranks_ethn_type |> filter(is.na(rank_large_f)) |> nrow())/total_number_of_records*100, 2), "%)"
)

missing_in_type_forces <- paste0(  
  mz_natl_ranks_ethn_type |> filter(force_type == "No data") |> nrow(), " (", round((mz_natl_ranks_ethn_type |> filter(force_type == "No data") |> nrow())/total_number_of_records*100, 2), "%)"
)

missing_in_region <- paste0(
  mz_natl_ranks_ethn_type |> filter(
    federal_district == "Unknown"
  ) |> nrow(), " (", round((mz_natl_ranks_ethn_type |> filter(
    federal_district == "Unknown"
  ) |> nrow())/total_number_of_records*100, 2), "%)"
)

missing_in_dob <- paste0(
  mz_natl_ranks_ethn_type |>
    filter(age_group == "Missing") |> nrow(),
  " (", round((mz_natl_ranks_ethn_type |>
    filter(age_group == "Missing") |> nrow())/total_number_of_records*100, 2), "%)"
)

table_1 <- tibble(
  "Description" = c(
    "Total number of records",
    "Missing in rank",
    "Missing in type of forces",
    "Missing in region",
    "Missing in date of birth"
  ),
  "Count (Percentage)" = c(
    total_number_of_records,
    missing_in_rank,
    missing_in_type_forces,
    missing_in_region,
    missing_in_dob
  )
)

table_1

write_csv(table_1, "figures_and_tables/table_1.csv")

#######################################################
## Table 2: Distribution of KIAs by federal district ##
#######################################################

mz_natl_ranks_ethn_type |>
  mutate(
    federal_district = case_when(
      federal_district %in% c("Abroad", "DNR/LNR", "Foreigners", "Unknown") ~ "Other",
      T ~ federal_district
    )
  ) |> 
  count(federal_district) |> 
  arrange(
    desc(n)
  ) |> 
  mutate(
    total_proportion_wout_other = round(
      (n/sum(n[!federal_district %in% c("Other")], na.rm = T))*100, 1
    )
  ) |> 
  mutate(
    pop_proportions = c(
      19.6, 28.2, 11.1, 5.2, 8.2, 11.4, 9.8, 6.5, NA
    )
  ) -> table_2

table_2

write_csv(table_2, "figures_and_tables/table_2.csv")

############################################
## Table 3: Summary of regression results ##
############################################

model_0 <- read_rds("models/model_0.rds")
model_1 <- read_rds("models/model_1.rds")
model_2 <- read_rds("models/model_2.rds")
model_3 <- read_rds("models/model_3.rds")
model_4 <- read_rds("models/model_4.rds")
model_5 <- read_rds("models/model_5.rds")
model_6 <- read_rds("models/model_6.rds")
model_7 <- read_rds("models/model_7.rds")
model_8 <- read_rds("models/model_8.rds")
model_9 <- read_rds("models/model_9.rds")

labels <- c(
  "NESE (Memorial)", "NESE (B et al)", "Gender controls", "Branch/Force type controls", "Region FEs", "Region’s ethnic demography controls", "Region’s socio-economic status", "Large city controls", "National republic controls", "Age controls", "NESE × Age, 30-39", "NESE × Age, 40+", "Tatar or Bashkir", "Jews", "Chechen, Ingush, Daghestani", "Tajik, Uzbek", "Buryat", "Tuvan", "Yakut", "McFadden pseudo R^2", "AIC", "N"
)

model_1_info <- c(
  paste0(round(model_1$coefficients["ethn_non_e_slavs"], 2), "~"),
  "",
  "Y",
  "Y",
  "N", rep("", 14),
  round(pscl::pR2(model_1), 2)[5] |> as.numeric(),
  stats::AIC(model_1),
  nobs(model_1)
)

model_2_info <- c(
  paste0(round(model_2$coefficients["ethn_non_e_slavs"], 2), "~"),
  "",
  "Y",
  "Y",
  "Y", rep("", 14),
  1-(logLik(model_2)/logLik(model_0)),
  stats::AIC(model_2),
  nobs(model_2)
)

model_3_info <- c(
  "",
  paste0(round(model_3$coefficients["nese_bessudnov"], 2), "~"),
  "Y",
  "Y",
  "N", rep("", 14),
  round(pscl::pR2(model_3), 2)[5] |> as.numeric(),
  stats::AIC(model_3),
  nobs(model_3)
)

model_4_info <- c(
  "",
  paste0(round(model_4$coefficients["nese_bessudnov"], 2), "~"),
  "Y",
  "Y",
  "Y", rep("", 14),
  1 - (logLik(model_4)/logLik(model_0)),
  stats::AIC(model_4),
  nobs(model_4)
)

model_5_info <- c(
  paste0(round(model_5$coefficients["ethn_non_e_slavs"], 2), "~"),
  "",
  "Y",
  "Y",
  "N",
  "Y, neg. sig.",
  round(model_5$coefficients["quintile"], 3),
  round(model_5$coefficients["millionaires"], 3),
  round(model_5$coefficients["national_republics"], 3),
  "",
  round(model_5$coefficients["age_group230-39:ethn_non_e_slavs"], 3),
  round(model_5$coefficients["age_group240+:ethn_non_e_slavs"], 3),
  rep("", 7),
  1 - (logLik(model_5)/logLik(model_0)),
  stats::AIC(model_5),
  nobs(model_5)
)

model_6_info <- c(
  "",
  paste0(round(model_6$coefficients["nese_bessudnov"], 3), "~"),
  "Y",
  "Y",
  "N",
  "Y, neg. sig.",
  round(model_6$coefficients["quintile"], 3),
  round(model_6$coefficients["millionaires"], 3),
  round(model_6$coefficients["national_republics"], 3),
  "",
  round(model_6$coefficients["age_group230-39:nese_bessudnov"], 3),
  round(model_6$coefficients["age_group240+:nese_bessudnov"], 3),
  rep("", 7),
  1 - (logLik(model_6)/logLik(model_0)),
  stats::AIC(model_6),
  nobs(model_6)
)

model_7_info <- c(
  "", "",
  "Y", "Y", "N", "Y, neg. sig.",
  round(model_7$coefficients["quintile"], 3),
  round(model_7$coefficients["millionaires"], 3),
  round(model_7$coefficients["national_republics"], 3),
  "Y, sig.", "", "",
  paste0(round(model_7$coefficients["agr_ethnosBashTat"], 3), "~"),
  paste0(round(model_7$coefficients["agr_ethnosJewish"], 3), ""),
  paste0(round(model_7$coefficients["agr_ethnosCheDagIng"], 3), "~"),
  paste0(round(model_7$coefficients["agr_ethnosTajUzb"], 3), "~"),
  paste0(round(model_7$coefficients["agr_ethnosBuryat"], 3), "~"),
  paste0(round(model_7$coefficients["agr_ethnosTuvan"], 3), ""),
  paste0(round(model_7$coefficients["agr_ethnosYakut"], 3), ""),
  1 - (logLik(model_7)/logLik(model_0)),
  stats::AIC(model_7),
  nobs(model_7)
)

model_8_info <- c(
  "", "",
  "Y", "Y", "N", "Y, neg. sig.",
  round(model_8$coefficients["quintile"], 3),
  round(model_8$coefficients["millionaires"], 3),
  round(model_8$coefficients["national_republics"], 3),
  "Y, sig.", "", "",
  paste0(round(model_8$coefficients["agr_ethnosBashTat"], 3), "~"),
  paste0(round(model_8$coefficients["agr_ethnosJewish"], 3), ""),
  paste0(round(model_8$coefficients["agr_ethnosCheDagIng"], 3), "~"),
  paste0(round(model_8$coefficients["agr_ethnosTajUzb"], 3), "~"),
  paste0(round(model_8$coefficients["agr_ethnosBuryat"], 3), "~"),
  paste0(round(model_8$coefficients["agr_ethnosTuvan"], 3), ""),
  paste0(round(model_8$coefficients["agr_ethnosYakut"], 3), ""),
  1 - (logLik(model_8)/logLik(model_0)),
  stats::AIC(model_8),
  nobs(model_8)
)

model_9_info <- c(
  "", "",
  "Y", "Y", "N", "Y, neg. sig.",
  round(model_9$coefficients["quintile"], 3),
  round(model_9$coefficients["millionaires"], 3),
  round(model_9$coefficients["national_republics"], 3),
  "Y, sig.", "", "",
  paste0(round(model_9$coefficients["agr_ethnosBashTat"], 3), "~"),
  paste0(round(model_9$coefficients["agr_ethnosJewish"], 3), ""),
  paste0(round(model_9$coefficients["agr_ethnosCheDagIng"], 3), "~"),
  paste0(round(model_9$coefficients["agr_ethnosTajUzb"], 3), "~"),
  paste0(round(model_9$coefficients["agr_ethnosBuryat"], 3), "~"),
  paste0(round(model_9$coefficients["agr_ethnosTuvan"], 3), ""),
  "Not present",
  1 - (logLik(model_9)/logLik(model_0)),
  stats::AIC(model_9),
  nobs(model_9)
)

table_3 <- tibble(
  "Variable" = labels,
  "Model 1" = model_1_info,
  "Model 2" = model_2_info,
  "Model 3" = model_3_info,
  "Model 4" = model_4_info,
  "Model 5" = model_5_info,
  "Model 6" = model_6_info,
  "Model 7" = model_7_info,
  "Model 8" = model_8_info,
  "Model 9" = model_9_info
)

write_csv(table_3, "figures_and_tables/table_3.csv")
