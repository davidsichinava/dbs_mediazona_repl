library(tidyverse)
library(jsonlite)

# List files and read JSON files into a data frame

json_files <- list.files("raw_json/json_cases/", full.names = TRUE)

# Note that this takes a fair bit of time to run, as it reads 
# in all the JSON files and flattens them into a single data frame.
# Disable if you have syncing services such as Dropbox or OneDrive, as they may interfere with the reading of files.

cases_df <- map_dfr(json_files, function(file) {
  json_data <- fromJSON(file, flatten = TRUE)
  if (length(json_data) == 0) return(NULL)
  json_data[sapply(json_data, is.null)] <- NA
  as_tibble(json_data) |>
    mutate(file_name = basename(file))
})

# Save the processed data frame to a CSV file

cases_df |> 
  separate(name, into = c("last_name", "first_name", "patronymic"), sep = " ", extra = "merge", remove = F) |> 
  mutate(
    across(
      first_name:patronymic, ~ str_trim(str_squish(.x))
    ),
    sex = case_when(
    # Infer sex from patronymic names
      str_detect(patronymic, "ч$|Ч$|лы$|ЛЫ$|ли$|ЛИ$|лу$|ЛУ$") == T ~ 1,
      str_detect(patronymic, "а$|А$|зы$|ЗЫ$") == T ~ 2,
      str_detect(last_name, "ва$|вa-|на$|НА$|ВА$") == T ~ 2,
      str_detect(last_name, "в$|н$|Н$|В$") == T ~ 1,
      str_detect(first_name, "Раса|Гюльнара") == T ~ 2,
      T ~ 1
    ),
    age_group = case_when(
      age == 0 ~ 98, # Missing
      age < 25 ~ 1, #  "<24",
      age >=25 & age < 30 ~ 2, # 
      age >= 30 & age < 35 ~ 3,
      age >= 35 & age < 40 ~ 4,
      age >=40 ~ 5,
      T ~ 98
    ),
    age_group2 = case_when(
      age == 0 ~ 98, # Missing
      age < 29 ~ 1, #  "<30",
      age >=30 & age < 40 ~ 2, # "30-39",
      age >= 40 ~ 3, # "40+",
    )
  ) -> mz_proc

# Subset first and last names so that it is ready for applying the Bessudnov et al.
# nationality classifier

mz_proc |> 
  select(last_name, first_name) |> 
  write.csv("processed_data/mz_lf.csv", row.names = F)

# Run the predict_nationality_bsd.py script in the terminal to generate nationality predictions using the Bessudnov et al. classifier, which will save the results in a CSV file.
# alternatively, you can run the script from R. Note that 

system("py predict_nationality_bsd.py")

# Import the processed data frame back into R and add ancillary columns

read_csv("results/mz_lf_categorical.csv") |>distinct() -> bsd_natl_cats
read_csv("results/mz_lf_probs.csv") |>distinct() -> bsd_natl_probs

# Memorial nationality data is alreay processed. Please refer to 
# our 2025 paper for full details and a replicable pipeline

read_csv("results/last_names.csv") -> mem_natl

# Append nationality predictions to the main data frame

mz_proc |> 
  left_join(
    bsd_natl_cats, by = c("first_name", "last_name")
  ) |> 
  left_join(
    bsd_natl_probs, by = c("first_name", "last_name")
  ) |>
  left_join(
    mem_natl, by = c("last_name" = "surname")
  ) -> mz_proc_nationalities


# Source helper functions for calculating force type and ranks

source("helpers/rank_force_regex.R")

ranks_coded <- generate_ranks(mz_proc_nationalities$rank)
force_types <- generate_force_types(mz_proc_nationalities$type)

# Add ancillary data on socio-demographic and economic conditions

census_econ_upd <- readxl::read_excel("ancillary_data/ancillary_data.xlsx", sheet = "census_econ_upd")
fed_okrug_lookup_tab <- readxl::read_excel("ancillary_data/ancillary_data.xlsx", sheet = "geography")

mz_proc_nationalities |> 
  left_join(
    ranks_coded |> select(rank, Coded, Coded_rank), by = "rank"
  ) |> 
  left_join(
    force_types, by = "type"
  ) |>
  left_join(
    census_econ_upd, by = "region"
  ) |>
mutate(
    rank_large_f = factor(
      Coded_rank, levels = c(0:4), labels = c("Enlisted", "Sergeants", "Junior officers", "Senior officers", "General officers")
    ),
    age_group = factor(age_group, levels = c(1, 2, 3, 4, 5, 98), labels = c(
      "<24", "25-29", "30-34", "35-40", "40+", "Missing"
    )),
    age_group2 = factor(age_group2, levels = c(1, 2, 3, 98), labels = c(
      "<30", "30-39", "40+", "Missing"
    )),
    force_type = case_when(
      type_edited == "Army" ~ 1,
      type_edited == "Navy" ~ 2,
      type_edited == "PMC" ~ 3,
      type_edited == "Incarcerated" ~ 4,
      type_edited == "Mobilized" ~ 5,
      type_edited == "Volunteers" ~ 6,
      type_edited == "Other" ~ 7,
      type_edited == "No data" ~ 98
    ),
    force_type = factor(force_type, levels = c(1, 2, 3, 4, 5, 6, 7, 98), labels = c(
      "Army", "Navy", "PMC", "Incarcerated", "Mobilized", "Volunteers", "Other", "No data"
    )),
    ethn_non_e_slavs = 1-ethn_1-ethn_2-ethn_11,
    # millionaires
    millionaires = case_when(
      locationName %in% c(
        "Волгоград", "Воронеж", "Екатеринбург", "Казань", "Москва", "Нижний Новгород", "Новосибирск", "Омск", "Пермь", "Ростов-на-Дону", "Самара", "Санкт-Петербург", "Уфа", "Челябинск", "Красноярск", "Краснодар"
      ) ~ 1,
      T ~ 0
    ),
    national_republics = case_when(
      region %in% c(
        "Ненецкий автономный округ", "Кабардино-Балкарская Республика",
        "Коми-Пермяцкий АО", "Ненецкий АО", "Республика Адыгея", "Республика Алтай", "Республика Башкортостан", "Республика Бурятия", 
        "Республика Дагестан", "Республика Ингушетия", "Республика Кабардино-Балкария", "Республика Калмыкия", "Республика Карачаево-Черкесия", 
        "Республика Карелия", "Республика Коми", "Республика Марий Эл", "Республика Мордовия", "Республика Саха (Якутия)",
         "Республика Северная Осетия-Алания", "Республика Татарстан", "Республика Тыва", "Республика Хакасия", "Республика Чувашия", 
         "Удмуртская Республика", "Ханты-Мансийский автономный округ - Югра", "Чувашская Республика", "Чеченская Республика", "Чукотский автономный округ", "Ямало-Ненецкий автономный округ"
      ) ~ 1,
      T ~ 0
    ),
    agr_ethnos = fct_relevel(agr_ethnos, "BelRusUkr", after = 0L),
    nese_bessudnov = 1-BelRusUkr_agr
  ) |>
  left_join(
    fed_okrug_lookup_tab, by = c("region" = "geography")
  ) -> mz_natl_ranks_ethn_type

# Clean up unnecessary variables

mz_natl_ranks_ethn_type |>  
  select(
    c(
      uid, name, last_name, first_name, patronymic, sex, age, birth, death,
      age_group, age_group2, source, file_name, ethnos, agr_ethnos,
      nese_bessudnov, ethn_non_e_slavs, rank_large_f, force_type,
      quintile, millionaires, ethn_category, national_republics, region, federal_district 
    )
  ) -> mz_natl_ranks_ethn_type_write

# Save the final processed data frame to a CSV file

path_processed_data <- paste0("processed_data/mediazona_cases_processed_", Sys.Date(), ".csv")

mz_natl_ranks_ethn_type_write |> 
  write_csv(path_processed_data)
