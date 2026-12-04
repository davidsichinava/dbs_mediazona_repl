# Run from the repository root. This reads raw JSON cases that we pulled from the Mediazona website (please refer to the
# download_data.R file for details), classifier models and
# ancillary lookups. Outputs are classifier input/results and a dated processed CSV.
# To speed up the process, the JSON cache contains source names; keep that local alongside the raw data.

library(tidyverse)

# Source helper functions for age group classification, caching and rank/force type coding

source("helpers/age_groups.R")
source("helpers/rank_force_regex.R", encoding = "UTF-8")
source("helpers/read_cases.R")

# List files and read JSON files into a data frame

json_files <- list.files("raw_json/json_cases/", pattern = "\\.json$",
                         full.names = TRUE, ignore.case = TRUE)

# First run parses every file; later runs reuse unchanged batches. File paths,
# sizes and modification times invalidate the cache when the source changes.
# Delete processed_data/cache/json_cases to rebuild, or use cache_dir = NULL.
# Download synced source files locally before running; remote placeholders still
# incur download latency on the first read.

cases_df <- read_cases(json_files)
dir.create("processed_data", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)

# Split names and infer sex (1 = male, 2 = female) through patronymic heuristics;
# unmatched names currently default to male.

cases_df |>
  distinct() |> # Remove identical records that may have been duplicated in the source files
  separate(name, into = c("last_name", "first_name", "patronymic"), sep = " ", extra = "merge", remove = FALSE) |>
  mutate(
    across(
      first_name:patronymic, ~ str_squish(.x)
    ),
    sex = case_when(
    # Infer sex from patronymic names
      str_detect(patronymic, "ч$|Ч$|лы$|ЛЫ$|ли$|ЛИ$|лу$|ЛУ$") ~ 1,
      str_detect(patronymic, "а$|А$|зы$|ЗЫ$") ~ 2,
      str_detect(last_name, "ва$|вa-|на$|НА$|ВА$") ~ 2,
      str_detect(last_name, "в$|н$|Н$|В$") ~ 1,
      str_detect(first_name, "Раса|Гюльнара") ~ 2,
      TRUE ~ 1
    )
  ) -> mz_proc

mz_proc |>
  bind_cols(classify_age_groups(mz_proc$age)) -> mz_proc

# Subset first and last names so that it is ready for applying the Bessudnov et al.
# nationality classifier

mz_proc |>
  select(last_name, first_name) |>
  write_csv("processed_data/mz_lf.csv", na = "")

# Generate classifier results before joining them. Stop on failure instead of
# silently using CSVs left over from an earlier run. Requires the Windows Python
# launcher and the classifier's Python dependencies/models. 
classifier_python <- Sys.getenv("PYTHON_EXECUTABLE", unset = "py")
classifier_status <- system2(classifier_python, "predict_nationality_bsd.py")
if (classifier_status != 0L) stop("Nationality classifier failed; processing stopped.")

# Import the processed data frame back into R and add ancillary columns

read_csv("results/mz_lf_categorical.csv") |>distinct() -> bsd_natl_cats
read_csv("results/mz_lf_probs.csv") |>distinct() -> bsd_natl_probs

classifier_input_keys <- mz_proc |> distinct(first_name, last_name) |>
  filter(!is.na(first_name), !is.na(last_name), first_name != "", last_name != "")
for (lookup in list(bsd_natl_cats, bsd_natl_probs)) {
  if (nrow(anti_join(classifier_input_keys, lookup, by = c("first_name", "last_name"))) > 0) {
    stop("Classifier lookup keys do not match the UTF-8 source names; processing stopped.")
  }
}
if (!"BelRusUkr" %in% bsd_natl_cats$agr_ethnos) {
  stop("Classifier output has lost the expected baseline category; check input encoding and model runtime.")
}

# Memorial nationality data is already processed. Please refer to
# our 2025 paper for full details and a replicable pipeline

read_csv("results/last_names.csv") -> mem_natl

# Append predictions by name pair and Memorial data by surname. These lookups
# should contain one row per join key; distinct() above removes only identical
# rows, so conflicting predictions could still multiply casualty rows.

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


# Build lookup tables from unique source labels using the sourced coding rules.

ranks_coded <- generate_ranks(mz_proc_nationalities$rank)
force_types <- generate_force_types(mz_proc_nationalities$type)

# Add ancillary data on socio-demographic and economic conditions

census_econ_upd <- readxl::read_excel("ancillary_data/ancillary_data.xlsx", sheet = "census_econ_upd")
fed_okrug_lookup_tab <- readxl::read_excel("ancillary_data/ancillary_data.xlsx", sheet = "geography")

# Check morpekhs, VDV, vagner

mz_proc_nationalities |>
  filter(str_detect(type, "орпех")) |> nrow() -> morpekhs
print(morpekhs)

mz_proc_nationalities |>
  filter(str_detect(type, "ВДВ")) |> nrow() -> vdv
print(vdv)

mz_proc_nationalities |>
  filter(str_detect(type, "вагнер")) |> nrow() -> vagner
print(vagner)


mz_proc_nationalities |>
  left_join(
    ranks_coded |> select(rank, Coded, Coded_rank, rank_num, rank_branch, officer,
                          rank_missing_source, rank_coding_status), by = "rank"
  ) |>
  left_join(
    force_types, by = "type"
  ) |>
  left_join(
    census_econ_upd, by = "region"
  ) |>
mutate(
    rank_large_f = rank_large_factor(Coded_rank),
    rank_group_f = rank_group_factor(Coded_rank, rank_num),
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
    # Complement of the three East Slavic Memorial probabilities. Missing
    # classifier/lookup probabilities remain NA rather than becoming zero.
    ethn_non_e_slavs = 1-ethn_1-ethn_2-ethn_11,
    # Indicator for residence in the listed cities with populations over 1 million.
    millionaires = case_when(
      locationName %in% c(
        "Волгоград", "Воронеж", "Екатеринбург", "Казань", "Москва", "Нижний Новгород", "Новосибирск", "Омск", "Пермь", "Ростов-на-Дону", "Самара", "Санкт-Петербург", "Уфа", "Челябинск", "Красноярск", "Краснодар"
      ) ~ 1,
      TRUE ~ 0
    ),
    # Study-defined list includes national republics and autonomous territories.
    national_republics = case_when(
      region %in% c(
        "Ненецкий автономный округ", "Кабардино-Балкарская Республика",
        "Коми-Пермяцкий АО", "Ненецкий АО", "Республика Адыгея", "Республика Алтай", "Республика Башкортостан", "Республика Бурятия",
        "Республика Дагестан", "Республика Ингушетия", "Республика Кабардино-Балкария", "Республика Калмыкия", "Республика Карачаево-Черкесия",
        "Республика Карелия", "Республика Коми", "Республика Марий Эл", "Республика Мордовия", "Республика Саха (Якутия)",
         "Республика Северная Осетия-Алания", "Республика Татарстан", "Республика Тыва", "Республика Хакасия", "Республика Чувашия",
         "Удмуртская Республика", "Ханты-Мансийский автономный округ - Югра", "Чувашская Республика", "Чеченская Республика", "Чукотский автономный округ", "Ямало-Ненецкий автономный округ"
      ) ~ 1,
      TRUE ~ 0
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
      nese_bessudnov, ethn_non_e_slavs, rank_large_f, rank_group_f, officer,
      rank_missing_source, rank_coding_status, rank_num, rank_branch, force_type,
      quintile, millionaires, ethn_category, national_republics, region, federal_district
    )
  ) -> mz_natl_ranks_ethn_type_write

# Save the final processed data frame in two versions. Re-running on the same day
# overwrites both paths.
# 1. With names, for the matched-sample check in the data annex. Kept locally, not shared.
# 2. Without names, file names and source links: the file analysis.R and the annex read.

path_processed_data <- paste0("processed_data/mediazona_cases_processed_", Sys.Date(), ".csv")

mz_natl_ranks_ethn_type_write |>
  write_csv(str_replace(path_processed_data, ".csv$", "_with_names.csv"))

mz_natl_ranks_ethn_type_write |>
  select(-c(name, last_name, first_name, patronymic, file_name, source)) |>
  write_csv(path_processed_data)
