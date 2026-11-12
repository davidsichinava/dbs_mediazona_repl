# Ordered logit Models 0-10 of the submitted manuscript (Table 4 and reviewer comment 4).
# Kept for the record: the saved objects in models/model_0.rds ... model_10.rds come from
# this code and are reported in the data annex. analysis.R no longer runs it.
# Run after the data preparation in analysis.R. Model 9 needs `leaked_full`, the records
# matched to the leaked 2017 file, which we do not share for privacy reasons.

null_model_fe <- ordinal::clmm(rank_large_f ~  1 + (1|region), data = mz_natl_ranks_ethn_type |> filter(!is.na(rank_large_f)))
write_rds(null_model_fe, "models/model_0.rds")

model_1 <- MASS::polr(rank_large_f ~ force_type + ethn_non_e_slavs + sex, data = mz_natl_ranks_ethn_type, Hess = TRUE)
write_rds(model_1, "models/model_1.rds")

model_2 <- ordinal::clmm(rank_large_f ~ force_type + ethn_non_e_slavs + sex + (1|region), data = mz_natl_ranks_ethn_type |> filter(!is.na(rank_large_f)))
write_rds(model_2, "models/model_2.rds")

model_3 <- MASS::polr(rank_large_f ~ force_type + nese_bessudnov + sex, data = mz_natl_ranks_ethn_type, Hess = TRUE)
write_rds(model_3, "models/model_3.rds")

model_4 <- ordinal::clmm(rank_large_f ~ force_type + nese_bessudnov + sex + (1|region), data = mz_natl_ranks_ethn_type)
write_rds(model_4, "models/model_4.rds")

model_5 <- MASS::polr(rank_large_f ~ force_type + age_group2*ethn_non_e_slavs + sex + quintile + millionaires + ethn_category + national_republics, data = mz_natl_ranks_ethn_type, Hess = TRUE)
write_rds(model_5, "models/model_5.rds")

model_6 <- MASS::polr(rank_large_f ~ force_type + age_group2*nese_bessudnov + sex + quintile + millionaires + ethn_category + national_republics + age_group2, data = mz_natl_ranks_ethn_type, Hess = TRUE)
write_rds(model_6, "models/model_6.rds")

model_7 <- MASS::polr(
  rank_large_f ~ force_type + agr_ethnos + ethn_category + quintile +
    millionaires + national_republics + age_group2,
  data = mz_natl_ranks_ethn_type, Hess = TRUE
)
write_rds(model_7, "models/model_7.rds")

model_8 <- MASS::polr(
  rank_large_f ~ force_type + agr_ethnos + ethn_category + quintile +
    millionaires + national_republics + age_group2,
  data = mz_natl_ranks_ethn_type |> filter(force_type %in% c("Army", "Navy", "Other")), Hess = TRUE
)
write_rds(model_8, "models/model_8.rds")

model_9 <- MASS::polr(
  rank_large_f ~ force_type + agr_ethnos + ethn_category + quintile +
    millionaires + national_republics + age_group2,
  data = leaked_full, Hess = TRUE
)
write_rds(model_9, "models/model_9.rds")

# Model 10: Eastern Military District regions (reviewer comment 4)
eastern_military_district <- c(
  "Амурская область", "Республика Бурятия", "Чукотский автономный округ",
  "Еврейская автономная область", "Камчатский край", "Хабаровский край",
  "Магаданская область", "Приморский край", "Республика Саха (Якутия)",
  "Сахалинская область", "Забайкальский край"
)

model_10 <- MASS::polr(
  rank_large_f ~ force_type + agr_ethnos + ethn_category + quintile +
    millionaires + national_republics + age_group2,
  data = mz_natl_ranks_ethn_type |> filter(region %in% eastern_military_district), Hess = TRUE
)
write_rds(model_10, "models/model_10.rds")
