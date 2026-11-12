# Validate the regex rank coding with three LLM coders (reviewer comment 15).
# Run from the replication folder. Each distinct rank string is coded blind by
# Claude, GPT and Gemini with the same prompt (helpers/rank_llm_prompt.md).
#
# Requirements:
# - ellmer >= 0.5.0 (install.packages("ellmer"))
# - API keys in .Renviron: ANTHROPIC_API_KEY, OPENAI_API_KEY, GEMINI_API_KEY
# - The JSON cache built by process_data.R in processed_data/cache/json_cases/
#   (the processed CSV does not keep the raw rank text)
#
# Results for each coder are saved to results/rank_validation/. A coder whose
# file already exists is not re-run; delete the file to code again.

library(tidyverse)
library(ellmer)

stopifnot(packageVersion("ellmer") >= "0.5.0")

source("helpers/rank_force_regex.R", encoding = "UTF-8")

dir.create("results/rank_validation", showWarnings = FALSE, recursive = TRUE)

########################################
## Distinct rank strings to be coded ##
########################################

# Read the rank field from the JSON cache that process_data.R builds. Checking all
# 217,814 JSON files against the cache again takes minutes on Dropbox, so we skip it.
# Run process_data.R first if processed_data/cache/json_cases/ is empty or out of date.

cache_files <- list.files("processed_data/cache/json_cases", pattern = "\\.rds$", full.names = TRUE)
stopifnot(length(cache_files) > 0)

cache_files |>
  map(~ readRDS(.x)$data |> select(rank)) |>
  list_rbind() |>
  pull(rank) |>
  generate_ranks() |>
  filter(!rank_missing_source) -> ranks_to_code

cat("Distinct rank strings:", nrow(ranks_to_code), " records:", sum(ranks_to_code$n), "\n")

########################
## Prompt and schema ##
########################

system_prompt <- read_file("helpers/rank_llm_prompt.md")

rank_groups <- c(
  "Enlisted", "Sergeants", "Warrant officers", "Junior officers", "Senior officers",
  "General officers", "Officer, level unknown", "No rank stated", "Ambiguous"
)

type_rank <- type_object(
  input_echo = type_string("The input exactly as received"),
  rank_text = type_string("Coded rank in Russian, nominative case; empty if none", required = FALSE),
  rank_group = type_enum(values = rank_groups, description = "Rank group"),
  service = type_enum(
    values = c("Not stated", "Navy", "Cossack", "FSB / Rosgvardiya / MVD troops", "Special-service rank", "Other"),
    description = "Service implied by the text"
  ),
  status = type_enum(values = c("None stated", "Reserve", "Retired", "Posthumous"), description = "Rank status"),
  multiple_ranks = type_boolean("More than one rank in the text"),
  uncertain_marker = type_boolean("Question mark or hedging word present"),
  position_or_status_only = type_boolean("Only a position, specialty or status, no rank"),
  other_ranks = type_array(type_string(), "Ranks mentioned but not coded"),
  confidence = type_enum(values = c("high", "medium", "low"), description = "Confidence"),
  note = type_string("One sentence; empty if confidence is high")
)

prompts <- as.list(paste0("Rank field: ", ranks_to_code$rank))

#############
## Coders ##
#############

# Default model settings. Claude Opus 5.5 and GPT-6 Luna reject a temperature setting,
# so none of the three gets one.
# Note: when an OpenAI account has no credit, the API answers with HTTP 429, which
# ellmer treats as a rate limit and keeps retrying ("Waiting ... for rate limit").
coders <- list(
  claude = function() chat_anthropic(system_prompt = system_prompt, model = "claude-opus-5-5"),
  gpt = function() chat_openai(system_prompt = system_prompt, model = "gpt-6-luna"),
  gemini = function() chat_google_gemini(system_prompt = system_prompt, model = "gemini-3.1-pro-preview")
)

for (coder in names(coders)) {
  path <- paste0("results/rank_validation/", coder, ".csv")

  # Skip a coder only if every string was coded; otherwise run it again
  if (file.exists(path) && all(!is.na(read_csv(path, show_col_types = FALSE)$rank_group))) {
    cat(coder, "already coded, skipping\n")
    next
  }

  cat("Coding with", coder, "\n")
  parallel_chat_structured(coders[[coder]](), prompts, type = type_rank, on_error = "continue", include_tokens = TRUE) |>
    as_tibble() -> coded

  # Keep the error message for each failed request
  if (".error" %in% names(coded)) {
    coded |>
      mutate(error = map_chr(.error, ~ if (is.null(.x)) NA_character_ else conditionMessage(.x))) |>
      select(-.error) -> coded
  } else {
    coded |> mutate(error = NA_character_) -> coded
  }

  coded |>
    mutate(
      rank = ranks_to_code$rank,
      n = ranks_to_code$n,
      coder = coder,
      other_ranks = map_chr(other_ranks, ~ paste(.x, collapse = "; ")),
      echo_ok = str_squish(input_echo) == str_squish(rank)
    ) |>
    write_csv(path)

  failed <- sum(!is.na(coded$error))
  if (failed > 0) {
    cat(coder, ":", failed, "of", nrow(coded), "requests failed. First error:\n", coded$error[!is.na(coded$error)][1], "\n")
  }
}

#############################################
## Compare the three LLMs and the regex ##
#############################################

# The LLMs code six official groups; our reference pools enlisted and sergeants.
# Codes are text so that "No rank" and "Ambiguous" stay separate.
llm_to_reference <- function(group) {
  case_when(
    group %in% c("Enlisted", "Sergeants") ~ "0",
    group == "Warrant officers" ~ "1",
    group == "Junior officers" ~ "2",
    group == "Senior officers" ~ "3",
    group == "General officers" ~ "4",
    group == "Officer, level unknown" ~ "9",
    group == "No rank stated" ~ "No rank",
    group == "Ambiguous" ~ "Ambiguous",
    T ~ "Failed" # request failed
  )
}

names(coders) |>
  map(~ read_csv(paste0("results/rank_validation/", .x, ".csv"), show_col_types = FALSE)) |>
  list_rbind() -> llm_codes

cat("Rows with a misaligned input echo:", sum(!llm_codes$echo_ok, na.rm = TRUE), "\n")
llm_codes |>
  group_by(coder) |>
  summarise(failed = sum(is.na(rank_group))) |>
  print()

llm_codes |>
  mutate(code = llm_to_reference(rank_group)) |>
  select(rank, coder, code) |>
  pivot_wider(names_from = coder, values_from = code, names_prefix = "code_") |>
  left_join(ranks_to_code |> select(rank, n, Coded, Coded_rank), by = "rank") |>
  mutate(
    # The regex has no rank for both "no rank stated" and "unclassified"
    regex = replace_na(as.character(Coded_rank), "No rank"),
    # Consensus: the code that at least two of the three coders give
    # Failed requests never count towards a consensus or agreement
    consensus = case_when(
      code_claude != "Failed" & (code_claude == code_gpt | code_claude == code_gemini) ~ code_claude,
      code_gpt != "Failed" & code_gpt == code_gemini ~ code_gpt,
      T ~ "None"
    ),
    llms_agree = code_claude != "Failed" & code_claude == code_gpt & code_claude == code_gemini,
    regex_agrees = regex == if_else(consensus == "Ambiguous", "No rank", consensus),
    officer_regex = regex %in% c("2", "3", "4", "9"),
    officer_consensus = consensus %in% c("2", "3", "4", "9")
  ) -> rank_validation

write_csv(rank_validation, "results/rank_validation/comparison.csv")

# Agreement by distinct string and weighted by records
rank_validation |>
  summarise(
    Strings = n(),
    Records = sum(n),
    `All three LLMs agree, % strings` = 100 * mean(llms_agree),
    `All three LLMs agree, % records` = 100 * weighted.mean(llms_agree, n),
    `Regex agrees with LLM consensus, % strings` = 100 * mean(regex_agrees),
    `Regex agrees with LLM consensus, % records` = 100 * weighted.mean(regex_agrees, n),
    `No LLM consensus, strings` = sum(consensus == "None"),
    `Officer status differs, strings` = sum(consensus != "None" & officer_regex != officer_consensus),
    `Officer status differs, records` = sum(n[consensus != "None" & officer_regex != officer_consensus])
  ) |>
  pivot_longer(everything(), names_to = "Measure", values_to = "Value") |>
  print()

#####################################################
## Confusion matrix: regex against LLM consensus ##
#####################################################

# Short labels so the matrix fits on screen
rank_labels <- c(
  "0" = "Enl/Sgt",
  "1" = "Warrant",
  "2" = "Junior",
  "3" = "Senior",
  "4" = "General",
  "9" = "Officer?",
  "No rank" = "No rank",
  "Ambiguous" = "Ambiguous",
  "None" = "No consensus"
)

rank_validation |>
  mutate(
    Regex = factor(rank_labels[regex], levels = rank_labels),
    LLM = factor(rank_labels[consensus], levels = rank_labels),
    strings = 1
  ) -> confusion_data

# Rows: regex; columns: LLM consensus; cells: records or distinct strings.
# "% agree" is the share of the row where the LLMs agree with the regex.
confusion_table <- function(data, value) {
  data |>
    group_by(Regex) |>
    summarise(`% agree` = round(100 * weighted.mean(regex_agrees, .data[[value]]), 1)) -> agreement

  data |>
    count(Regex, LLM, wt = .data[[value]]) |>
    pivot_wider(names_from = LLM, values_from = n, values_fill = 0, names_sort = TRUE) |>
    arrange(Regex) |>
    mutate(Total = rowSums(across(where(is.numeric)))) |>
    left_join(agreement, by = "Regex") |>
    mutate(Regex = as.character(Regex)) -> table

  table |>
    summarise(across(where(is.numeric) & !`% agree`, sum)) |>
    mutate(Regex = "Total", `% agree` = round(100 * weighted.mean(data$regex_agrees, data[[value]]), 1)) -> total_row

  bind_rows(table, total_row)
}

confusion_records <- confusion_table(confusion_data, "n")
confusion_strings <- confusion_table(confusion_data, "strings")

cat("\nRegex (rows) against LLM consensus (columns), records:\n")
print(as.data.frame(confusion_records), row.names = FALSE)

cat("\nRegex (rows) against LLM consensus (columns), distinct strings:\n")
print(as.data.frame(confusion_strings), row.names = FALSE)

# Every disagreement, grouped by regex and LLM codes, with example strings
confusion_data |>
  filter(!regex_agrees) |>
  arrange(desc(n)) |>
  group_by(Regex, LLM) |>
  summarise(
    Strings = n(),
    Records = sum(n),
    Examples = paste(head(rank, 3), collapse = "; "),
    .groups = "drop"
  ) |>
  arrange(desc(Records)) -> disagreements

cat("\nDisagreements between the regex and the LLM consensus:\n")
print(as.data.frame(disagreements), row.names = FALSE)

write_csv(confusion_records, "results/rank_validation/confusion_records.csv")
write_csv(confusion_strings, "results/rank_validation/confusion_strings.csv")
write_csv(disagreements, "results/rank_validation/disagreements.csv")

###########################
## Adjudication sheet ##
###########################

# Every disagreement, every low or medium confidence code, and 50 agreements
# sampled by frequency. Fill in adjudicated_code by hand, blind to the other columns.

llm_codes |>
  group_by(rank) |>
  summarise(any_not_high = any(confidence != "high", na.rm = TRUE)) -> confidence_flags

rank_validation |>
  left_join(confidence_flags, by = "rank") -> rank_validation

set.seed(20261009)

rank_validation |>
  filter(llms_agree, regex_agrees, !any_not_high) |>
  slice_sample(n = 50, weight_by = n) -> agreement_sample

rank_validation |>
  filter(!llms_agree | !regex_agrees | any_not_high) |>
  bind_rows(agreement_sample) |>
  distinct(rank, .keep_all = TRUE) |>
  arrange(desc(n)) |>
  transmute(rank, n, adjudicated_code = NA_character_, adjudication_note = NA_character_,
            regex, code_claude, code_gpt, code_gemini, consensus) |>
  write_csv("results/rank_validation/adjudication_sheet.csv")
