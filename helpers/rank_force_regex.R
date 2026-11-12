replace_latin_homoglyphs <- function(x) {
  latin_chars <- c(
    "A", "a", "B", "E", "e", "K", "k", "M", "m", "H", "h",
    "O", "o", "P", "p", "C", "c", "T", "t", "X", "x", "Y", "y"
  )
  cyrillic_chars <- c(
    "А", "а", "В", "Е", "е", "К", "к", "М", "м", "Н", "н",
    "О", "о", "Р", "р", "С", "с", "Т", "т", "Х", "х", "У", "у"
  )

  for (i in seq_along(latin_chars)) {
    x <- stringr::str_replace_all(x, stringr::fixed(latin_chars[i]), cyrillic_chars[i])
  }

  x
}

normalize_force_type <- function(x) {
  x |>
    replace_latin_homoglyphs() |>
    stringr::str_to_lower(locale = "ru") |>
    stringr::str_replace_all("ё", "е") |>
    stringr::str_replace_all("[^\\p{L}\\p{N}\\s-]+", " ") |>
    stringr::str_squish()
}

classify_force_type_regex <- function(x) {
  x_norm <- normalize_force_type(x)

  dplyr::case_when(
    is.na(x_norm) | x_norm == "" | stringr::str_detect(x_norm, "^нет\\s+данных$") ~ "No data",
    stringr::str_detect(x_norm, "\\bчвк\\b|частн\\w*\\s+военн\\w*\\s+компан") ~ "PMC",
    stringr::str_detect(x_norm, "добровол") ~ "Volunteers",
    stringr::str_detect(x_norm, "заключ|штрафн") ~ "Incarcerated",
    stringr::str_detect(x_norm, "мобилиз") ~ "Mobilized",
    stringr::str_detect(x_norm, "морпех|моряк|вмф|морск\\w*\\s+пехот") ~ "Navy",
    stringr::str_detect(
      x_norm,
      "^жд$|^мвд$|^ск$|^фсб$|^фсо$|нацгвард|росгвард|спецназ"
    ) ~ "Other",
    stringr::str_detect(
      x_norm,
      "вдв|рхбз|автомобил|артиллер|военмед|военн\\w*\\s+полици|военн\\w*\\s+пилот|войск\\w*\\s+связи|войсков\\w*\\s+пво|другие\\s+войска|инженерн\\w*\\s+войск|мотострел|наземн\\w*\\s+авиаслужб|танков"
    ) ~ "Army",
    TRUE ~ NA_character_
  )
}

normalize_rank_text <- function(x) {
  x |>
    replace_latin_homoglyphs() |>
    stringr::str_to_lower(locale = "ru") |>
    stringr::str_replace_all("ё", "е") |>
    stringr::str_replace_all("[–—−]", "-") |>
    stringr::str_replace_all("\\bгв\\.?\\b|\\bгвардия\\b|\\bгвардии\\b|\\bгрардии\\b", " ") |>
    stringr::str_replace_all("\\b([123])\\s*[-]?(?:го|й|ой)\\b", "\\1") |>
    stringr::str_replace_all("\\bперв(?:ой|ого)\\b", "1") |>
    stringr::str_replace_all("\\bвтор(?:ой|ого)\\b", "2") |>
    stringr::str_replace_all("\\bтреть(?:его|ей)\\b", "3") |>
    stringr::str_replace_all("\\bi\\b", "1") |>
    stringr::str_replace_all(
      "\\bст\\.?\\s*(лейтенант|сержант|матрос|прапорщик|мичман)\\b",
      "старший \\1"
    ) |>
    stringr::str_replace_all("\\bмл\\.?\\s*(лейтенант|сержант|офицер)\\b", "младший \\1") |>
    stringr::str_replace_all(
      "старш\\.?\\s*([12])\\s*стать(?:и|я|е)",
      "старшина \\1 статьи"
    ) |>
    stringr::str_replace_all("старгина", "старшина") |>
    stringr::str_replace_all("старщина", "старшина") |>
    stringr::str_replace_all("митчман", "мичман") |>
    stringr::str_replace_all(
      "стааший|страший|сташий|старщий|старший",
      "старший"
    ) |>
    stringr::str_replace_all(
      "малдший|мледший|млажший|млпдший|младгий|младшей|младщий|младшший",
      "младший"
    ) |>
    stringr::str_replace_all("лейстенант|лейтинант", "лейтенант") |>
    stringr::str_replace_all("серейтенант|серйтенант", "лейтенант") |>
    stringr::str_replace_all(
      "срежант|серйант|сержнт|сержейнт|сержейтант|сержейт|сержейант|сержейтенант",
      "сержант"
    ) |>
    stringr::str_replace_all("исержант", "сержант") |>
    stringr::str_replace_all("\\bсержан\\b", "сержант") |>
    stringr::str_replace_all("старшийпрапорщик", "старший прапорщик") |>
    stringr::str_replace_all("[^\\p{L}\\p{N}\\s-]+", " ") |>
    stringr::str_squish()
}

rank_reference <- function() {
  # Verbatim copy of source_data/merge_sources/ranks_csv.tsv supplied by David.
  reference <- readr::read_tsv("helpers/ranks_csv.tsv", show_col_types = FALSE)
  stopifnot(!anyDuplicated(reference$rank), setequal(reference$rank_large, 0:4))
  reference
}

classify_rank_regex <- function(x) {
  x_norm <- normalize_rank_text(x)

  coded <- dplyr::case_when(
    is.na(x_norm) | x_norm == "" ~ NA_character_,
    stringr::str_detect(x_norm, "генерал\\s*-?\\s*лейтенант") ~ "Генерал-лейтенант",
    stringr::str_detect(x_norm, "генерал\\s*-?\\s*майор") ~ "Генерал-майор",
    stringr::str_detect(x_norm, "контр\\s*-?\\s*адмирал") ~ "Контр-адмирал",
    stringr::str_detect(x_norm, "капитан\\s*1\\s*ранг") ~ "Капитан 1 ранга",
    stringr::str_detect(x_norm, "капитан\\s*2\\s*ранг") ~ "Капитан 2 ранга",
    stringr::str_detect(x_norm, "капитан\\s*3\\s*ранг") ~ "Капитан 3 ранга",
    stringr::str_detect(x_norm, "капитан\\s*-\\s*лейтенант") ~ "Капитан-лейтенант",
    stringr::str_detect(x_norm, "\\bподполковник\\w*\\b") ~ "Подполковник",
    stringr::str_detect(x_norm, "\\bполковник\\w*\\b") ~ "Полковник",
    stringr::str_detect(x_norm, "\\bмайор\\w*\\b") ~ "Майор",
    stringr::str_detect(x_norm, "\\bстарш\\w*\\s+лейтенант\\w*\\b") ~ "Старший лейтенант",
    stringr::str_detect(x_norm, "\\bмладш\\w*\\s+лейтенант\\w*\\b") ~ "Младший лейтенант",
    stringr::str_detect(x_norm, "\\bстарш\\w*\\s+прапорщик\\w*\\b") ~ "Старший прапорщик",
    stringr::str_detect(x_norm, "\\bстарш\\w*\\s+мичман\\w*\\b") ~ "Старший мичман",
    stringr::str_detect(x_norm, "главн\\w*\\s+корабельн\\w*\\s+старшин\\w*") ~ "Главный корабельный старшина",
    stringr::str_detect(x_norm, "главн\\w*\\s+старшин\\w*") ~ "Главный старшина",
    stringr::str_detect(x_norm, "старшин\\w*\\s+1\\s+стать") ~ "Старшина 1 статьи",
    stringr::str_detect(x_norm, "старшин\\w*\\s+2\\s+стать") ~ "Старшина 2 статьи",
    stringr::str_detect(x_norm, "\\bстарш\\w*\\s+сержант\\w*\\b") ~ "Старший сержант",
    stringr::str_detect(x_norm, "\\bмладш\\w*\\s+сержант\\w*\\b") ~ "Младший сержант",
    stringr::str_detect(x_norm, "\\bстарш\\w*\\s+матрос\\w*\\b") ~ "Старший матрос",
    stringr::str_detect(x_norm, "\\bматрос\\w*\\b") ~ "Матрос",
    stringr::str_detect(x_norm, "\\bпрапорщик\\w*\\b") ~ "Прапорщик",
    stringr::str_detect(x_norm, "\\bмичман\\w*\\b") ~ "Мичман",
    stringr::str_detect(
      x_norm,
      "\\bлейтенант\\w*\\b"
    ) &
      !stringr::str_detect(
        x_norm,
        "\\b(?:младш\\w*|старш\\w*)\\s+лейтенант\\w*\\b|капитан\\s*-\\s*лейтенант"
      ) ~ "Лейтенант",
    stringr::str_detect(x_norm, "\\bкапитан\\w*\\b") &
      !stringr::str_detect(
        x_norm,
        "капитан\\s*[- ]\\s*лейтенант|капитан\\s*[123]\\s*ранг"
      ) ~ "Капитан",
    stringr::str_detect(x_norm, "\\bстаршин\\w*\\b") ~ "Старшина",
    stringr::str_detect(x_norm, "\\bсержант\\w*\\b") ~ "Сержант",
    stringr::str_detect(x_norm, "\\bефрейтор\\w*\\b") ~ "Ефрейтор",
    stringr::str_detect(x_norm, "\\bр+ядов(?:ой|ого|ому|ым|ом)?\\b") ~ "Рядовой",
    TRUE ~ NA_character_
  )

  reference <- rank_reference()
  # Prefer exact reference labels, including medical, legal and naval variants.
  exact <- match(x_norm, normalize_rank_text(reference$rank))
  coded[!is.na(exact)] <- reference$rank[exact[!is.na(exact)]]
  index <- match(coded, reference$rank)
  coded_rank <- dplyr::case_when(
    !is.na(index) ~ reference$rank_large[index],
    # Recognized general rank absent from the supplied finite lookup.
    coded == "Генерал-лейтенант" ~ 4,
    stringr::str_detect(x_norm, "\\bвысш\\w*\\s+офицер\\w*\\b") ~ 4,
    stringr::str_detect(x_norm, "\\bстарш\\w*\\s+офицер\\w*\\b") ~ 3,
    stringr::str_detect(x_norm, "\\bмладш\\w*\\s+офицер\\w*\\b") ~ 2,
    # Generic officer: binary status is known, ordinal level is not.
    stringr::str_detect(x_norm, "\\bофицер\\w*\\b") ~ 9,
    # An occupation alone does not establish a military rank.
    TRUE ~ NA_real_
  )

  tibble::tibble(
    Coded = coded,
    Coded_rank = coded_rank,
    rank_num = reference$rank_num[index],
    rank_branch = dplyr::case_when(
      stringr::str_detect(x_norm, "медицинск|медслужб") ~ 3,
      stringr::str_detect(x_norm, "юстици") ~ 4,
      stringr::str_detect(x_norm, "корабельн\\w*\\s+состав") ~ 2,
      !is.na(index) ~ reference$branch[index],
      coded == "Генерал-лейтенант" ~ 1,
      TRUE ~ NA_real_
    ),
    officer = dplyr::case_when(
      coded_rank %in% c(2:4, 9) ~ 1L,
      coded_rank %in% 0:1 ~ 0L,
      TRUE ~ NA_integer_
    ),
    rank_missing_source = is.na(x_norm) | x_norm == "" |
      stringr::str_detect(x_norm, "^нет\\s+данных$"),
    rank_coding_status = dplyr::case_when(
      rank_missing_source ~ "Source missing",
      coded_rank == 9 ~ "Officer, level unknown",
      !is.na(coded_rank) ~ "Rank group coded",
      TRUE ~ "Unclassified"
    )
  )
}

# Five rank groups (Coded_rank 0-4) are the outcome of the ordered models
rank_large_levels <- function() {
  c("Enlisted and sergeants", "Warrant officers", "Junior officers",
    "Senior officers", "General officers")
}

rank_large_factor <- function(coded_rank) {
  factor(coded_rank, levels = 0:4, labels = rank_large_levels(), ordered = TRUE)
}

# Six rank groups for figures and tables: splits group 0 by rank_num,
# privates and seamen (0-1) vs sergeants and petty officers (2-5)
rank_group_levels <- function() {
  c("Enlisted", "Sergeants", "Warrant officers", "Junior officers",
    "Senior officers", "General officers")
}

rank_group_factor <- function(coded_rank, rank_num) {
  rank_group <- dplyr::case_when(
    coded_rank == 0 & rank_num <= 1 ~ 0,
    coded_rank == 0 & rank_num >= 2 ~ 1,
    coded_rank %in% 1:4 ~ coded_rank + 1
  )
  factor(rank_group, levels = 0:5, labels = rank_group_levels(), ordered = TRUE)
}

generate_force_types <- function(type) {
  tibble::tibble(type = type) |>
    dplyr::filter(!is.na(type), stringr::str_squish(type) != "") |>
    dplyr::count(type, name = "n", sort = TRUE) |>
    dplyr::mutate(type_edited = classify_force_type_regex(type))
}

generate_ranks <- function(rank) {
  rank_counts <- tibble::tibble(rank = rank) |>
    # Retain empty/NA inputs so source missingness survives the processing join.
    dplyr::count(rank, name = "n", sort = TRUE)

  dplyr::bind_cols(
    rank_counts,
    classify_rank_regex(rank_counts$rank)
  )
}
