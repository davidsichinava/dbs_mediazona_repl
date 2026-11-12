# Nationalities by region from the 2020 census (VPN-2020), table "Национальный состав населения".
# One sheet per region; column A holds the nationality, column B the total population
# (urban and rural, men and women). Excel indentation in column A marks the row type:
# indent 1 is a nationality, indent 2 a subgroup counted within the nationality above it,
# indent 0 totals and notes. The output lists every nationality and subgroup with its
# count in each region and the region where most of its members live.
# Source: https://fadn.gov.ru/otkritoe-agenstvo/vserossijskaya-perepis-naseleniya-2020/file-download/qj8-sbvyq8bcn5ryvreagigm8pno9rg9

library(tidyverse)
library(xml2)

census_file <- "ancillary_data/Национальный состав населения.xlsx"
output_file <- "ancillary_data/nationalities_by_region.xlsx"

# Sheets that sum other sheets: Russia, and Arkhangelsk and Tyumen oblasts including
# their autonomous okrugs (these are also listed separately)
aggregate_sheets <- c("Российская Федерация", "Архангельская область", "Тюменская область")

# Indentation is not read by readxl, so take it from the xlsx files directly
xlsx_dir <- file.path(tempdir(), "census_xlsx")
unzip(census_file, exdir = xlsx_dir)

styles <- read_xml(file.path(xlsx_dir, "xl/styles.xml")) |> xml_ns_strip()
style_indent <- xml_find_all(styles, "//cellXfs/xf") |>
  map_chr(~ xml_attr(xml_find_first(.x, "alignment"), "indent")) |>
  replace_na("0") |>
  as.integer()

workbook <- read_xml(file.path(xlsx_dir, "xl/workbook.xml")) |> xml_ns_strip()
relations <- read_xml(file.path(xlsx_dir, "xl/_rels/workbook.xml.rels")) |> xml_ns_strip()

tibble(
  sheet = xml_attr(xml_find_all(workbook, "//sheet"), "name"),
  id = xml_attr(xml_find_all(workbook, "//sheet"), "id")
) |>
  left_join(
    tibble(
      id = xml_attr(xml_find_all(relations, "//Relationship"), "Id"),
      # Targets can be relative ("worksheets/sheet1.xml") or absolute ("/xl/worksheets/sheet1.xml")
      target = str_remove(xml_attr(xml_find_all(relations, "//Relationship"), "Target"), "^/?xl/")
    ),
    by = "id"
  ) -> sheet_files

# Indentation of column A by row number
read_indent <- function(target) {
  cells <- read_xml(file.path(xlsx_dir, "xl", target)) |>
    xml_ns_strip() |>
    xml_find_all("//c[starts-with(@r, 'A')]")
  tibble(
    row = as.integer(str_remove(xml_attr(cells, "r"), "A")),
    indent = style_indent[as.integer(replace_na(xml_attr(cells, "s"), "0")) + 1]
  )
}

# Names and totals; the range starts at A1 so that row numbers match the xlsx rows.
# Two sheets (Ingushetia, Krasnoyarsk) have an extra first column with database codes,
# such as "[P16_Nationality].[Hierarchy].[Code02].&[3]": there the names are in column B,
# the totals in column C, and the codes give the row type (Code02 nationality, Code01 subgroup).
read_sheet <- function(sheet, target) {
  readxl::read_excel(
    census_file, sheet = sheet, col_names = FALSE, col_types = "text",
    range = cellranger::cell_limits(c(1, 1), c(NA, 3)), .name_repair = "unique_quiet"
  ) |>
    select(a = 1, b = 2, c = 3) |>
    mutate(row = row_number()) |>
    left_join(read_indent(target), by = "row") -> cells

  if (any(str_detect(cells$a, "^\\[P16_Nationality\\]"), na.rm = T)) {
    cells |>
      transmute(
        row,
        label = b,
        total = c,
        indent = case_when(
          # Coded as Code01, but a top-level row on the other sheets
          str_detect(b, "^Нет национальной принадлежности") ~ 1L,
          str_detect(a, "\\[Code02\\]") ~ 1L,
          str_detect(a, "\\[Code01\\]") ~ 2L,
          T ~ 0L
        )
      ) -> cells
  } else {
    cells |> transmute(row, label = a, total = b, indent) -> cells
  }

  cells |>
    filter(!is.na(label)) |>
    mutate(
      sheet = sheet,
      # "-" means no one; header rows have text and become NA
      total = suppressWarnings(as.numeric(if_else(total == "-", "0", total)))
    )
}

census_rows <- map2(sheet_files$sheet, sheet_files$target, read_sheet) |> list_rbind()

# Nationality and subgroup rows. The Russia sheet gives full names with alternative
# names in brackets, the regional sheets often shorter ones, so rows are matched on
# the name before the first bracket.
census_rows |>
  filter(
    indent %in% 1:2,
    # Indented like nationalities, but not nationalities
    !str_detect(label, "^Указавшие другие ответы|^Нет национальной принадлежности")
  ) |>
  mutate(
    nationality = str_squish(str_remove(label, "\\s*\\(.*$")),
    # The Russia sheet lists Crimean Tatars without the opening bracket
    nationality = if_else(str_starts(nationality, "Крымские татары"), "Крымские татары", nationality),
    type = if_else(indent == 1, "Nationality", "Subgroup")
  ) |>
  group_by(sheet) |>
  # A subgroup belongs to the nationality on the closest row above it with indent 1
  mutate(parent = if_else(indent == 1, nationality, NA_character_)) |>
  fill(parent) |>
  mutate(subgroup_of = if_else(type == "Subgroup", parent, NA_character_)) |>
  ungroup() -> nationality_rows

# Checks: indent 1 rows (nationalities, other answers, no nationality) add up to those
# who stated a nationality, so subgroups are not double counted; one row per name
census_rows |>
  filter(str_detect(label, "^Указавшие национальную принадлежность")) |>
  select(sheet, stated = total) |>
  left_join(
    census_rows |> filter(indent == 1) |> group_by(sheet) |> summarise(sum_nationalities = sum(total)),
    by = "sheet"
  ) |>
  filter(stated != sum_nationalities) -> check_sums

nationality_rows |> count(sheet, nationality) |> filter(n > 1) -> check_duplicates

# Master list from the Russia sheet; flag regional names that are not in it
nationality_rows |>
  filter(sheet == "Российская Федерация") |>
  select(nationality, type, subgroup_of, russia_total = total, full_name = label) -> nationality_list

nationality_rows |>
  filter(!sheet %in% aggregate_sheets) |>
  anti_join(nationality_list, by = "nationality") |>
  distinct(sheet, label) -> check_unmatched

# Regional counts: 85 regions, no double counting of the autonomous okrugs
nationality_rows |>
  filter(!sheet %in% aggregate_sheets) |>
  select(nationality, region = sheet, total) -> regional_counts

# Check: the 85 regions add up to the Russia total
regional_counts |>
  group_by(nationality) |>
  summarise(regions_total = sum(total)) |>
  inner_join(nationality_list, by = "nationality") |>
  filter(regions_total != russia_total) -> check_totals

regional_counts |>
  group_by(nationality) |>
  mutate(share = 100 * total / sum(total)) |>
  slice_max(total, n = 1, with_ties = FALSE) |>
  ungroup() |>
  transmute(
    nationality,
    plurality_region = paste0(region, " (", sprintf("%.1f", share), "%)")
  ) -> plurality

regional_counts |>
  pivot_wider(names_from = region, values_from = total, values_fill = 0) -> regional_wide

nationality_list |>
  left_join(plurality, by = "nationality") |>
  left_join(regional_wide, by = "nationality") |>
  rename(
    Nationality = nationality,
    Type = type,
    `Subgroup of` = subgroup_of,
    `Russia total` = russia_total,
    `Name in census` = full_name,
    `Region with most members (% of members)` = plurality_region
  ) |>
  relocate(`Region with most members (% of members)`, .after = `Russia total`) -> nationalities_by_region

writexl::write_xlsx(
  list(
    "Nationalities by region" = nationalities_by_region,
    "Notes" = tibble(
      Note = c(
        "Source: 2020 All-Russian census (VPN-2020), national composition by region, total population (urban and rural, men and women).",
        "Type 'Subgroup' rows are counted within the nationality in 'Subgroup of'; do not add them to it.",
        "Region columns: 85 regions. Arkhangelsk and Tyumen oblasts are shown without their autonomous okrugs, which have their own columns.",
        "Region with most members: the region with the largest count, and the share of the group's members in Russia who live there.",
        "Nationalities not listed for a region are counted as 0."
      )
    )
  ),
  output_file
)

cat(
  "Nationalities:", sum(nationality_list$type == "Nationality"),
  " subgroups:", sum(nationality_list$type == "Subgroup"),
  " regions:", n_distinct(regional_counts$region), "\n",
  "Sheets where nationalities do not add up:", nrow(check_sums),
  " duplicated names:", nrow(check_duplicates),
  " regional names not in the Russia list:", nrow(check_unmatched),
  " regional sums different from Russia:", nrow(check_totals), "\n"
)
