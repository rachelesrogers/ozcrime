# Tidy Table 11:  Victims, Age at report by selected offences and sex, States and territories, 2025
# From workbook: "2. Victims of crime, states and territories (Tables 9 to 16)
#
# Needs `victims` list created by readabs.R; this script is sourced
# (downloading data) only if `victims` isn't already in the session.

if (!exists("victims")) {
  # this creates `victims`
  source(here::here("data-raw", "readabs.R"))
}

library(dplyr)
library(tidyr)
library(stringr)
library(vctrs)
library(glue)

oz_state_names <- c(
  NSW = "New South Wales",
  Vic. = "Victoria",
  Qld = "Queensland",
  SA = "South Australia",
  WA = "Western Australia",
  Tas. = "Tasmania",
  NT = "Northern Territory",
  ACT = "Australian Capital Territory"
)

sex_labels <- c("Males", "Females", "Persons")

# "Under 18 years" -> "0-17", "18–34 years" -> "18-34",
# "55 years and over" -> "55+". Homicide, kidnapping/abduction and
# blackmail/other extortion have coarser age groups than the other offences,
# and every offence also has the subtotals 0-17 and 18+.
relabel_age <- function(x) {
  x <- str_replace(x, " years and over$", "+")
  x <- str_remove(x, " years$")
  x <- str_replace(x, "^Under 18$", "0-17")
  str_replace_all(x, "–", "-")
}


age_levels <- c(
  "0-9",
  "0-17",
  "10-17",
  "18-24",
  "18-34",
  "18+",
  "25-34",
  "35-44",
  "35-54",
  "45-54",
  "55-64",
  "55+",
  "65+",
  "Total"
)

# Rows 1-2 are the measure (Number / Victimisation rate) and state headers.
# Each offence block starts with a row holding only the offence in x2, and
# each sex block with a row holding only the sex in x1; the other rows are age
# groups. "np" (not published) becomes NA.
tidy_victims_age <- function(
  raw
) {
  sex_labels <- c("Males", "Females", "Persons")

  states <- c(
    NSW = "New South Wales",
    Vic. = "Victoria",
    Qld = "Queensland",
    SA = "South Australia",
    WA = "Western Australia",
    Tas. = "Tasmania",
    NT = "Northern Territory",
    ACT = "Australian Capital Territory"
  )

  first_row <- raw[1, -1] |> unlist() |> vec_fill_missing()
  first_row_type <- if_else(
    condition = str_starts(first_row, "Number"),
    true = "number",
    false = "rate"
  )

  victims_state_names <- states[unlist(raw[2, -1])]

  names(raw) <- c(
    "label",
    glue("{first_row_type}_{victims_state_names}")
  )

  body <- raw |>
    # drop two first rows
    slice_tail(n = -2L) |>
    mutate(
      is_offence = is.na(label),
      is_sex = label %in% sex_labels,
      offence = if_else(is_offence, `number_New South Wales`, NA),
      sex = if_else(is_sex, label, NA)
    ) |>
    fill(offence, sex) |>
    filter(!is_offence, !is_sex) |>
    select(
      -is_offence,
      -is_sex
    ) |>
    pivot_longer(
      cols = -c(offence, sex, label),
      names_to = c(".value", "state"),
      names_sep = "_"
    ) |>
    mutate(
      year = 2025L,
      state = factor(state, levels = states),
      sex = factor(sex, levels = sex_labels),
      age = factor(relabel_age(label), levels = age_levels),
      number = as.integer(na_if(number, "np")),
      rate = round(as.numeric(na_if(rate, "np")), 1)
    ) |>
    relocate(
      year,
      state,
      offence,
      sex,
      age,
      number,
      rate
    ) |>
    select(
      -label
    )
}

# Note locations in the raw table are the "Victimisation rate" header, the NSW
# headers ("Number / NSW"), the "Total" age row, and offence and sex block
# labels ("Homicide", "Persons"). Translate them to tidy columns and rows.
tidy_victims_age_notes <- function(notes) {
  states <- c(
    NSW = "New South Wales",
    Vic. = "Victoria",
    Qld = "Queensland",
    SA = "South Australia",
    WA = "Western Australia",
    Tas. = "Tasmania",
    NT = "Northern Territory",
    ACT = "Australian Capital Territory"
  )

  notes |>
    mutate(
      state = states[str_remove(column, "^.* / ")],
      row = case_when(
        !is.na(state) ~ sprintf('state == "%s"', state),
        scope == "row" ~ sprintf('age == "%s"', relabel_age(row)),
        row %in% sex_labels ~ sprintf('sex == "%s"', row),
        scope == "block" ~ sprintf('offence == "%s"', row)
      ),
      column = case_when(
        str_starts(column, "Number") ~ "number",
        str_starts(column, "Victimisation rate") ~ "rate"
      ),
      scope = case_when(
        !is.na(row) & !is.na(column) ~ "cell",
        !is.na(row) ~ "row",
        !is.na(column) ~ "column",
        .default = "table"
      )
    ) |>
    select(id, text, scope, row, column)
}

victims$`Table 2`@notes

table_11 <- victims$`Table 11`

tidy_victims_table_11 <- tidy_victims_age(table_11)

age_totals <- tidy_victims_table_11 %>%
  group_by(year, state, offence, sex) %>% 
  summarize(aged_total = sum(ifelse(!age %in% c("Total", "18+", "0-9", "10-17"), number, NA), na.rm=TRUE),
            overall_total = sum(ifelse(age == "Total", number, NA), na.rm=TRUE),
            overall_rate = sum(ifelse(age == "Total", rate, NA), na.rm=TRUE)) %>%
  mutate(unknown_age_total = overall_total - aged_total)


tidy_table_11_w_unknown <- age_totals %>% 
  select(year, state, offence, sex, unknown_age_total) %>%
  mutate(age="Unknown") %>% 
  rename(number = unknown_age_total) %>% rbind(tidy_victims_table_11)



victims_age_offence_sex_state <- abs_table(
  tidy_victims_table_11,
  title = table_11@title,
  source = table_11@source,
  notes = tidy_victims_age_notes(table_11@notes)
)

distinct(anzsoc_codes_2023, division, .keep_all = TRUE)
distinct(anzsoc_codes_2023, division)
distinct(victims_age_offence_sex_state, offence)

unique_anzsoc_codes <- distinct(anzsoc_codes_2023, division) |> pull()
unique_victim_offence <- unique(victims_age_offence_sex_state$offence)

unique_anzsoc_codes %in% unique_victim_offence

unique(victims_age_offence_sex_state$offence) %in% unique_anzsoc_codes
unique(victims_age_offence_sex_state$offence)

victims_age_offence_sex_state |>
  left_join(
    anzsoc_codes_2023,
    by = join_by(offence == division)
  ) |>
  View()

stopifnot(
  !anyDuplicated(select(
    victims_age_offence_sex_state,
    state,
    offence,
    sex,
    age
  ))
)
