# eurostat_ch_2014_2024 ########################################################

## Test data of project_bhd(): deaths and mid-year population of Switzerland
## by sex and age group (0-64, 65-79, 80+) in 2014-2024.
## Source: Eurostat (original data of the Swiss Federal Statistical Office),
## data sets demo_r_magec3 (deaths by age group, sex and NUTS 3 region) and
## demo_r_pjangrp3 (population on 1 January by age group, sex and NUTS 3
## region), downloaded on 2026-12-02. Re-use is allowed with acknowledgement
## of the source (https://ec.europa.eu/eurostat/about-us/policies/copyright).
## The mid-year population of a year is the mean of the population on 1 January
## of this year and of the next year.

get_eurostat <- function(data_set){

  url <- paste0(
    "https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/",
    data_set, "?geo=CH&sex=F&sex=M&sinceTimePeriod=2014&lang=EN")

  file <- tempfile(fileext = ".json")
  utils::download.file(url, file, quiet = TRUE)
  json <- jsonlite::fromJSON(file)

  # JSON-stat: the values are stored in one vector, ordered by the dimensions
  # in json$id with the last dimension varying fastest
  categories <-
    lapply(json$id, function(dimension){
      index <- unlist(json$dimension[[dimension]]$category$index)
      names(sort(index))
    })
  names(categories) <- json$id

  data <- expand.grid(rev(categories), stringsAsFactors = FALSE)[, rev(json$id)]
  data$value <- NA_real_
  value <- unlist(json$value)
  data$value[as.integer(names(value)) + 1] <- value

  data
}

age_groups_eurostat <-
  c("Y_LT5", "Y5-9", paste0("Y", seq(10, 85, 5), "-", seq(14, 89, 5)), "Y_GE90")

prepare <- function(data){
  data |>
    dplyr::filter(age %in% age_groups_eurostat) |>
    dplyr::mutate(
      sex = dplyr::if_else(sex == "F", "female", "male"),
      age_start = c(0, 5, seq(10, 85, 5), 90)[match(age, age_groups_eurostat)],
      age_group = dplyr::case_when(
        age_start < 65 ~ "0-64",
        age_start < 80 ~ "65-79",
        .default = "80+"),
      year = as.integer(time)) |>
    dplyr::summarise(
      value = sum(value),
      .by = c(sex, age_group, year))
}

deaths <-
  get_eurostat("demo_r_magec3") |>
  prepare() |>
  dplyr::rename(deaths = value)

population <-
  get_eurostat("demo_r_pjangrp3") |>
  prepare() |>
  dplyr::arrange(sex, age_group, year) |>
  dplyr::mutate(
    population = (value + dplyr::lead(value)) / 2,
    .by = c(sex, age_group)) |>
  dplyr::select(-value)

eurostat_ch_2014_2024 <-
  dplyr::inner_join(deaths, population, by = c("sex", "age_group", "year")) |>
  dplyr::filter(year %in% 2014:2024) |>
  dplyr::arrange(sex, age_group, year)

# save data ####################################################################
saveRDS(
  eurostat_ch_2014_2024,
  "tests/testthat/testdata/eurostat_ch_2014_2024.rds",
  compress = "xz")
