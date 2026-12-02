# eurostat_ch_cantons_2023 #####################################################

## Test data of downscale_bhd(): deaths and mid-year population of Switzerland
## (geo = "CH") and of its 26 cantons (NUTS 3 regions, e.g. geo = "CH011" for
## Vaud) by sex and 5-year age group (column age_group = first age of the age
## group; 90 = 90+) in 2023.
## Source: Eurostat (original data of the Swiss Federal Statistical Office),
## data sets demo_r_magec3 (deaths by age group, sex and NUTS 3 region) and
## demo_r_pjangrp3 (population on 1 January by age group, sex and NUTS 3
## region), downloaded on 2026-12-02. Re-use is allowed with acknowledgement
## of the source (https://ec.europa.eu/eurostat/about-us/policies/copyright).
## The mid-year population of 2023 is the mean of the population on 1 January
## 2023 and 1 January 2024.

geo <- c(
  "CH",
  "CH011", "CH012", "CH013", "CH021", "CH022", "CH023", "CH024", "CH025",
  "CH031", "CH032", "CH033", "CH040", "CH051", "CH052", "CH053", "CH054",
  "CH055", "CH056", "CH057", "CH061", "CH062", "CH063", "CH064", "CH065",
  "CH066", "CH070")

get_eurostat <- function(data_set){

  url <- paste0(
    "https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/",
    data_set, "?", paste0("geo=", geo, collapse = "&"),
    "&sex=F&sex=M&sinceTimePeriod=2023&untilTimePeriod=2024&lang=EN")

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
      age_group = c(0, 5, seq(10, 85, 5), 90)[match(age, age_groups_eurostat)],
      year = as.integer(time)) |>
    dplyr::select(geo, sex, age_group, year, value)
}

deaths <-
  get_eurostat("demo_r_magec3") |>
  prepare() |>
  dplyr::filter(year == 2023) |>
  dplyr::rename(deaths = value)

population <-
  get_eurostat("demo_r_pjangrp3") |>
  prepare() |>
  dplyr::summarise(
    population = mean(value),
    .by = c(geo, sex, age_group)) |>
  dplyr::mutate(year = 2023L)

eurostat_ch_cantons_2023 <-
  dplyr::inner_join(deaths, population,
                    by = c("geo", "sex", "age_group", "year")) |>
  dplyr::arrange(geo, sex, age_group)

# save data ####################################################################
saveRDS(
  eurostat_ch_cantons_2023,
  "tests/testthat/testdata/eurostat_ch_cantons_2023.rds",
  compress = "xz")
