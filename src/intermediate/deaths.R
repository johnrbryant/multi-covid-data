command::use_renv()

suppressPackageStartupMessages({
  library(agetime)
  library(command)
  library(dplyr)
  library(readr)
  library(tidyr)
})

cmd_assign(
  .hmd = "out/hmd/deaths.rds",
  .stmf = "out/stmf/deaths.rds",
  .nso = "out/nso/deaths.rds",
  year_min = 1960L,
  year_max = 2025L,
  .out = "out/intermediate/deaths.csv"
)

hmd <- read_rds(.hmd) |>
  filter(year_min <= year & year <= year_max) |>
  nest(
    .by = c(country, year, sex),
    .key = "hmd"
  )

stmf <- read_rds(.stmf) |>
  filter(year_min <= year & year <= year_max) |>
  nest(
    .by = c(country, year, sex),
    .key = "stmf"
  )

nso <- read_rds(.nso) |>
  filter(year_min <= year & year <= year_max) |>
  nest(
    .by = c(country, year, sex),
    .key = "nso"
  )

out <- hmd |>
  select(country, year, sex) |>
  complete(country, year, sex) |>
  left_join(hmd, by = c("country", "year", "sex")) |>
  left_join(stmf, by = c("country", "year", "sex")) |>
  left_join(nso, by = c("country", "year", "sex")) |>
  mutate(data = coalesce(hmd, stmf, nso)) |>
  select(country, year, sex, data) |>
  unnest(data) |>
  rename(deaths = count) |>
  mutate(deaths = round(deaths)) |>
  age_df_assert_values(
    age = age,
    by = c(country, year, sex),
    no_gap = TRUE,
    no_total = TRUE,
    valid_tree = TRUE
  )

write_csv(out, file = .out)

