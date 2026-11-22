command::use_renv()

suppressPackageStartupMessages({
  library(agetime)
  library(command)
  library(dplyr)
  library(forcats)
  library(poputils)
  library(readr)
  library(tidyr)
})

cmd_assign(
  .deaths = "out/intermediate/deaths.csv",
  .exposure = "out/intermediate/exposure.csv",
  .lifeexp = "out/hmd/lifeexp.rds",
  .out = "out/intermediate/vals_lifeexp.rds"
)

deaths <- read_csv(.deaths, show_col_types = FALSE)
exposure <- read_csv(.exposure, show_col_types = FALSE)
lifeexp <- read_rds(.lifeexp)

is_valid_lifetable <- deaths |>
  inner_join(
    exposure,
    by = c("country", "year", "sex", "age")
  ) |>
  age_df_diagnose_values(
    age = age,
    by = c(country, year, sex),
    valid_life = TRUE
  ) |>
  filter(passed)

out <- deaths |>
  semi_join(
    is_valid_lifetable,
    by = c("country", "year", "sex")
  ) |>
  inner_join(
    exposure,
    by = c("country", "year", "sex", "age")
  ) |>
  mutate(mx = deaths / exposure) |>
  lifeexp(
    mx = mx,
    age = age,
    sex = sex,
    by = c(country, year),
    infant = "AK"
  ) |>
  filter(is.finite(ex)) |>
  inner_join(
    lifeexp,
    by = c("country", "year", "sex")
  ) |>
  rename(
    HMD = value,
    Derived = ex
  ) |>
  mutate(
    country = fct_reorder(country, desc(abs(HMD - Derived)))
  ) |>
  pivot_longer(
    c(HMD, Derived),
    names_to = "source",
    values_to = "ex"
  ) |>
  arrange(country, year, sex)

write_rds(out, file = .out)
