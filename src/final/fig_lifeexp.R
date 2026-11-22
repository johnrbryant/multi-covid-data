command::use_renv()

suppressPackageStartupMessages({
  library(command)
  library(dplyr)
  library(ggplot2)
  library(readr)
  library(tidyr)
})

cmd_assign(
  .vals = "out/intermediate/vals_lifeexp.rds",
  .out = "out/final/fig_lifeexp.pdf"
)

vals <- read_rds(.vals)

combos <- vals |>
  distinct(country, sex) |>
  arrange(country, sex)

pdf(file = .out,
    paper = "a4r",
    onefile = TRUE)
for (i in seq_len(nrow(combos))) {
  country_i <- combos$country[[i]]
  sex_i <- combos$sex[[i]]
  data_i <- vals |>
    filter(country == country_i, sex == sex_i)
  p <- ggplot(data_i, aes(x = year, y = ex, colour = source)) +
    geom_vline(xintercept = 2020, linewidth = 0.3, colour = "grey50") +
    geom_line(linewidth = 0.4) +
    scale_colour_manual(values = c(HMD = "darkblue", "Data file" = "darkorange")) +
    labs(
      title = paste(country_i, sex_i, sep = " - "),
      x = "Year",
      y = "Life expectancy at birth",
      colour = NULL
    ) +
    theme(
      text = element_text(size = 8),
      legend.position = "bottom"
    )
  print(p)
}
dev.off()
