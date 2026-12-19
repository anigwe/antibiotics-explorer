library(tidyverse)

raw <- read_csv("~/Desktop/R/Virtual Microbiology Lab/antibiotics-explorer/data/ecoli_ast.csv", show_col_types = FALSE)

# Shorten column names
names(raw) <- str_remove(names(raw), "^phenotype-")

# Keep only the columns the app needs
clean <- raw |>
  select(
    species, antibiotic_name, resistance_phenotype,
    collection_year, country, isolation_source_category,
    laboratory_typing_method, ast_standard
  ) |>
  mutate(
    antibiotic_name = str_to_title(antibiotic_name),
    resistance_phenotype = factor(
      resistance_phenotype,
      levels = c("susceptible", "intermediate", "non-susceptible", "resistant")
    )
  )

write_csv(clean, "~/Desktop/R/Virtual Microbiology Lab/antibiotics-explorer/data/ast_clean.csv")

# Quick report
cat("Rows total:", nrow(clean), "\n")
cat("Rows with no result:", sum(is.na(clean$resistance_phenotype)), "\n")