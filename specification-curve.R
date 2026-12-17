#### SCRIPT for obtaining specification curve ####
  ## Author: Rodrigo Lugo, Paula Luvini
  ## Date: 01.12.2026
  ## Output: obtain specification curve of LMB 2013 replication

# Libraries
library(haven) # To read stata .dta file
library(fixest)
library(tidyverse)
library(stringr)
library(tinytex) # Needed for export argument in etable to work
library(pdftools) # Needed for export argument in etable to work
library(specr) # For specification curve analysis

## Prep

# z-score function
z_score <- function(x){
  z_score = (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
}

# Creating dataframe # 
df_brazil <- read_dta("./data/Brazil_Electricity_data.dta") |>
  as.data.frame() |>
  rename(county_id = AMC60ID) # County code variable

# Create z-score for outcome variables
df_brazil <- df_brazil |>
  mutate(z_totalrescap_house = z_score(totalrescap_house),
         z_hdi = z_score(HDI),
         z_employed_pct = z_score(employed_pct),
         z_poverty = z_score(poverty) * -1) # Flip the sign so that decreases in poverty become positive, and viceversa

# Create lead variable for (z-scored) outcome variables
df_brazil <- df_brazil |>   
  arrange(county_id, decade) |> 
  group_by(county_id) |>
  mutate(F_totalrescap_house = lead(z_totalrescap_house),
         F_hdi = lead(z_hdi),
         F_employed_pct = lead(z_employed_pct),
         F_poverty = lead(z_poverty)) |>
  ungroup() |>
  as.data.frame()

# Create junglexyear interaction
df_brazil <- df_brazil |>
  mutate(jungle_yr = decade*jungle)

## Specification curve analysis
# First, manually specify the custom models with a) fixed effects and b) IV
# For reference, this is the general feols() formula for IV estimations: 
  # feols(y ~ exogenous_controls | fixed_effects | endogenous ~ instrument, data = ...)

# For OLS estimates this is really easy to compute
# Only decade FE
feols_fe_ols1 <- function(formula, data) {
  fixest::feols(as.formula(paste(formula, "| decade")),
                data = data,
                weights = ~areakm2_, 
                cluster = ~county_id)
}

# Decade + county FE
feols_fe_ols2 <- function(formula, data) {
  fixest::feols(as.formula(paste(formula, "| decade + county_id")),
                data = data,
                weights = ~areakm2_, 
                cluster = ~county_id)
}

# Decade # county + amazonxdecade interaction
feols_fe_ols3 <- function(formula, data) {
  fixest::feols(as.formula(paste(formula, "| decade + county_id + jungle_yr")),
                data = data,
                weights = ~areakm2_, 
                cluster = ~county_id)
}

# For IV estimates, since the feols (y ~ 1 | ...) form is needed, it is a bit more complex to set up:
# Only decade FE
feols_fe_iv1 <- function(formula, data) {
  # We take advantage of the fact that specr passes the formula argument as
  # "outcome_var ~ independent_var + 1"
  outcome_var <- str_extract(formula, "^.+[:space:]?~") |>
    str_replace_all("[:space:]?~", "")
  
  independent_var <- str_extract(formula, "~[:space:]?.+[:space:]") |> 
    str_replace_all("[[:space:]~+]", "") 
  
  formula2 <- paste(outcome_var, "~ 1 | decade |", independent_var, "~ matlab_instrument")
  
  fixest::feols(as.formula(formula2),
                data = data,
                weights = ~areakm2_, 
                cluster = ~county_id)
}

# Decade + county FE
feols_fe_iv2 <- function(formula, data) {
  outcome_var <- str_extract(formula, "^.+[:space:]?~") |>
    str_replace_all("[:space:]?~", "")
  
  independent_var <- str_extract(formula, "~[:space:]?.+[:space:]") |> 
    str_replace_all("[[:space:]~+]", "") 
  
  formula2 <- paste(outcome_var, "~ 1 | decade + county_id |", independent_var, "~ matlab_instrument")
  
  fixest::feols(as.formula(formula2),
                data = data,
                weights = ~areakm2_, 
                cluster = ~county_id)
}

# Decade # county + amazonxdecade interaction
feols_fe_iv3 <- function(formula, data) {
  outcome_var <- str_extract(formula, "^.+[:space:]?~") |>
    str_replace_all("[:space:]?~", "")
  
  independent_var <- str_extract(formula, "~[:space:]?.+[:space:]") |> 
    str_replace_all("[[:space:]~+]", "") 
  
  formula2 <- paste(outcome_var, "~ 1 | decade + county_id + jungle_yr |", independent_var, "~ matlab_instrument")
  
  fixest::feols(as.formula(formula2),
                data = data,
                weights = ~areakm2_, 
                cluster = ~county_id)
}

# Plot specification curve (see documentation below:)
  # General steps: https://masurp.github.io/specr/index.html
  # Specifying setup with fixed effects: https://masurp.github.io/specr/articles/different-specifications.html 

# Define the parameters of interest to use in fun1 argument of setup()
  # This is necessary because the fixest output returns variables with the
  # prefix "fit_" at the beginning, which then specr() cannot find
  # NOTE: the fix to this error (i.e., the formula below) was carried out with AI
tidy_fixest <- function(x) {
  out <- broom::tidy(x, conf.int = TRUE)
  out$term <- gsub("^fit_", "", out$term)
  out
}

# Change var names for cleaner output
df_brazil <- df_brazil |>
  rename("pct_electrified" = "pct_elect",
         "F_housing_value" = "F_totalrescap_house")

specs <- setup(data = df_brazil,
               x = c("electricity_infrastructure", "pct_electrified"),
               y =c("F_housing_value", "F_hdi", "F_employed_pct", "F_poverty"),
               model = list("Model (1)" = feols_fe_ols1,
                            "Model (2)" = feols_fe_ols2,
                            "Model (3)" = feols_fe_ols3,
                            "Model (4)" = feols_fe_iv1,
                            "Model (5)" = feols_fe_iv2,
                            "Model (6)" = feols_fe_iv3),
               fun1 = tidy_fixest,
               fun2 = NULL)

results <- specr(specs)

# Recode labels after the estimation for cleaner output
results$data <- results$data |>
  mutate(x = case_when(x == "pct_electrified" ~ "Households electrified (%)*",
                       x == "electricity_infrastructure" ~ "Electricity infrastructure",
                       .default = x),
         y = case_when(y == "F_poverty" ~ "Poverty*",
                       y == "F_housing_value" ~ "Housing value",
                       y == "F_hdi" ~ "HDI",
                       y == "F_employed_pct" ~ "Employment (%)*",
                       .default = y)
  )

# Change output order of the models section
model_order <- c("Model (6)",
                 "Model (5)",
                 "Model (4)",
                 "Model (3)",
                 "Model (2)",
                 "Model (1)")

results$data <- results$data |>
  mutate(model = factor(model, levels = model_order))

# Save output
png("output/specification-curve.png", width = 2080, height = 1440, units = "px", res = 300)
plot(results, choices = c("x", "y", "model"))
dev.off()

## specr citation:
# Masur, P. K., & Scharkow, M. (2026). specr: Conducting and 
# Visualizing Specification Curve Analyses (Version 1.1.0).
# https://CRAN.R-project.org/package=specr
