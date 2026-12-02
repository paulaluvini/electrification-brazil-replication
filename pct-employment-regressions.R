#### SCRIPT for running main results with employment percentage as DV ####
  ## Author: Rodrigo Lugo, Paula Luvini
  ## Date: 01.01.2026
  ## Output: OLS/fixed effect regression with employment % as outcome variable
     # (with same specifications as authors)

# Libraries
library(haven) # To read stata .dta file
library(fixest)
library(tidyverse)
library(stringr)
library(tinytex) # Needed for export argument in etable to work
library(pdftools) # Needed for export argument in etable to work

# Creating dataframe # 
df_brazil <- read_dta("./data/Brazil_Electricity_data.dta") |>
  as.data.frame() |>
  rename(county_id = AMC60ID) # County code variable

# Create lead variable for employed_pct
df_brazil <- df_brazil |>   
  arrange(county_id, decade) |> 
  group_by(county_id) |>
  mutate(F_employed_pct = lead(employed_pct)) |>
  ungroup() |>
  as.data.frame()

# Create junglexyear interaction
df_brazil <- df_brazil |>
  mutate(jungle_yr = decade*jungle)

## Running regressions ##
# OLS #
ols1 <- feols(
  F_employed_pct ~electricity_infrastructure | decade, 
  data = df_brazil,
  weights = ~areakm2_, 
  cluster = ~county_id # clustered by county
)

# OLS 2
ols2 <- feols(
  F_employed_pct ~electricity_infrastructure | decade + county_id, 
  data = df_brazil,
  weights = ~areakm2_, 
  cluster = ~county_id
)

# OLS 3
ols3 <- feols(
  F_employed_pct ~electricity_infrastructure | decade + county_id + jungle_yr,
  data = df_brazil,
  weights = ~areakm2_, 
  cluster = ~county_id
)

# IV #
iv1 <- feols(
  F_employed_pct ~ 1 | decade | electricity_infrastructure ~ matlab_instrument,
  # the ~ 1 syntax is necessary for feols to compute; it indicates that there are no exogeneous controls
  data = df_brazil,
  weights = ~areakm2_, 
  cluster = ~county_id 
)

# IV 2
iv2 <- feols(
  F_employed_pct ~ 1 | decade + county_id | electricity_infrastructure ~ matlab_instrument,
  data = df_brazil,
  weights = ~areakm2_, 
  cluster = ~county_id 
)

# IV 3
iv3 <- feols(
  F_employed_pct ~ 1 | decade + county_id + jungle_yr | electricity_infrastructure ~ matlab_instrument,
  data = df_brazil,
  weights = ~areakm2_, 
  cluster = ~county_idx
)

## Exporting results ##

# Set etable dictionary, to change vars name output #
setFixest_dict(c(F_employed_pct = "Percentage of employed population",
                 electricity_infrastructure = "Lagged electricity infrastructure",
                 decade = "Decade", 
                 county_id = "County", 
                 jungle_yr = "Amazon x decade"))


etable(ols1, ols2, ols3, iv1, iv2, iv3,
       fitstat = ~ r2 + f + n,
       style.tex = style.tex("aer", yesNo = "Yes", var.title = "\\midrule",
                             fixef.title = "\\midrule", stats.title = "\\midrule"),
       tex = T,
       export = "output/employment-pct.png")
