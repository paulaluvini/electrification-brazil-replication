#### SCRIPT for the replication of table 2 (descriptives) ####
## Author: Rodrigo Lugo, Paula Luvini
## Date: 15.12.2026
## Output: table 2 (descriptives) as latex code for final paper
## Rationale: originally we did the descriptives code within the presentation 1 rmd. Transferring it here makes it
## more orderly

# Load libraries
library(tidyverse)
library(stargazer)
library(haven)

# Obtain data
df_brazil <- read_dta("./data/Brazil_Electricity_data.dta") |>
  arrange(AMC60ID, decade) |>
  group_by(AMC60ID) |>
  mutate(across(c(pct_elect, totalrescap_house, HDI, HDIlongevity, HDIincome,
                  HDIeducation, econ_active_pct, employed_pct, urbanemployed_pct,
                  ruralemployed_pct, yearsschool, illiteracy, grossincome_pc, hc_pc,
                  migration, live_expect, popdens, urbanpctpop, poverty, Theil,
                  infant_mort, l4edu, runningwater_pcthouses, san_pcthouses,
                  carspcthouses),
                lead, .names = "F_{.col}")) |> # create lead logic
  ungroup()

# Create data set with variables of interest for descriptives (only those used in the original stata 
# file sample and included in the descriptives table)
summary_vars <- c(
  "electricity_infrastructure", "F_pct_elect", "matlab_instrument",
  "F_totalrescap_house",
  "F_HDI",                 
  "F_HDIlongevity",        
  "F_HDIincome",            
  "F_HDIeducation",         
  "F_econ_active_pct", "F_employed_pct", "F_urbanemployed_pct", "F_ruralemployed_pct",
  "F_yearsschool",          
  "F_illiteracy",
  "F_grossincome_pc",       
  "F_hc_pc", "F_migration",
  "F_live_expect",          
  "F_popdens", "F_urbanpctpop",
  "F_poverty",              
  "F_Theil",               
  "F_infant_mort",          
  "F_l4edu",                
  "F_runningwater_pcthouses", "F_san_pcthouses", "F_carspcthouses",
  "landslope"
)

df_descriptives <- df_brazil |> 
  filter(sample == 1) |>
  select(all_of(summary_vars)) |>
  as.data.frame()

# Rename var names for better output
df_descriptives <- df_descriptives |>
  rename(
    "Electricity"                              = electricity_infrastructure,
    "Percent electrified"                      = F_pct_elect,
    "Modeled electricity instrument"           = matlab_instrument,
    "Average value of housing (thousands)"     = F_totalrescap_house,
    "Human development indicator (index)"      = F_HDI,
    "HDI longevity"                            = F_HDIlongevity,
    "HDI salaries"                             = F_HDIincome,
    "HDI education"                            = F_HDIeducation,
    "Percent economically active"              = F_econ_active_pct,
    "Percent employed"                         = F_employed_pct,
    "Urban employment"                         = F_urbanemployed_pct,
    "Rural employment"                         = F_ruralemployed_pct,
    "Years of schooling"                       = F_yearsschool,
    "Illiteracy"                               = F_illiteracy,
    "Salaries per capita"                      = F_grossincome_pc,
    "Human capital per capita"                 = F_hc_pc,
    "New migrants in past five years"          = F_migration,
    "Life expectancy"                          = F_live_expect,
    "Population density"                       = F_popdens,
    "Percent of population in urban areas"     = F_urbanpctpop,
    "Poverty"                                  = F_poverty,
    "Theil index"                              = F_Theil,
    "Infant mortality"                         = F_infant_mort,
    "Less than four years of education"        = F_l4edu,
    "Percent of households with running water" = F_runningwater_pcthouses,
    "Percent of households with sanitation"    = F_san_pcthouses,
    "Percent of households with cars"          = F_carspcthouses,
    "Landslope"                                = landslope
  )

stargazer(df_descriptives, type = "latex", 
          title = "Replication of table 2: descriptives",
          style = "aer")