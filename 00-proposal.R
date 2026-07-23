library(tidyverse)
library(tidytable)

source(here::here("functions.R"))


pat <- read_shcs("pat.dta")
tailor <- read_shcs("tailor.dta")
fup <- read_shcs("fup.dta")


dat <- fup |> 
  select(id, fupdate, starts_with("anal_cancer"), center, source) |> 
  left_join(tailor |> select(id, sex, born, riskgroup)) |> 
  left_join(pat |> select(id, sex, genetic_sex))


# Select people: 
# - MSM or transwomen above 35
# - All other above 45

dat |> 
  mutate(age = lubridate::year(fupdate) - born, 
         screen_cat = case_when(riskgroup == "MSM" ~ "msm", 
                                )
