library(tidyverse)
library(tidytable)

source(here::here("functions.R"))


pat <- read_shcs("pat.dta")
tailor <- read_shcs("tailor.dta")
fup <- read_shcs("fup.dta")
stop <- read_shcs("stop.dta")


dat <- fup |> 
  select(id, fupdate, starts_with("anal_cancer"), center, source, physician) |> 
  left_join(tailor |> select(id, sex, born, riskgroup)) |> 
  left_join(pat |> select(id, sex, genetic_sex))


# Select people: 
# - MSM or transwomen above 35
# - All other above 45

dat <- dat |> 
  arrange(id, fupdate) |> 
  mutate(anal_cancer = case_when(anal_cancer == 0 ~ "no", 
                                 anal_cancer == 1 ~ "yes", 
                                 anal_cancer == 9 ~ "unknown",
                                 is.na(anal_cancer) ~ NA_character_)) |> 
  # Categories
  mutate(age = lubridate::year(fupdate) - born, 
         screen_cat = case_when(riskgroup == "MSM" ~ "msm", 
                                sex == 2 & genetic_sex == 1 ~ "tw", 
                                TRUE ~ "other")) |> 
  # Eligibility
  mutate(elig = case_when(screen_cat %in% c("msm", "tw") & age >= 35 ~ 1, 
                          screen_cat == "other" & age >= 45 ~ 1, 
                          TRUE ~ 0))


dat |> 
  filter(elig == 1) |> 
  filter(fupdate >= lubridate::dmy("01.04.2007")) |> 
  count_pct(anal_cancer, name = "n_fups")

# anal_cancer     n_fups   pct
# <chr>           <int>   <dbl>
# 1 no          123634   53.1  
# 2 unknown        752    0.323
# 3 yes          11535    4.96 
# 4 NA           96811   41.6 
  
dat |> 
  filter(elig == 1) |> 
  filter(fupdate >= lubridate::dmy("01.04.2007")) |> 
  group_by(id, center) |> 
  summarise(screen = any(anal_cancer == "yes", na.rm = TRUE)) |> 
  group_by(center) |> 
  summarise(n = n(), 
            screened = sum(screen == TRUE)) |> 
  mutate(proportion = screened/n * 100)
  
# # A tidytable: 7 × 4
#   center          n screened proportion
#   <dbl>       <int>    <int>      <dbl>
# 1     10       4616     1838       39.8
# 2     20       1543      425       27.5
# 3     30       1716      599       34.9
# 4     40       1631      431       26.4
# 5     50       1957      504       25.8
# 6     60        473      137       29.0
# 7     70        794      231       29.1
         
dat |> 
  filter(elig == 1) |> 
  filter(fupdate >= lubridate::dmy("01.04.2007")) |> 
  group_by(id) |> 
  summarise(screen = any(anal_cancer == "yes", na.rm = TRUE)) |> 
  count_pct(screen)

# # A tidytable: 2 × 3
#  screen      n   pct
#   <lgl>  <int> <dbl>
# 1 FALSE   8187  66.5
# 2 TRUE    4120  33.5


dat |> 
  filter(elig == 1) |> 
  filter(fupdate >= lubridate::dmy("01.04.2007")) |> 
  mutate(year = lubridate::year(fupdate)) |> 
  group_by(year, id) |>
  summarise(
    screen = any(anal_cancer == "yes", na.rm = TRUE),
    .groups = "drop"
  ) |> 
  summarise(
    screened = mean(screen),
    .by = year
  ) |> 
  ggplot(aes(x = year, y = screened)) +
  geom_col() + 
  scale_y_continuous(labels = scales::percent) +
  scale_x_continuous(breaks = seq(2007, 2026, 1)) + 
  labs(x = "\nYear", 
         y = "Propotion of FUPs with screening\n") + 
  theme_light(base_family = "Roboto")


  
dat |> 
  filter(elig == 1) |> 
  filter(fupdate >= lubridate::dmy("01.01.2017")) |> 
  arrange(id, desc(fupdate)) |> 
  slice(1, .by = id) |> 
  count(center, source) |> 
  mutate(
    center = case_when(
      center == 10 ~ "Zuerich",
      center == 20 ~ "Basel",
      center == 30 ~ "Bern",
      center == 40 ~ "Geneva",
      center == 50 ~ "Lausanne",
      center == 60 ~ "Lugano",
      center == 70 ~ "Sankt Gallen",
      TRUE ~ NA_character_
    )
  ) |> 
  mutate(
    source = case_when(
      source == 1 ~ "Cohort center",
      source == 2 ~ "Other outpatient clinic or hospital",
      source == 3 ~ "Private physician",
      source == 4 ~ "Other",
      TRUE ~ NA_character_
    )
  )


# # A tidytable: 19 × 3
# center           source                                    n
# <chr>            <chr>                                 <int>
# 1 Zuerich        Cohort center                          1858
# 2 Zuerich        Other outpatient clinic or hospital     350
# 3 Zuerich        Private physician                      1579
# 4 Basel          Cohort center                           655
# 5 Basel          Other outpatient clinic or hospital     413
# 6 Basel          Private physician                       221
# 7 Bern           Cohort center                           745
# 8 Bern           Other outpatient clinic or hospital     356
# 9 Bern           Private physician                       314
# 10 Geneva        Cohort center                           536
# 11 Geneva        Private physician                       787
# 12 Lausanne      Cohort center                           904
# 13 Lausanne      Other outpatient clinic or hospital      38
# 14 Lausanne      Private physician                       751
# 15 Lugano        Cohort center                           183
# 16 Lugano        Other outpatient clinic or hospital     118
# 17 Lugano        Private physician                        90
# 18 Sankt Gallen  Cohort center                           573
# 19 Sankt Gallen  Other outpatient clinic or hospital     111


bieler <- c("Beguelin_Biel", 
            "Fuehrer",
            "Lippmann",
            "Scherz") 



chart <- dat |> 
  filter(elig == 1) |> 
  filter(fupdate >= lubridate::dmy("01.01.2017")) |> 
  arrange(id, desc(fupdate)) |> 
  slice(1, .by = id) |> 
  mutate(biel = if_else(center == 30 & source == 2 & physician %in% bieler, 1, 0)) |> 
  filter(center == 30 | center == 40 & (source == 1 | biel == 1)) 

# All
chart |> 
  count(center, biel)

# # A tidytable: 3 × 3
#   center  biel     n
#    <dbl> <dbl> <int>
#      30     0   1251
#      30     1    164
#      40     0    536


# Remove those who are lost to FUP
chart |> filter(!(id %in% stop$id)) |> 
  count(center, biel)

# # A tidytable: 3 × 3
#    center   biel     n
#     <dbl>  <dbl>  <int>
# 1     30       0    980
# 2     30       1    124
# 3     40       0    407

