library(tidyverse)
library(tidytable)
library(gtsummary)

source(here::here("functions.R"))
theme_gtsummary_language(
  language = "en",
  big.mark = "'",
  decimal.mark = "."
)

pat <- read_shcs("pat.dta")
tailor <- read_shcs("tailor.dta")
fup <- read_shcs("fup.dta")
stop <- read_shcs("stop.dta")
lab <- read_shcs("lab.dta")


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
         screen_cat = case_when(riskgroup == "MSM" ~ "MSM", 
                                sex == 2 & genetic_sex == 1 ~ "Trans women", 
                                TRUE ~ "Other")) |> 
  # Eligibility
  mutate(elig = case_when(screen_cat %in% c("MSM", "Trans women") & age >= 35 ~ 1, 
                          screen_cat == "Other" & age >= 45 ~ 1, 
                          TRUE ~ 0))


dat |> 
  filter(fupdate >= lubridate::dmy("01.04.2007")) |> 
  filter(elig == 1) |> 
  count_pct(anal_cancer, name = "n_fups")

# anal_cancer     n_fups   pct
# <chr>           <int>   <dbl>
# 1 no          123634   53.1  
# 2 unknown        752    0.323
# 3 yes          11535    4.96 
# 4 NA           96811   41.6 
  
dat |> 
  filter(fupdate >= lubridate::dmy("01.04.2007")) |> 
  filter(elig == 1) |> 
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
  filter(fupdate >= lubridate::dmy("01.04.2007")) |> 
  filter(elig == 1) |> 
  group_by(id) |> 
  summarise(screen = any(anal_cancer == "yes", na.rm = TRUE)) |> 
  count_pct(screen)

# # A tidytable: 2 × 3
#  screen      n   pct
#   <lgl>  <int> <dbl>
# 1 FALSE   8187  66.5
# 2 TRUE    4120  33.5


dat |> 
  filter(fupdate >= lubridate::dmy("01.04.2007")) |> 
  filter(elig == 1) |> 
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
  filter(fupdate >= lubridate::dmy("01.01.2017")) |> 
  filter(elig == 1) |> 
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
  filter(fupdate >= lubridate::dmy("01.01.2017")) |> 
  filter(elig == 1) |> 
  arrange(id, desc(fupdate)) |> 
  mutate(screened = any(anal_cancer == "yes", na.rm = TRUE), .by = id) |> 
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


# All
chart |> 
  count(center, biel, screened) |> 
  mutate(p = n/sum(n)*100, .by = c(center, biel))

# # A tidytable: 6 × 5
# center  biel screened     n     p
#    <dbl> <dbl> <lgl>    <int> <dbl>
# 1     30     0 FALSE      719  57.5
# 2     30     0 TRUE       532  42.5
# 3     30     1 FALSE      121  73.8
# 4     30     1 TRUE        43  26.2
# 5     40     0 FALSE      390  72.8
# 6     40     0 TRUE       146  27.2


cd4_rna <- lab |> 
  arrange(id, desc(labdate)) |> 
  summarise(nadir_cd4 = min(cd4, na.rm = TRUE),
            max_rna = max(rna, na.rm = TRUE), 
            last_cd4 = first(cd4), 
            last_rna = first(rna), .by = id)

dat <- dat |> 
  left_join(cd4_rna, by = "id")


screen_stat <- dat |> 
  filter(fupdate >= lubridate::dmy("01.01.2017")) |>
  filter(elig == 1) |> 
  group_by(id) %>%
  summarise(
    ever_screened = any(anal_cancer == "yes", na.rm = TRUE),
    anal_cancer_meth_latest = dplyr::last(
      anal_cancer_meth,
      order_by = fupdate,
      na_rm = TRUE,
      default = NA_real_
    ),
    .groups = "drop"
  ) %>%
  mutate(
    ever_screened = factor(
      ever_screened,
      levels = c(FALSE, TRUE),
      labels = c("no", "yes")
    ),
    anal_cancer_meth_latest = factor(
      anal_cancer_meth_latest,
      levels = c(1, 2, 3),
      labels = c(
        "Cytology",
        "Anoscopy",
        "Cytology & Anoscopy"
      )
    )
  )


baseline_dat <- dat |> 
  filter(fupdate >= lubridate::dmy("01.01.2017")) |> 
  filter(elig == 1) |> 
  arrange(id, desc(fupdate)) |> 
  slice_head(1, .by = id) |> 
  left_join(screen_stat) |> 
  mutate(riskgroup = if_else(riskgroup %in% c("BLOOD", "OTHER", "PERINAT", "UKNOWN"), 
                             "OTHER", riskgroup)) |> 
  mutate(female = sex == 2, 
         log_max_rna = log(max_rna))


baseline_table <- baseline_dat |> 
  select(
    ever_screened,
    age,
    female,
    riskgroup,
    screen_cat,
    nadir_cd4,
    log_max_rna,
    last_cd4,
    last_rna,
    anal_cancer_meth_latest
  ) %>%
  tbl_summary(
    by = ever_screened,
    statistic = list(
      all_continuous() ~ "{median} ({p25}, {p75})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    digits = list(
      all_continuous() ~ 0,
      all_categorical() ~ 0
    ),
    missing = "ifany",
    missing_text = "Missing",
    label = list(
      age ~ "Median age, years (IQR)",
      female ~ "Female",
      riskgroup ~ "HIV transmission risk group",
      screen_cat ~ "Screening risk group",
      nadir_cd4 ~ "Median CD4 nadir, cells/µL (IQR)",
      log_max_rna ~ "Median RNA, log cp/mL (IQR)",
      last_cd4 ~ "Median latest CD4, cells/µL (IQR)",
      last_rna ~ "Median latest HIV VL, cp/mL (IQR)",
      anal_cancer_meth_latest ~ "Most recent screening method"
    )
  ) %>%
  add_overall(last = TRUE) %>%
  bold_labels() %>%
  modify_header(
    label ~ "**Characteristic**",
    stat_1 ~ "**Never screened**, N = {n}",
    stat_2 ~ "**Ever screened**, N = {n}",
    stat_0 ~ "**Overall**, N = {n}"
  ) |> 
  modify_footnote(
    all_stat_cols() ~ NA
  )

baseline_table

baseline_table %>%
  as_flex_table() %>%
  flextable::save_as_docx(path = "tables/00-baseline_table.docx")
