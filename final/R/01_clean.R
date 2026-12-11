# 01_clean.R -- pull and clean GSS 2014-2024 for the institutional-confidence analysis
suppressMessages({
  library(gssr); library(haven); library(dplyr)
})

waves <- c(2014, 2016, 2018, 2021, 2022, 2024)

data(gss_all)
raw <- gss_all |>
  filter(year %in% waves) |>
  select(year, id, consci, conmedic, conbus, conclerg, partyid, degree,
         age, sex, race, hispanic, region, mode, ballot,
         vpsu, vstrat, wtssnrps) |>
  zap_missing() |>            # tagged NA codes (iap, dk, skipped on web, ...) -> NA
  zap_labels()
rm(gss_all)

conf_lab <- c("Hardly any", "Only some", "A great deal")

d <- raw |>
  mutate(
    across(c(consci, conmedic, conbus, conclerg),
           ~ factor(4 - .x, levels = 1:3, labels = conf_lab, ordered = TRUE),
           .names = "{.col}_ord"),
    across(c(consci, conmedic, conbus, conclerg),
           ~ as.integer(.x == 1), .names = "{.col}_hi"),
    period = factor(case_when(year <= 2018 ~ "Pre (2014-18)",
                              year <= 2022 ~ "Acute (2021-22)",
                              TRUE         ~ "Post (2024)"),
                    levels = c("Pre (2014-18)", "Acute (2021-22)", "Post (2024)")),
    # leaners grouped with their party; "other party" (7) dropped
    party = factor(case_when(partyid %in% 0:2 ~ "Democrat",
                             partyid == 3     ~ "Independent",
                             partyid %in% 4:6 ~ "Republican"),
                   levels = c("Democrat", "Independent", "Republican")),
    # strict coding (leaners = Independent) for a sensitivity check
    party_strict = factor(case_when(partyid %in% 0:1 ~ "Democrat",
                                    partyid %in% 2:4 ~ "Independent",
                                    partyid %in% 5:6 ~ "Republican"),
                          levels = c("Democrat", "Independent", "Republican")),
    degree5 = factor(degree, levels = 0:4,
                     labels = c("<HS", "HS", "Associate", "Bachelor", "Graduate")),
    college = factor(ifelse(degree >= 3, "BA+", "No BA"), levels = c("No BA", "BA+")),
    age = ifelse(age >= 89, 89, age),
    female = as.integer(sex == 2),
    raceeth = factor(case_when(hispanic %in% 2:5 ~ "Hispanic",
                               race == 1 ~ "White",
                               race == 2 ~ "Black",
                               race == 3 ~ "Other"),
                     levels = c("White", "Black", "Hispanic", "Other")),
    # gssr 0.9 carries the 4 census regions
    region = factor(region, levels = 1:4,
                    labels = c("Northeast", "Midwest", "South", "West")),
    mode3 = factor(case_when(mode == 1 ~ "In-person",
                             mode == 2 ~ "Phone",
                             mode %in% 3:4 ~ "Web/multimode"),
                   levels = c("In-person", "Phone", "Web/multimode")),
    # strata codes are reused across years -> make them year-specific
    stratum = year * 10000 + vstrat,
    psu     = stratum * 10 + vpsu,
    year_f  = factor(year)
  )

saveRDS(d, "data/gss_clean.rds")

# ---- nonresponse diagnostics -----------------------------------------------
asked <- d |> mutate(any_conf = !is.na(consci) | !is.na(conmedic) |
                                 !is.na(conbus) | !is.na(conclerg))
cat("Share with any confidence item, by year x ballot:\n")
print(round(with(asked, tapply(any_conf, list(year, ballot), mean)), 2))

covs <- c("party", "college", "age", "female", "raceeth", "region", "mode3")
cat("\nItem missingness among confidence-module respondents (%):\n")
print(asked |> filter(any_conf) |> group_by(year) |>
        summarise(across(c(consci, conmedic, conbus, conclerg, all_of(covs)),
                         ~ round(100 * mean(is.na(.x)), 1))) |> as.data.frame())
