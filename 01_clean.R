library(dplyr)
library(tidyr)

raw <- read.csv("data/raw/child-mortality-rates_subnational_nga.csv")

cat("Raw size:", dim(raw), "\n")          
str(raw)

missing <- colSums(is.na(raw))
print(missing[missing > 0])

print(table(raw$Indicator, is.na(raw$CILow)))

print(sapply(raw, function(x) length(unique(x)))[sapply(raw, function(x) length(unique(x))) == 1])

cat("Duplicate indicator-year-location rows:",
    sum(duplicated(raw[c("Indicator", "SurveyYear", "Location")])), "\n")

raw$level <- ifelse(startsWith(raw$CharacteristicLabel, ".."), "State", "Zone")
print(table(raw$SurveyYear, raw$level))

zone_names <- c("North Central", "North East", "North West",
                "South East", "South West", "South South")

core <- c("Under-five mortality rate" = "u5mr",
          "Infant mortality rate"     = "imr",
          "Neonatal mortality rate"   = "nmr",
          "Postneonatal mortality rate" = "pnmr",
          "Child mortality rate"      = "cmr")

states_long <- raw %>%
  filter(level == "State", Indicator %in% names(core)) %>%
  mutate(zone  = zone_names[as.integer(substr(CharacteristicId, 5, 5))],
         ind   = core[Indicator]) %>%
  select(state = Location, zone, year = SurveyYear, ind, Value, CILow, CIHigh)

state <- states_long %>%
  pivot_wider(names_from = ind, values_from = c(Value, CILow, CIHigh)) %>%
  select(state, zone, year,
         u5mr = Value_u5mr, u5mr_low = CILow_u5mr, u5mr_high = CIHigh_u5mr,
         imr = Value_imr, nmr = Value_nmr, pnmr = Value_pnmr, cmr = Value_cmr) %>%
  mutate(
    north_south = ifelse(zone %in% c("North West", "North East", "North Central"),
                         "North", "South"),
    region3 = case_when(zone %in% c("North West", "North East") ~ "Far North (NW + NE)",
                        zone == "North Central" ~ "North Central",
                        TRUE ~ "South (SE + SS + SW)"),
    ci_width = u5mr_high - u5mr_low,
    deaths_newborn  = nmr,                 # first month
    deaths_infant   = pnmr,                # 1-11 months
    deaths_child    = u5mr - imr,          # ages 1-4
    one_in          = round(1000 / u5mr),  # "1 in X children die before 5"
    burden_band = cut(u5mr, c(0, 50, 100, 150, Inf),
                      labels = c("Under 50", "50-99", "100-149", "150+"), right = FALSE)
  ) %>%
  group_by(state) %>% arrange(year, .by_group = TRUE) %>%
  mutate(prev_u5mr = lag(u5mr),
         pct_change_prev = round(100 * (u5mr - prev_u5mr) / prev_u5mr),
         quality_flag = ifelse(!is.na(pct_change_prev) & abs(pct_change_prev) > 50,
                               "Check: implausible jump", "OK")) %>%
  ungroup() %>%
  select(-prev_u5mr)

stopifnot(nrow(state) == 111, !any(is.na(state$zone)))
cat("State table:", dim(state), "\n")
print(table(state$zone) / 3)   # states per zone

zone <- raw %>%
  filter(level == "Zone", Indicator == "Under-five mortality rate",
         !grepl("1990", Location)) %>%          # drop old 4-region 1990 survey
  select(zone = Location, year = SurveyYear, survey = SurveyType,
         u5mr = Value, u5mr_low = CILow, u5mr_high = CIHigh)
stopifnot(nrow(zone) == 36)

change <- state %>%
  filter(year %in% c(2013, 2024)) %>%
  select(state, zone, region3, year, u5mr, u5mr_low, u5mr_high) %>%
  pivot_wider(names_from = year, values_from = c(u5mr, u5mr_low, u5mr_high)) %>%
  mutate(change = u5mr_2024 - u5mr_2013,
         pct_change = round(100 * change / u5mr_2013),
         verdict = case_when(u5mr_high_2024 < u5mr_low_2013 ~ "Improved (clear)",
                             u5mr_low_2024 > u5mr_high_2013 ~ "Worsened (clear)",
                             TRUE ~ "No clear change"))


dim_zone <- data.frame(zone = zone_names) %>%
  mutate(region3 = case_when(zone %in% c("North West", "North East") ~ "Far North (NW + NE)",
                             zone == "North Central" ~ "North Central",
                             TRUE ~ "South (SE + SS + SW)"),
         zone_order = match(zone, c("North West", "North East", "North Central",
                                    "South East", "South South", "South West")))
dim_state <- state %>% distinct(state, zone) %>%
  mutate(map_name = paste0(ifelse(state == "FCT Abuja", "Federal Capital Territory", state),
                           ", Nigeria"))

age <- state %>%
  select(state, year, `Newborn (0-28 days)` = deaths_newborn,
         `Infant (1-11 months)` = deaths_infant, `Child (1-4 years)` = deaths_child) %>%
  pivot_longer(-c(state, year), names_to = "age_group", values_to = "deaths_per_1000") %>%
  mutate(age_order = match(age_group, c("Newborn (0-28 days)", "Infant (1-11 months)",
                                         "Child (1-4 years)")))

write.csv(dim_zone,  "data/clean/dim_zone.csv",  row.names = FALSE)
write.csv(dim_state, "data/clean/dim_state.csv", row.names = FALSE)
write.csv(age,       "data/clean/age_at_death.csv", row.names = FALSE)
write.csv(state,  "data/clean/state_mortality.csv", row.names = FALSE)
write.csv(zone,   "data/clean/zone_trend.csv",      row.names = FALSE)
write.csv(change, "data/clean/state_change_2013_2024.csv", row.names = FALSE)
cat("Saved 3 clean tables.\n")
