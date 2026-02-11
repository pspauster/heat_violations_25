library(tidyverse)
library(zoo)
library(slider)

#https://dmmr.nyc.gov/city-services/promoting-viable-communities-and-neighborhoods/housing-preservation-and-development/2644
hhw_mmr <- read_csv("indicator-35967 (1).csv")

mmr_clean <- hhw_mmr %>%
  pivot_longer(
    cols = starts_with("FFY"),
    names_to = "fiscal_year",
    values_to = "unique_problems"
  ) %>%
  mutate(
    # extract the two digits after FFY and make it 20XX
    fiscal_year = str_extract(fiscal_year, "\\d{2}") %>% as.integer() %>% (`+`)(2000)
  ) %>% 
  select(fiscal_year, unique_problems)

#Heat violations: ORDER NUMBERS “666”, “664”, “966”, “964”

url <- URLencode(paste0(
  "https://data.cityofnewyork.us/resource/wvxf-dwi5.csv?",
  "$where=inspectiondate >= '2016-01-01T00:00:00' AND ordernumber IN ('666','664','966','964')&",
  "$limit=1000000"
))

heat_violations <- read_csv(url)

viols_sum_fy <- heat_violations %>% 
  mutate(
    fiscal_year = year(inspectiondate) + if_else(month(inspectiondate) >= 7, 1, 0)
  ) %>% 
  group_by(fiscal_year) %>% 
  summarize(num_viols = n())


url_complaints <- URLencode(paste0(
  "https://data.cityofnewyork.us/resource/ygpa-z7cr.csv?",
  "$where=received_date >= '2016-01-01T00:00:00' AND major_category='HEAT/HOT WATER'&",
  "$limit=5000000"
))

heat_complaints <- read_csv(url_complaints)

heat_complaints %>% group_by(received_date>=as.Date("2025-10-01")) %>% 
  summarize(n())

heat_comp_fy <- heat_complaints %>% 
  mutate(
    fiscal_year = year(received_date) + if_else(month(received_date) >= 7, 1, 0)
  ) %>% 
  group_by(fiscal_year) %>% 
  summarize(num_complaints = n(),
            heat_only = sum(str_detect(problem_code, "NO HEAT"))) %>% 
  filter(fiscal_year<2026)

heat_comp_nta <- heat_complaints %>% 
  mutate(
    fiscal_year = year(received_date) + if_else(month(received_date) >= 7, 1, 0)
  ) %>% 
  filter(fiscal_year==2025) %>% 
  group_by(nta) %>% 
  summarize(heat_complaints = sum(str_detect(problem_code, "NO HEAT")))

write_csv(heat_comp_nta, "dw_map.csv")

url_311 <- URLencode(paste0(
  "https://data.cityofnewyork.us/resource/erm2-nwe9.csv?",
  "$where=created_date >= '2016-01-01T00:00:00' ",
  "AND complaint_type IN('Heat/Hot Water','HEAT/HOT WATER')",
  "AND agency = 'HPD'&",
  "$order=created_date ASC&",
  "$limit=7000000"
))

url_311_old <- URLencode(paste0(
  "https://data.cityofnewyork.us/resource/76ig-c548.csv?",
  "$where=created_date >= '2010-01-01T00:00:00' ",
  "AND complaint_type IN('Heat/Hot Water','HEAT/HOT WATER')",
  "AND agency = 'HPD'&",
  "$order=created_date ASC&",
  "$limit=100000000"
))
heat_311_old <- read_csv(url_311_old)
heat_311_new <- read_csv(url_311)
heat_311 <- bind_rows(heat_311_old, heat_311_new)

heat_311 %>% count(last_season=created_date>=as.Date("2024-10-01")&created_date<=as.Date("2025-01-28"))

heat_311 %>% count(last_season=created_date>=as.Date("2024-10-01")&created_date<=as.Date("2025-05-31"),
                      this_season=created_date>=as.Date("2025-10-01"))

heat_311 %>% group_by(created_date>=as.Date("2026-01-20")) %>% 
  summarize(n())

lehrer_stats <- heat_311 %>% mutate(month = month(created_date),
                    year = as.character(year(created_date)),
                    monthyear = floor_date(created_date, "month"))

months <- lehrer_stats %>% group_by(month, year) %>% summarize(calls = n()) %>% 
  filter(month %in% c(1:5, 10:12)) %>% 
  mutate(monthname = month(month, label = T),
         y=1)

months %>% write_csv("months_chart.csv")

rolling_date <- heat_311 %>% 
  group_by(date = floor_date(created_date, "day")) %>% 
  summarize(calls = n()) %>% 
  arrange(date) %>% 
  mutate(
    calls_7day = slider::slide_dbl(
      calls,
      sum,
      .before = 6,   # include current day + previous 6
      .complete = TRUE
    )
  ) %>%
  filter(!is.na(calls_7day)) %>%
  mutate(
    period_start = date - days(6),
    period_end   = date
  )


recent <- heat_311 %>% filter(created_date >= as.Date("2026-01-17"))

recent_addresses <- recent %>% group_by(incident_address) %>% 
  summarize(number = n(),
            open = sum(status == "Open"))

recent %>% group_by(floor_date(created_date, "day")) %>% 
  summarize(complaints = n()) %>% 
  write_csv("daily_chart.csv")
  

weeks <- zoo::rollsum(rolling_date$calls, k=7, fill = NA)

heat_311_fy <- heat_311 %>% 
  mutate(
    fiscal_year = year(created_date) + if_else(month(created_date) >= 7, 1, 0)
  ) %>% 
  group_by(fiscal_year) %>% 
  summarize(num_calls = n()) %>% 
  filter(fiscal_year < 2026)

all <- left_join(heat_311_fy, heat_comp_fy, by = "fiscal_year") %>% 
  left_join(mmr_clean, by = "fiscal_year") %>% 
  left_join(viols_sum_fy, by = "fiscal_year")

all %>% write_csv("for_dw.csv")

nta_stats <- read_csv("https://data.cityofnewyork.us/resource/swpk-hqdp.csv")
