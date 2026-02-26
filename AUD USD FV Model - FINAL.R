rm(list=ls())

library(readrba)
library(readabs)
library(blscrapeR)
library(censusapi)
library(tidyverse)
library(lubridate)
library(quantmod)
library(zoo)
library(readxl)

# --- AUD/USD FAIR VALUE MODEL (EXTENDED) ---
library(readrba); library(readabs); library(tidyverse)
library(lubridate); library(quantmod); library(zoo)

# 1. DATA INGESTION
# AUD/USD & Commodities
aud_usd <- read_rba(series_id = "FXRUSD") %>% select(date, aud_usd = value)
commodities <- read_rba(table_no = "I2") %>% 
  filter(series == "Bulk commodities prices – US$") %>% 
  select(date, commodities_index = value)

# AU Rates & CPI (Splicing Monthly/Quarterly)
au_rates <- read_rba(series_id = "FCMYGBAG2D") %>% select(date, au_2y_yield = value)

# au_cpi_raw <- read_abs("6401.0", check_local = FALSE) %>% 
#   filter(series_id == "A2325846C") %>% select(date, cpi_index = value)
# 
# au_cpi_monthly <- data.frame(date = seq(min(au_cpi_raw$date), as.Date("2026-01-01"), by = "month")) %>%
#   left_join(au_cpi_raw, by = "date") %>%
#   mutate(au_cpi_index = na.approx(cpi_index, rule = 2))

au_cpi_monthly <- read_xlsx("C:/Users/anthony.malouf_ebury/Documents/headline_converted.xlsx") %>% 
  select(1,6) %>% 
  rename(au_cpi_index = Final_Extended_Monthly)


# US Data (FRED)
symbols <- c("CPIAUCSL", "DGS2", "VIXCLS", "DEXCHUS")
getSymbols(symbols, src = "FRED", auto.assign = TRUE)

us_data <- map(symbols, ~{
  df <- data.frame(date = index(get(.)), value = coredata(get(.)))
  colnames(df) <- c("date", .)
  return(df)
}) %>% reduce(full_join, by = "date")

# 2. DATA PROCESSING & MERGING
model_data <- aud_usd %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>% summarise(aud_usd = mean(aud_usd, na.rm = TRUE)) %>%
  left_join(commodities %>% mutate(date = floor_date(date, "month")), by = "date") %>%
  left_join(au_rates %>% mutate(date = floor_date(date, "month")) %>% group_by(date) %>% 
              summarise(au_2y_yield = mean(au_2y_yield, na.rm = TRUE)), by = "date") %>%
  left_join(au_cpi_monthly, by = "date") %>%
  left_join(us_data %>% mutate(date = floor_date(date, "month")) %>% group_by(date) %>%
              summarise(across(everything(), \(x) mean(x, na.rm = TRUE))), by = "date") %>%
  filter(date >= "2010-01-01") %>%
  mutate(across(where(is.numeric), \(x) na.approx(x, rule = 2))) # Interpolate gaps

# Normalize CPI and Create Factors
au_base <- model_data$au_cpi_index[1]; us_base <- model_data$CPIAUCSL[1]

model_data <- model_data %>%
  mutate(
    rate_diff       = au_2y_yield - DGS2,
    log_commodities = log(commodities_index),
    log_ppp         = log((au_cpi_index/au_base)*100 / (CPIAUCSL/us_base)*100),
    log_vix         = log(VIXCLS),
    log_usd_cny     = log(DEXCHUS)
  ) %>% drop_na() %>% 
  filter(date < "2026-02-01") 

# 3. RUN MODEL
extended_model <- lm(aud_usd ~ rate_diff + log_commodities + log_ppp + log_vix + log_usd_cny, data = model_data)
sigma <- sd(resid(extended_model))

model_data <- model_data %>%
  mutate(
    fair_value = predict(extended_model, .),
    upper_2sd = fair_value + (2 * sigma),
    lower_2sd = fair_value - (2 * sigma),
    upper_1sd = fair_value + sigma,
    lower_1sd = fair_value - sigma
  )

# 4. VISUALIZATION
ggplot(model_data, aes(x = date)) +
  geom_ribbon(aes(ymin = lower_2sd, ymax = upper_2sd), fill = "grey90", alpha = 0.5) +
  geom_ribbon(aes(ymin = lower_1sd, ymax = upper_1sd), fill = "grey80", alpha = 0.6) +
  geom_line(aes(y = fair_value), color = "#c0392b", linetype = "dashed") +
  geom_line(aes(y = aud_usd), color = "#2c3e50", size = 1) +
  labs(title = "AUD/USD Fair Value Model", subtitle = "Drivers: Rates, Commodities, PPP, VIX, CNY",
       y = "AUD/USD", x = NULL, caption = "Solid = Actual | Dashed = Fair Value") +
  theme_minimal()
