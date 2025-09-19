# Market Analysis

# Setup
library(fredr)
library(dplyr)
library(tidyr)

fredr_set_key("ee8b74421d8006ddb84319de4f8f5817")
fix_month <- function(date) as.Date(format(date, "%Y-%m-01"))
 

# {r Fed Funds Rate, fig.width=10, fig.height=3}
fedfunds_data <- fredr(series_id = "FEDFUNDS") %>%
  select(date, value) %>%
  rename(Date = date, FedFundsRate = value) %>%
  mutate(Date = fix_month(Date)) %>%
  group_by(Date) %>%
  summarise(FedFundsRate = last(na.omit(FedFundsRate))) %>%
  arrange(Date)
fedfunds_data_plot <- fedfunds_data %>% filter(Date >= as.Date("1990-01-01"))


# {r 10-Year Yield, fig.width=10, fig.height=3}
gs10_data <- fredr(series_id = "GS10") %>%
  select(date, value) %>%
  rename(Date = date, GS10 = value) %>%
  mutate(Date = fix_month(Date)) %>%
  group_by(Date) %>%
  summarise(GS10 = last(na.omit(GS10))) %>%
  arrange(Date)
gs10_data_plot <- gs10_data %>% filter(Date >= as.Date("1990-01-01"))


# {r 2-Year Yield, fig.width=10, fig.height=3}
gs2_data <- fredr(series_id = "GS2") %>%
  select(date, value) %>%
  rename(Date = date, GS2 = value) %>%
  mutate(Date = fix_month(Date)) %>%
  group_by(Date) %>%
  summarise(GS2 = last(na.omit(GS2))) %>%
  arrange(Date)
gs2_data_plot <- gs2_data %>% filter(Date >= as.Date("1990-01-01"))


# {r Yield Curve, fig.width=10, fig.height=3}
yc_data <- left_join(gs10_data, gs2_data, by = "Date") %>%
  mutate(YieldCurve = GS10 - GS2)
yc_data_plot <- yc_data %>% filter(Date >= as.Date("1990-01-01"))


# {r CPI YoY, fig.width=10, fig.height=3}
cpiaucsl_data <- fredr(series_id = "CPIAUCSL") %>%
  select(date, value) %>%
  rename(Date = date, CPI = value) %>%
  mutate(Date = fix_month(Date)) %>%
  arrange(Date) %>%
  group_by(Date) %>%
  summarise(CPI = last(na.omit(CPI))) %>%
  mutate(CPI_YoY = (CPI / lag(CPI, 12) - 1) * 100)
cpiaucsl_data_plot <- cpiaucsl_data %>% filter(Date >= as.Date("1990-01-01"))


# {r ICSA, fig.width=10, fig.height=3}
icsa_data <- fredr(series_id = "ICSA") %>%
  select(date, value) %>%
  rename(Date = date, ICSA = value) %>%
  mutate(Date = fix_month(Date)) %>%
  group_by(Date) %>%
  summarise(ICSA = mean(ICSA, na.rm = TRUE)) %>%
  arrange(Date)
icsa_data_plot <- icsa_data %>% filter(Date >= as.Date("1990-01-01"))


# {r Consumer Sentiment, fig.width=10, fig.height=3}
umcsent_data <- fredr(series_id = "UMCSENT") %>%
  select(date, value) %>%
  rename(Date = date, UMCSENT = value) %>%
  mutate(Date = fix_month(Date)) %>%
  group_by(Date) %>%
  summarise(UMCSENT = last(na.omit(UMCSENT))) %>%
  arrange(Date)
umcsent_data_plot <- umcsent_data %>% filter(Date >= as.Date("1990-01-01"))
 

# {r VIX, fig.width=10, fig.height=3}
vixcls_data <- fredr(series_id = "VIXCLS") %>%
  select(date, value) %>%
  rename(Date = date, VIXCLS = value) %>%
  filter(!is.na(VIXCLS)) %>%
  mutate(Date = fix_month(Date)) %>%
  group_by(Date) %>%
  summarise(VIXCLS = mean(VIXCLS, na.rm = TRUE)) %>%
  arrange(Date)
vixcls_data_plot <- vixcls_data %>% filter(Date >= as.Date("1990-01-01"))
 

# {r Stock Indices, fig.width=10, fig.height=4}
sp500_data <- fredr(series_id = "SP500", frequency = "m") %>%
  select(date, value) %>%
  rename(Date = date, SP500 = value)
djia_data <- fredr(series_id = "DJIA", frequency = "m") %>%
  select(date, value) %>%
  rename(Date = date, DJIA = value)
nasdaq_data <- fredr(series_id = "NASDAQCOM", frequency = "m") %>%
  select(date, value) %>%
  rename(Date = date, NASDAQ = value)
all_indices <- full_join(sp500_data, djia_data, by = "Date") %>%
  full_join(nasdaq_data, by = "Date") %>%
  arrange(Date) %>%
  fill(SP500, DJIA, NASDAQ, .direction = "down") %>%
  filter(!is.na(SP500), !is.na(DJIA), !is.na(NASDAQ))
all_indices_plot <- all_indices %>% filter(Date >= as.Date("1990-01-01"))
 

# {r Composite Index, fig.width=10, fig.height=4}
composite_indices <- full_join(sp500_data, djia_data, by = "Date") %>%
  full_join(nasdaq_data, by = "Date") %>%
  arrange(Date) %>%
  fill(SP500, DJIA, NASDAQ, .direction = "down") %>%
  filter(!is.na(SP500), !is.na(DJIA), !is.na(NASDAQ)) %>%
  mutate(
    SP500_scaled = SP500 / first(SP500),
    DJIA_scaled = DJIA / first(DJIA),
    NASDAQ_scaled = NASDAQ / first(NASDAQ),
    Composite = (SP500_scaled + DJIA_scaled + NASDAQ_scaled) / 3
  )
composite_indices_plot <- composite_indices %>% filter(Date >= as.Date("1990-01-01"))
 

# {r Sahm Rule, fig.width=10, fig.height=3}
sahm_data <- fredr(series_id = "SAHMREALTIME") %>%
  select(date, value) %>%
  rename(Date = date, SAHMREALTIME = value) %>%
  mutate(Date = fix_month(Date)) %>%
  group_by(Date) %>%
  summarise(SAHMREALTIME = last(na.omit(SAHMREALTIME))) %>%
  arrange(Date)
sahm_data_plot <- sahm_data %>% filter(Date >= as.Date("1990-01-01"))
