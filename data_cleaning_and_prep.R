library(tidyverse)
library(lubridate)

# Ladda data 
forsaljning_raw <- read.csv("ecommerce_orders.csv")

#  Dataförståelse

# Visa datasetets storlek
cat("Antal rader:", nrow(forsaljning_raw), "\n")
cat("Antal kolumner:", ncol(forsaljning_raw), "\n")

# Visa variabeltyper
glimpse(forsaljning_raw)

# Sammafattning av data
summary(forsaljning_raw)

# Kontrollera saknade värden
missing_values <- forsaljning_raw %>%
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  pivot_longer(cols = everything(), names_to = "vaiabel", values_to = "antal_NA")

print(missing_values)

# Data städning och förberedelse 

forsaljning_clean <- forsaljning_raw %>%
  select(order_date, city, region, quantity, unit_price, discount_pct, shipping_days, returned) %>%
  mutate(
    city = str_trim(city) %>% str_to_title(),
    region = str_trim(region) %>% str_to_title(),
    order_date = ymd(order_date),
    retur_status = returned == "Yes",
    quantity = replace_na(quantity, as.integer(round(median(quantity, na.rm = TRUE))))
  )

# Skapa nya variabler 

forsaljning_klart <- forsaljning_clean %>%
  mutate(
    netto_forsaljning = quantity * unit_price * (1 - replace_na(discount_pct, 0)),
    
    order_storlek = if_else(netto_forsaljning >= 1000, "Stor", "Liten"),
    
    leverrans_status = case_when(
      is.na(shipping_days) ~ NA_character_,
      shipping_days <= 3 ~ "Snabb",
      TRUE ~ "Långsam"
    ),
    
    pris_kategori = case_when(
      unit_price > 500 ~ "Premium",
      unit_price > 100 ~ "Standard",
      TRUE ~ "Budget"
    )
  ) %>%
  mutate(
    order_storlek = factor(order_storlek, levels = c("Liten", "Stor")),
    leverrans_status = factor(leverrans_status, levels = c("Snabb", "Långsam")),
    pris_kategori = factor(pris_kategori, levels = c("Budget", "Standard", "Premium"))
  )

# Analys

region_analys <- forsaljning_klart %>%
  group_by(region) %>%
  summarize(
    antal_ordrar = n(),
    total_intakt = sum(netto_forsaljning, na.rm = TRUE),
    genomsnitt_frektid = mean(shipping_days, na.rm  = TRUE),
    retur_andel = mean(retur_status, na.rm = TRUE)
  )

print("--- Sammanfattning per region ---")
print(region_analys)

write_csv(forsaljning_klart, "Cleaned_ecommerce_data_final.csv")
