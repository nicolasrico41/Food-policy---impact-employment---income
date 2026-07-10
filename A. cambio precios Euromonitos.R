rm(list=ls())

packageList<-c("tidyverse", "stringr", "RCurl", "glue","rgeos","readr","ggrepel",
               "haven","raster","rgdal","survey", "readxl", "gridExtra","xlsx",
               "XLConnect", "scales","colorspace", "broom","janitor","rlang",
               "samplingbook", "sf", "openxlsx", "RSQLite", "DBI", "networkD3",
               "ggalluvial", "ggplot2", "skimr", "lubridate", "svglite", "httr",
               "jsonlite", "purrr","robotstxt", "XML", "ggdensity", "gganimate",
               "ggpubr", "forecast", "tsibble", "timetk", "broom", "zoo",
               "synthdid", "glue", "pracma", "BMisc", "knitr", "fixest", "tidyxl")
lapply(packageList,require,character.only=TRUE)
set.seed(123456)
## Traer base de datos ----

path <- "C:/Users/jrico/OneDrive - Universidad del rosario/Carpeta 2 Food Policy/Datos_procesados/Euromonitor"

# Cargar datos ----

euro <- openxlsx::read.xlsx(
  glue("{path}/volumenes.xlsx"),
  sheet = "Statistics Data",
  rows =  6:30,
  cols = 1:10
)

# Análisis de datos ----

euro <- euro %>% 
  dplyr::filter(
    !Category %in% c("Ice Cream", "Soft Drinks")
  ) %>% 
  dplyr::mutate(
    type_food = case_when(
      Category %in% c("Bottled Water", "Carbonates", "Concentrates",
                      "Juice", "RTD Coffee", "RTD Tea",
                      "Energy Drinks", "Sports Drinks",
                      "Asian Speciality Drinks")                        ~ "Beverages",
      Category %in% c("Butter and Spreads", "Cheese",
                      "Drinking Milk Products",
                      "Yoghurt and Sour Milk Products", "Other Dairy",
                      "Baked Goods", "Breakfast Cereals",
                      "Processed Fruit and Vegetables",
                      "Processed Meat, Seafood and Alternatives to Meat",
                      "Rice, Pasta and Noodles", "Confectionery",
                      "Savoury Snacks")                                  ~ "Food",
      TRUE ~ NA_character_
    ),
    affected = case_when(
      # Bebidas: afectadas por BSA e impuesto a ultraprocesados
      Category %in% c("Carbonates", "Juice", "RTD Coffee", "RTD Tea",
                      "Energy Drinks", "Sports Drinks",
                      "Asian Speciality Drinks")                        ~ "Affected",
      # Bebidas: no afectadas (sin azúcar añadida ni ultraprocesado)
      Category %in% c("Bottled Water", "Concentrates")                 ~ "Less affected",
      # Alimentos: afectados por etiquetado e impuesto a ultraprocesados
      Category %in% c("Baked Goods", "Breakfast Cereals",
                      "Confectionery", "Savoury Snacks",
                      "Yoghurt and Sour Milk Products",
                      "Butter and Spreads",
                      "Processed Meat, Seafood and Alternatives to Meat") ~ "Affected",
      # Alimentos: menos afectados (mínimamente procesados o sin sellos típicos)
      Category %in% c("Drinking Milk Products", "Cheese",
                      "Other Dairy",
                      "Processed Fruit and Vegetables",
                      "Rice, Pasta and Noodles")                        ~ "Less affected",
      TRUE ~ NA_character_
    )
  )

# Gráfica de tendencia ----

grafico_tendencia <- euro %>%
  mutate(
    grupo = case_when(
      type_food == "Beverages" & affected == "Affected"      ~ "Beverages — Affected",
      type_food == "Beverages" & affected == "Less affected" ~ "Beverages — Less affected",
      type_food == "Food"      & affected == "Affected"      ~ "Food — Affected",
      type_food == "Food"      & affected == "Less affected" ~ "Food — Less affected",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(grupo)) %>%
  pivot_longer(cols = `2020`:`2025`,
               names_to  = "year",
               values_to = "share") %>%
  mutate(year  = as.integer(year),
         share = as.numeric(share)) %>%
  filter(!is.na(share)) %>%
  group_by(grupo, year) %>%
  summarise(avg_share = mean(share, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x = year, y = avg_share, color = grupo)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  scale_color_manual(values = c(
    "Carnonated sodas"      = "#B2182B",
    "Other beverages" = "#FC8D59",
    "Junk food"           = "#2171B5",
    "Other food"      = "#92C5DE"
  )) +
  scale_x_continuous(breaks = 2020:2025) +
  labs(
    x     = NULL,
    y     = "Avg. market vol",
    color = NULL
  ) +
  scale_y_continuous(
    labels = label_number(
      big.mark = ",",
      decimal.mark = "."
    )
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 10),
    legend.text = element_text(size = 12),
    axis.title.x = element_text(size = 10)
  )

ggsave(
  glue("{path}/grafico_tendencia_latam_volumen.pdf"),
  grafico_tendencia,
  width = 10,
  height = 6,
  dpi = 300
)

# Normalizado en 2020

graf_normalizado <- euro %>%
  mutate(
    grupo = case_when(
      type_food == "Beverages" & affected == "Affected"      ~ "Carbonated sodas",
      type_food == "Beverages" & affected == "Less affected" ~ "Other beverages",
      type_food == "Food"      & affected == "Affected"      ~ "Processed/Ultraprocessed food",
      type_food == "Food"      & affected == "Less affected" ~ "Other food",
      TRUE ~ NA_character_
    ),
    grupo = factor(grupo, levels = c("Carbonated sodas", "Other beverages",
                                     "Processed/Ultraprocessed food", "Other food"))
  ) %>%
  filter(!is.na(grupo)) %>%
  pivot_longer(cols = `2020`:`2025`,
               names_to  = "year",
               values_to = "share") %>%
  mutate(year  = as.integer(year),
         share = as.numeric(share)) %>%
  filter(!is.na(share),
         year >= 2022) %>%
  group_by(grupo, year) %>%
  summarise(avg_share = mean(share, na.rm = TRUE), .groups = "drop") %>%
  group_by(grupo) %>%
  mutate(index = avg_share / avg_share[year == 2022] * 100) %>%
  ungroup() %>%
  ggplot(aes(x = year, y = index, color = grupo, linetype = grupo)) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "grey60") +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  scale_color_manual(values = c(
    "Carbonated sodas"      = "#B2182B",
    "Other beverages" = "#FC8D59",
    "Processed/Ultraprocessed food"           = "#2171B5",
    "Other food"      = "#92C5DE"
  )) +
  scale_linetype_manual(values = c(
    "Carbonated sodas" = "solid",
    "Other beverages"  = "dashed",
    "Processed/Ultraprocessed food" = "solid",
    "Other food"       = "dashed"
    )
  ) +
  scale_x_continuous(breaks = 2022:2025) +
  labs(
    x     = NULL,
    y     = "Index (2022 = 100)",
    color = NULL,
    linetype = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 10),
    legend.text = element_text(size = 12),
    axis.title.x = element_text(size = 10)
  )

ggsave(
  glue("{path}/grafico_tendencia_normalizado_volumen.pdf"),
  graf_normalizado,
  width = 10,
  height = 6,
  dpi = 300
)
