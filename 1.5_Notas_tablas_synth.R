## Objetivo es realizar el sintético y sdid para non alcholic beverage ####

## Cargar paquetes ----

rm(list=ls())

packageList<-c("tidyverse", "stringr", "RCurl", "glue","rgeos","readr","ggrepel",
               "haven","raster","rgdal","survey", "readxl", "gridExtra","xlsx",
               "XLConnect", "scales","colorspace", "broom","janitor","rlang",
               "samplingbook", "sf", "openxlsx", "RSQLite", "DBI", "networkD3",
               "ggalluvial", "ggplot2", "skimr", "lubridate", "svglite", "httr",
               "jsonlite", "purrr","robotstxt", "XML", "ggdensity", "gganimate",
               "ggpubr", "forecast", "tsibble", "timetk", "broom", "zoo",
               "synthdid", "glue", "pracma", "BMisc", "knitr")

lapply(packageList,require,character.only=TRUE)
set.seed(12345)
## Traer base de datos ----

datos <- "C:/Users/Usuario/Universidad del rosario/Envejecimiento y Food Policy Economia - Documentos/Food Policy"

## Data

horas_rama <- read_dta(
  glue("{datos}/Datos_procesados/GEIH/horas_rama4d.dta")
)

geih <- haven::read_dta(
  glue("{datos}/Datos_procesados/GEIH/base_geih_4d.dta")
)

# Procesamiento previo

geih_4d <- geih %>% 
  group_by(anio, trimestre, rama4d_r4) %>% 
  summarise(
    valor = sum(valor, na.rm = T),
    pob = sum(pob, na.rm = T)
  )

geih_4d <- geih_4d %>% 
  left_join(
    horas_rama,
    by = c(
      "anio",
      "trimestre",
      "rama4d_r4"
    )
  )

geih_4d <- geih_4d %>% 
  mutate(
    time = as.yearqtr(paste(anio, trimestre),
                      format = "%Y %q"),
    log_ing = log(valor),
    log_pob = log(pob)
  ) 

tiempos <- sort(unique(geih_4d$time))
tiempos_num <- as.numeric(tiempos)

geih_4d <- geih_4d %>%
  ungroup() %>%
  tidyr::complete(
    rama4d_r4,
    time = tiempos,
    fill = list(valor = NA_real_, pob = NA_real_)
  )

contar_huecos <- geih_4d %>% 
  filter(
    is.na(mean_horas)
  ) %>% 
  dplyr::group_by(
    rama4d_r4
  ) %>% 
  dplyr::summarise(
    nulos = n()
  ) %>% 
  arrange(-nulos) %>% 
  dplyr::filter(
    nulos > 4
  )

actividades_fuera <- unique(contar_huecos$rama4d_r4)

geih_4d <- geih_4d %>% 
  dplyr::filter(
    !rama4d_r4 %in% actividades_fuera  
  )

geih_4d <- geih_4d %>%
  ungroup() %>%
  tidyr::complete(
    rama4d_r4,
    time = sort(unique(time)),
    fill = list(valor = NA_real_, pob = NA_real_, mean_horas = NA_real_)
  ) %>%
  group_by(rama4d_r4) %>%
  arrange(time) %>%
  mutate(
    valor_interp = na.approx(
      valor,
      x     = as.numeric(time),
      na.rm = FALSE,
      rule  = 2
    ),
    pob_interp = na.approx(
      pob,
      x     = as.numeric(time),
      na.rm = FALSE,
      rule  = 2
    ),
    mean_horas_interp = na.approx(
      mean_horas,
      x     = as.numeric(time),
      na.rm = FALSE,
      rule  = 2
    )
  ) %>%
  mutate(
    valor_interp = na.locf(valor_interp, na.rm = FALSE),
    valor_interp = na.locf(valor_interp, fromLast = TRUE, na.rm = FALSE),
    pob_interp = na.locf(pob_interp,   na.rm = FALSE),
    pob_interp = na.locf(pob_interp,   fromLast = TRUE, na.rm = FALSE),
    mean_horas_interp = na.locf(mean_horas,   na.rm = FALSE),
    mean_horas_interp = na.locf(mean_horas,   fromLast = TRUE, na.rm = FALSE)
  ) %>%
  ungroup()

## Ver datos por tipos de grupos ----

# Non alcoholic beverage

geih_nab <- geih_4d %>% 
  mutate(
    log_ing = log(valor_interp + 0.0001),
    log_pob = log(pob_interp + 0.0001),
    treatment = case_when(
      rama4d_r4 %in% c("1103", "1104", "8292") &  time >= as.yearqtr("2023 Q3") ~ 1,
      TRUE ~ 0
    )
  )

borrar_nulos_mean_nab <- geih_4d %>% 
  dplyr::filter(
    is.na(mean_horas_interp) |
    rama4d_r4 %in% c("1089", "4631", "4729", "1011", "1012", "1040", "1071",
                     "1089", "4632", "4724")
  )

actividades_fuera_horas_nab <- unique(borrar_nulos_mean_nab$rama4d_r4)

geih_nab <- geih_nab %>% 
  dplyr::filter(
    !rama4d_r4 %in% actividades_fuera_horas_nab
  )

data_geih_nab <- geih_nab %>% 
  dplyr::group_by(
    treatment
  ) %>% 
  dplyr::summarise(
    obs = n(),
    sectores = n_distinct(rama4d_r4)
  ) %>% 
  dplyr::mutate(
    grupo = "Non-Alcoholic beverage"
  )

# Other food

geih_of <- geih_4d %>% 
  mutate(
    log_ing = log(valor_interp + 0.0001),
    log_pob = log(pob_interp + 0.0001),
    treatment = case_when(
      rama4d_r4 %in% c("1011", "1012", "1040", "1071", "1089") &  time >= as.yearqtr("2023 Q3") ~ 1,
      TRUE ~ 0
    )
  )

borrar_nulos_mean_of <- geih_4d %>% 
  dplyr::filter(
    is.na(mean_horas_interp) |
      rama4d_r4 %in% c("1103", "4631", "4729", "1104", "8292",
                       "4632", "4724")
  )

actividades_fuera_horas_of <- unique(borrar_nulos_mean_of$rama4d_r4)

geih_of <- geih_of %>% 
  dplyr::filter(
    !rama4d_r4 %in% actividades_fuera_horas_of
  )

data_geih_of <- geih_of %>% 
  dplyr::group_by(
    treatment
  ) %>% 
  dplyr::summarise(
    obs = n(),
    sectores = n_distinct(rama4d_r4)
  ) %>% 
  dplyr::mutate(
    grupo = "Other food"
  )

# Wholesale sector

geih_cmayor <- geih_4d %>% 
  mutate(
    log_ing = log(valor_interp + 0.0001),
    log_pob = log(pob_interp + 0.0001),
    treatment = case_when(
      rama4d_r4 %in% c("4631", "4632") &  time >= as.yearqtr("2023 Q3") ~ 1,
      TRUE ~ 0
    )
  )

borrar_nulos_mean_cmayor <- geih_4d %>% 
  dplyr::filter(
    is.na(mean_horas_interp) |
      rama4d_r4 %in% c("1103", "4729", "1104", "8292",
                       "4724", "1011", "1012", "1040", "1071", "1089")
  )

actividades_fuera_horas_cmayor <- unique(borrar_nulos_mean_cmayor$rama4d_r4)

geih_cmayor <- geih_cmayor %>% 
  dplyr::filter(
    !rama4d_r4 %in% actividades_fuera_horas_cmayor
  )

data_geih_cmayor <- geih_cmayor %>% 
  dplyr::group_by(
    treatment
  ) %>% 
  dplyr::summarise(
    obs = n(),
    sectores = n_distinct(rama4d_r4)
  ) %>% 
  dplyr::mutate(
    grupo = "Wholesale trade"
  )

# Retail sector

geih_cmenor <- geih_4d %>% 
  mutate(
    log_ing = log(valor_interp + 0.0001),
    log_pob = log(pob_interp + 0.0001),
    treatment = case_when(
      rama4d_r4 %in% c("4724", "4729") &  time >= as.yearqtr("2023 Q3") ~ 1,
      TRUE ~ 0
    )
  )

borrar_nulos_mean_cmenor <- geih_4d %>% 
  dplyr::filter(
    is.na(mean_horas_interp) |
      rama4d_r4 %in% c("1103", "1104", "8292", "4631", "4632",
                       "1011", "1012", "1040", "1071", "1089")
  )

actividades_fuera_horas_cmenor <- unique(borrar_nulos_mean_cmenor$rama4d_r4)

geih_cmenor <- geih_cmenor %>% 
  dplyr::filter(
    !rama4d_r4 %in% actividades_fuera_horas_cmenor
  )

data_geih_cmenor <- geih_cmenor %>% 
  dplyr::group_by(
    treatment
  ) %>% 
  dplyr::summarise(
    obs = n(),
    sectores = n_distinct(rama4d_r4)
  ) %>% 
  dplyr::mutate(
    grupo = "Reatil commerce"
  )

# Juntar para facilidad de visualizacón ----

datos_geih_nota <- data_geih_nab %>% 
  rbind(
    data_geih_of,
    data_geih_cmayor,
    data_geih_cmenor
  )
