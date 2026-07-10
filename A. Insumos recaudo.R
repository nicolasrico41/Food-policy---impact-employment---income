rm(list=ls())

packageList<-c("tidyverse", "stringr", "RCurl", "glue","rgeos","readr","ggrepel",
               "haven","raster","rgdal","survey", "readxl", "gridExtra","xlsx",
               "XLConnect", "scales","colorspace", "broom","janitor","rlang",
               "samplingbook", "sf", "openxlsx", "RSQLite", "DBI", "networkD3",
               "ggalluvial", "ggplot2", "skimr", "lubridate", "svglite", "httr",
               "jsonlite", "purrr","robotstxt", "XML", "ggdensity", "gganimate",
               "ggpubr", "forecast", "tsibble", "timetk", "broom", "zoo",
               "synthdid", "glue", "pracma", "BMisc", "knitr", "fixest")
lapply(packageList,require,character.only=TRUE)
set.seed(123456)
## Traer base de datos ----

path <- "C:/Users/jrico/OneDrive - Universidad del rosario/Carpeta 2 Food Policy/Datos_procesados/Recaudo"

# Cargar datos ----

recaudo <- openxlsx::read.xlsx(
  glue("{path}/Estadisticas-de-recaudo-mensual-por-tipo-de-impuesto-2000-2026.xlsx"),
  sheet = "Rec mensual a marzo 2026",
  startRow = 9,
  cols = 2:33
)

# Cargar IPC
# Se usa el IPC para dejar los precios constantes base 2021 y luego pasar a dolares

ipc <- read_xlsx(
  glue("{path}/ipc_anual.xlsx")
)

# Análisis de datos ----

names(recaudo)

recaudo <- recaudo %>% 
  slice(-c(343:345)) %>% 
  dplyr::filter(
    `Año` != "TOTAL"
  )

ipc <- ipc %>% 
  dplyr::select(
    Fecha, `Índice de Precios al Consumidor (IPC)(Dato fin de mes)`
  ) %>% 
  dplyr::mutate(
    Fecha = as.Date(dmy(Fecha))
  ) %>% 
  dplyr::mutate(
    mes = month(Fecha),
    anio = year(Fecha)
  )

# Filtrar para los años en los que haya datos en impuestos saludables ----

recaudo <- recaudo %>% 
  dplyr::filter(
    # `16..Impuestos.saludables.-.Bebidas.azucaradas./14` > 0
    `Año` >= 2022 & `Año` <= 2025
  )

meses_es <- c("Enero" = 1, "Febrero" = 2, "Marzo" = 3, "Abril" = 4,
              "Mayo" = 5, "Junio" = 6, "Julio" = 7, "Agosto" = 8,
              "Septiembre" = 9, "Octubre" = 10, "Noviembre" = 11, "Diciembre" = 12)

# Se hace el join con la base del IPC para dejar en precios contantes 2021

ipc <- ipc %>% 
  dplyr::mutate(
    mes_nom = case_when(
      mes == 1 ~ "Enero",
      mes == 2 ~ "Febrero",
      mes == 3 ~ "Marzo",
      mes == 4 ~ "Abril",
      mes == 5 ~ "Mayo",
      mes == 6 ~ "Junio",
      mes == 7 ~ "Julio",
      mes == 8 ~ "Agosto",
      mes == 9 ~ "Septiembre",
      mes == 10 ~ "Octubre",
      mes == 11 ~ "Noviembre",
      T ~ "Diciembre"
    ),
    anio = as.character(anio)
  )

recaudo <- recaudo %>% 
  left_join(
    ipc,
    by = c("Año" = "anio", "Mes" = "mes_nom")
  )

# Ajustar los valores

recaudo <- recaudo %>% 
  dplyr::mutate(
    ipc_mes = as.numeric(str_replace(`Índice de Precios al Consumidor (IPC)(Dato fin de mes)`,",","."))
  ) %>% 
  dplyr::mutate(
    consumo_ipc_2021 = 1000000 *`8..Impuesto.al.Consumo./7` * (113.26/ipc_mes),
    carbon_ipc_2021 = 1000000 *`10..Impuesto.al.Carbono./8` * (113.26/ipc_mes),
    gaseosas_ipc_2021 = 1000000 *`16..Impuestos.saludables.-.Bebidas.azucaradas./14` * (113.26/ipc_mes),
    comida_ipc_2021 = 1000000 *`17..Impuestos.saludables.-.Comestibles.ultraprocesados./15` * (113.26/ipc_mes),
  ) %>% 
  dplyr::mutate(
    dolar_consumo = consumo_ipc_2021/3981,
    dolar_carbon = carbon_ipc_2021/3981,
    dolar_gaseosa = gaseosas_ipc_2021/3981,
    dolar_comida = comida_ipc_2021/3981
  )

# Gráfico de tendencia ----

grafica_tendencia <- recaudo %>% 
  mutate(fecha = make_date(`Año`, meses_es[Mes], 1)) %>% 
  dplyr::select(
    fecha,
    `Consumption tax`       = dolar_consumo,
    `Carbon tax`            = dolar_carbon,
    `Sugar-sweetened bev.`  = dolar_gaseosa,
    `Ultra-processed food`  = dolar_comida
  ) %>% 
  pivot_longer(-fecha, names_to = "tax", values_to = "revenue") %>%
  mutate(tax = factor(tax, levels = c(
    "Sugar-sweetened bev.",
    "Ultra-processed food",
    "Carbon tax",
    "Consumption tax"
  ))) %>%
  mutate(quarter = floor_date(fecha, "quarter")) %>%
  group_by(quarter, tax) %>%
  summarise(revenue = sum(revenue, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x = quarter, y = revenue / 1e6, color = tax, linewidth = tax)) +
  geom_line() +
  scale_color_manual(values = c(
    "Consumption tax"      = "#2171B5",
    "Carbon tax"           = "#238B45",
    "Sugar-sweetened bev." = "#FC8D59",
    "Ultra-processed food" = "#B2182B"
  )) +
  scale_linewidth_manual(values = c(
    "Consumption tax"      = 0.6,
    "Carbon tax"           = 0.6,
    "Sugar-sweetened bev." = 1.3,
    "Ultra-processed food" = 1.3
  )) +
  scale_y_continuous(labels = scales::label_comma(suffix = " M")) +
  guides(
    color     = guide_legend(override.aes = list(linewidth = c(1.3, 1.3, 0.6, 0.6))),
    linewidth = "none"
  ) +
  labs(
    x     = NULL,
    y     = "Millions of dollars",
    color = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 12))

ggsave(
  glue("{path}/grafico_tendencia_dolars.pdf"),
  grafica_tendencia,
  width = 10,
  height = 6,
  dpi = 300
)

# Gráfico de barra apiladas ----

grafico_apilado <- recaudo %>%
  filter(Mes %in% names(meses_es)) %>%
  mutate(ano = as.integer(`Año`)) %>%
  dplyr::select(
    ano,
    `Consumption tax`       = dolar_consumo,
    `Carbon tax`            = dolar_carbon,
    `Sugar-sweetened bev.`  = dolar_gaseosa,
    `Ultra-processed food`  = dolar_comida
  ) %>%
  group_by(ano) %>%
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
  pivot_longer(-ano, names_to = "tax", values_to = "revenue") %>%
  mutate(
    tax = factor(tax, levels = c("Ultra-processed food", "Sugar-sweetened bev.",
                                 "Carbon tax", "Consumption tax")),
    x_pos = ano + case_when(
      tax %in% c("Sugar-sweetened bev.", "Ultra-processed food") ~  0,
      tax == "Carbon tax"                                         ~ -0.3,
      tax == "Consumption tax"                                    ~  0.3
    )
  ) %>%
  group_by(x_pos) %>%
  mutate(label_pos = cumsum(revenue / 1e6) - (revenue / 1e6) / 2) %>%
  ungroup() %>%
  ggplot(aes(x = x_pos, y = revenue / 1e6, fill = tax)) +
  geom_col(width = 0.25) +
  geom_text(
    aes(y = label_pos, label = scales::comma(round(revenue / 1e6, 1), suffix = " M")),
    color    = "white",
    fontface = "bold",
    size     = 3.6
  ) +
  scale_fill_manual(values = c(
    "Consumption tax"      = "#2171B5",
    "Carbon tax"           = "#238B45",
    "Sugar-sweetened bev." = "#FC8D59",
    "Ultra-processed food" = "#B2182B"
  )) +
  scale_x_continuous(
    breaks = 2022:2025,
    labels = 2022:2025
  ) +
  scale_y_continuous(labels = scales::label_comma(suffix = " M")) +
  labs(
    x     = NULL,
    y     = "Millions of dollars",
    fill  = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text     = element_text(size = 10),
    legend.text = element_text(size = 12)
  )

ggsave(
  glue("{path}/grafico_apilado_dolars.pdf"),
  grafico_apilado,
  width = 10,
  height = 6,
  dpi = 300
)
