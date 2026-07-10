rm(list=ls())

packageList<-c("tidyverse", "stringr", "RCurl", "glue","rgeos","readr","ggrepel",
               "haven","raster","rgdal","survey", "readxl", "gridExtra","xlsx",
               "XLConnect", "scales","colorspace", "broom","janitor","rlang",
               "samplingbook", "sf", "openxlsx", "RSQLite", "DBI", "networkD3",
               "ggalluvial", "ggplot2", "skimr", "lubridate", "svglite", "httr",
               "jsonlite", "purrr","robotstxt", "XML", "ggdensity", "gganimate",
               "ggpubr", "forecast", "tsibble", "timetk", "broom", "zoo",
               "synthdid", "glue", "pracma", "BMisc", "knitr", "fixest", "fastDummies")

lapply(packageList,require,character.only=TRUE)
set.seed(123456)

## Configuración área de trabajo ----

path <- "C:/Users/jrico/OneDrive - Universidad del rosario/Carpeta 2 Food Policy/Datos_procesados/EAM"

# Cargar datos consolidados -----

eam <- read_xlsx(
  glue("{path}/datos_eam_2021_2024.xlsx"),
  sheet = "base_consilidada"
)

# Configurar base de datos ----

eam <- eam %>% 
  dplyr::mutate(
    industria = as.character(industria)
  ) %>% 
  dplyr::mutate(
   treatment = case_when(
     industria %in% c("101", "104", "107", "108", "110") ~ 1,
     T ~ 0
   ),
   control = case_when(
     industria %in% c("170", "201", "222", "311") ~ 1,
     T ~ 0
   ),
   post = if_else(anio > 2023, 1, 0),
   ln_ocu = log(total_ocupado),
   ln_ocu_hom = log(total_ocupado_hombres),
   ln_ocu_muj = log(Total_ocupado_mujeres),
   ln_ing = log(ingresos)
  ) %>% 
  fastDummies::dummy_cols(
    select_columns = "anio"
  )

# 170: Papel y cartón. Manufactura de consumo masivo, ciclo similar, sin exposición al impuesto
# 201: Químicos básicos y plásticos. Industrial, no consumo final de hogar
# 222: Productos de plástico. Manufacturade packaging, ciclo ligado a consumo pero no gravado
# 311: Muebles. Manufactura de consumo durable, distinta elasticidad

# Regresiones DiD ----

# Modelo grupo control - ln - ocupados

modelo_control_ocu <- feols(
  ln_ocu ~ treatment + treatment:post | anio,
  data = eam %>% dplyr::filter(
    industria %in% c("101", "104", "107", "108", "110",
                     "170", "201", "222", "311")
  ),
  cluster = ~industria
)

summary(modelo_control_ocu)

# Modelo all categories - ln - ocupados

modelo_all_ocu <- feols(
  ln_ocu ~ treatment + treatment:post | anio,
  data = eam,
  cluster = ~industria
)

summary(modelo_all_ocu)

etable(modelo_control_ocu, modelo_all_ocu,
       tex   = TRUE,
       file  = glue("{path}/resultados_did_ocupados.tex"),
       title = "DiD: Efect food taxes",
       label = "tab:did"
)

# Modelo grupo control - ln - salarios

modelo_control_sala <- feols(
  ln_ing ~ treatment + treatment:post | anio,
  data = eam %>% dplyr::filter(
    industria %in% c("101", "104", "107", "108", "110",
                     "170", "201", "222", "311")
  ),
  cluster = ~industria
)

summary(modelo_control_sala)

# Modelo all categories - ln - salaraios

modelo_all_sala <- feols(
  ln_ing ~ treatment + treatment:post | anio,
  data = eam,
  cluster = ~industria
)

summary(modelo_all_sala)

etable(modelo_control_sala, modelo_all_sala,
       tex   = TRUE,
       file  = glue("{path}/resultados_did_salarios.tex"),
       title = "DiD: Efect food taxes",
       label = "tab:did"
)

# Event study Control - ln - ocupados

event_control_ocu <- feols(
  ln_ocu ~ i(anio, treatment, ref = 2023) | anio,
  data = eam %>% dplyr::filter(
    industria %in% c("101", "104", "107", "108", "110",
                     "170", "201", "222", "311")
  ),
  cluster = ~industria
)

event_study_ocu <- tidy(event_control_ocu, conf.int = TRUE) %>% 
  mutate(anio = as.integer(str_extract(term, "\\d{4}"))) %>% 
  bind_rows(tibble(anio = 2023, estimate = 0, conf.low = 0, conf.high = 0)) %>%
  arrange(anio) %>%
  mutate(periodo = if_else(anio >= 2024, "Post", "Pre")) %>% 
  ggplot(aes(x = anio, y = estimate, color = periodo)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  geom_vline(xintercept = 2023, linetype = "dashed", color = "grey60") +
  geom_linerange(aes(ymin = conf.low, ymax = conf.high), linewidth = 0.8) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                width = 0.1, linewidth = 0.8) +
  geom_point(size = 3, shape = 21, fill = "white", stroke = 1.2) +
  scale_color_manual(values = c("Pre"  = "#B2182B",
                                "Post" = "#2171B5")) +
  scale_x_continuous(breaks = 2021:2024) +
  labs(
    x        = NULL,
    y        = "Coefficient",
    color    = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 10),
    legend.text = element_text(size = 12)
    )

ggsave(
   glue("{path}/event_study_ocu.pdf"),
   event_study_ocu,
   width = 10,
   height = 6,
   dpi = 300
)

# Event study - ln - salarios

event_control_ing <- feols(
  ln_ing ~ i(anio, treatment, ref = 2023) | anio,
  data = eam %>% dplyr::filter(
    industria %in% c("101", "104", "107", "108", "110",
                     "170", "201", "222", "311")
  ),
  cluster = ~industria
)

event_study_ing <- tidy(event_control_ing, conf.int = TRUE) %>% 
  mutate(anio = as.integer(str_extract(term, "\\d{4}"))) %>% 
  bind_rows(tibble(anio = 2023, estimate = 0, conf.low = 0, conf.high = 0)) %>%
  arrange(anio) %>%
  mutate(periodo = if_else(anio >= 2024, "Post", "Pre")) %>% 
  ggplot(aes(x = anio, y = estimate, color = periodo)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  geom_vline(xintercept = 2023, linetype = "dashed", color = "grey60") +
  geom_linerange(aes(ymin = conf.low, ymax = conf.high), linewidth = 0.8) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                width = 0.1, linewidth = 0.8) +
  geom_point(size = 3, shape = 21, fill = "white", stroke = 1.2) +
  scale_color_manual(values = c("Pre"  = "#B2182B",
                                "Post" = "#2171B5")) +
  scale_x_continuous(breaks = 2021:2024) +
  labs(
    x        = NULL,
    y        = "Coefficient",
    color    = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 10),
    legend.text = element_text(size = 12)
  )

ggsave(
  glue("{path}/event_study_salario.pdf"),
  event_study_ing,
  width = 10,
  height = 6,
  dpi = 300
)
