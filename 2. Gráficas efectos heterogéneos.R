################################################################################
############################# Gráficas EH ###########################
################################################################################
# Autor: Juan Nicolás Rico Avendaño

## Cargar paquetes ----

rm(list=ls())

packageList<-c("tidyverse", "stringr", "RCurl", "glue","rgeos","readr","ggrepel",
               "haven","raster","rgdal", "readxl", "gridExtra","xlsx",
               "XLConnect", "scales","colorspace", "broom","janitor","rlang",
               "samplingbook", "sf", "openxlsx", "RSQLite", "DBI", "networkD3",
               "ggalluvial", "ggplot2", "skimr", "lubridate", "svglite", "httr",
               "jsonlite", "purrr","robotstxt", "XML", "ggdensity", "gganimate",
               "ggpubr", "forecast", "tsibble", "timetk", "broom", "zoo", "nnet",
               "mlogit", "margins", "texreg", "xtable", "pscl","srvyr",
               "patchwork")

lapply(packageList,require,character.only=TRUE)
options(scipen = 999)

## Área de trabajo ----

path <- "C:/Users/Usuario/Universidad del rosario/Envejecimiento y Food Policy Economia - Documentos/Food Policy"

# Cargar datos ----

eh <- readxl::read_xlsx(
  glue("{path}/Segundo documento/Salidas/xlsx/efectos_heterogeneos_did.xlsx")
)

eh_sector <- readxl::read_xlsx(
  glue("{path}/Segundo documento/Salidas/xlsx/efectos_heterogeneos_sector.xlsx")
)

# Procesamiento ----

eh <- eh %>% 
  dplyr::mutate(
    type_sector = case_when(
      treatment == "Non-alcoholic beverage" | treatment == "Other food" ~ "Production sector",
      T ~ "Commerce sector"
    ),
    nombre_var_eh = case_when(
      hetero_var == "niv_edu_3" ~ "Education",
      hetero_var == "grupo_edad" ~ "Age group",
      hetero_var == "clase" ~ "Class",
      hetero_var == "collar" ~ "Collar",
      T ~ "Sexo"
    ),
    valores_var_eh = case_when(
      hetero_val == 1 & hetero_var == "niv_edu_3" ~ "Primary",
      hetero_val == 2 & hetero_var == "niv_edu_3" ~ "Secundary",
      hetero_val == 3 & hetero_var == "niv_edu_3" ~ "Tertiary",
      hetero_val == 1 & hetero_var == "grupo_edad" ~ "15-30 years",
      hetero_val == 2 & hetero_var == "grupo_edad" ~ "31-45 years",
      hetero_val == 3 & hetero_var == "grupo_edad" ~ "46-60 years",
      hetero_val == 4 & hetero_var == "grupo_edad" ~ "61 + years",
      hetero_val == 1 & hetero_var == "sexo_ci" ~ "Man",
      hetero_val == 2 & hetero_var == "sexo_ci" ~ "Woman",
      hetero_val == 1 & hetero_var == "clase" ~ "Urban",
      hetero_val == 1 & hetero_var == "collar" ~ "Blue collar",
      hetero_val == 2 & hetero_var == "collar" ~ "White collar",
      T ~ "Rural"
    ),
    valores_var_eh = factor(
      valores_var_eh,
      levels = c(
        "Primary", "Secundary", "Tertiary",
        "15-30 years", "31-45 years", "46-60 years", "61 + years",
        "Urban", "Rural",
        "Man", "Woman",
        "Blue collar", "White collar"
      )
    )
  )


# Gráfica EH ingreso - produccion ----

graph_eh_log_ing_p <- eh %>% 
  dplyr::filter(
    depvar == "log_ing",
    type_sector == "Production sector"
  ) %>% 
  ggplot(
    aes(
      x = valores_var_eh,
      y = coef,
      color = treatment
    )
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = valores_var_eh,
      ymin = ci_lower,
      ymax = ci_upper
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  coord_flip() +
  labs(
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 16),
    strip.text = element_text(size = 18,
                              face = "bold"),
    legend.text = element_text(size = 18),
    axis.title = element_text(size = 14)
  ) +
  facet_wrap(
    ~ control,
    scales = "free"
  )

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_log_ing_produccion.pdf"),
  graph_eh_log_ing_p,
  width = 10,
  height = 6,
  dpi = 300
)

# Gráfica EH ingreso - comercio ----

graph_eh_log_ing_c <- eh %>% 
  dplyr::filter(
    depvar == "log_ing",
    type_sector == "Commerce sector"
  ) %>% 
  ggplot(
    aes(
      x = valores_var_eh,
      y = coef,
      color = treatment
    )
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = valores_var_eh,
      ymin = ci_lower,
      ymax = ci_upper
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  coord_flip() +
  labs(
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 16),
    strip.text = element_text(size = 18,
                              face = "bold"),
    legend.text = element_text(size = 18),
    axis.title = element_text(size = 14)
  ) +
  facet_wrap(
    ~ control,
    scales = "free"
  )

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_log_ing_comercio.pdf"),
  graph_eh_log_ing_c,
  width = 10,
  height = 6,
  dpi = 300
)

# Gráfica EH horas totales - produccion ----

graph_eh_horas_tot_p <- eh %>% 
  dplyr::filter(
    depvar == "horastot_ci",
    type_sector == "Production sector"
  ) %>% 
  ggplot(
    aes(
      x = valores_var_eh,
      y = coef,
      color = treatment
    )
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = valores_var_eh,
      ymin = ci_lower,
      ymax = ci_upper
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  coord_flip() +
  labs(
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 16),
    strip.text = element_text(size = 18,
                              face = "bold"),
    legend.text = element_text(size = 18),
    axis.title = element_text(size = 14)
  ) +
  facet_wrap(
    ~ control,
    scales = "free"
  ) 

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_horas_tot_produccion.pdf"),
  graph_eh_horas_tot_p,
  width = 10,
  height = 6,
  dpi = 300
)

# Gráfica EH horas totales - comercio ----

graph_eh_horas_tot_c <- eh %>% 
  dplyr::filter(
    depvar == "horastot_ci",
    type_sector == "Commerce sector"
  ) %>% 
  ggplot(
    aes(
      x = valores_var_eh,
      y = coef,
      color = treatment
    )
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = valores_var_eh,
      ymin = ci_lower,
      ymax = ci_upper
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  coord_flip() +
  labs(
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 16),
    strip.text = element_text(size = 18,
                              face = "bold"),
    legend.text = element_text(size = 18),
    axis.title = element_text(size = 16)
  ) +
  facet_wrap(
    ~ control,
    scales = "free"
  ) 

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_horas_tot_comercio.pdf"),
  graph_eh_horas_tot_c,
  width = 10,
  height = 6,
  dpi = 300
)

# Gráfico de EH por salario por hora - produccion ----

graph_eh_salario_hora_p <- eh %>% 
  dplyr::filter(
    depvar == "log_salario_hora",
    type_sector == "Production sector"
  ) %>% 
  ggplot(
    aes(
      x = valores_var_eh,
      y = coef,
      color = treatment
    )
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = valores_var_eh,
      ymin = ci_lower,
      ymax = ci_upper
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  coord_flip() +
  labs(
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 16),
    strip.text = element_text(size = 18,
                              face = "bold"),
    legend.text = element_text(size = 18),
    axis.title = element_text(size = 14)
  ) +
  facet_wrap(
    ~ control,
    scales = "free"
  ) 

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_salario_hora_produccion.pdf"),
  graph_eh_salario_hora_p,
  width = 10,
  height = 6,
  dpi = 300
)

# Gráfico de EH por salario por hora - comercio ----

graph_eh_salario_hora_c <- eh %>% 
  dplyr::filter(
    depvar == "log_salario_hora",
    type_sector == "Commerce sector"
  ) %>% 
  ggplot(
    aes(
      x = valores_var_eh,
      y = coef,
      color = treatment
    )
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = valores_var_eh,
      ymin = ci_lower,
      ymax = ci_upper
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  coord_flip() +
  labs(
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 16),
    strip.text = element_text(size = 18,
                              face = "bold"),
    legend.text = element_text(size = 18),
    axis.title = element_text(size = 14)
  ) +
  facet_wrap(
    ~ control,
    scales = "free"
  ) 

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_salario_hora_comercio.pdf"),
  graph_eh_salario_hora_c,
  width = 10,
  height = 6,
  dpi = 300
)

colores <- c("#F8766D", "#00BFC4")  # coral/salmón y cyan

## Segunda opción de gráficas (Por Unrelated control) y por tipo de variable dependiente ----


# INGRESO POR HORA

# Gráfico para Production sector
graph_production_ing_hora <- eh %>% 
  dplyr::filter(
    depvar == "log_salario_hora",
    control == "Unrelated control",
    type_sector == "Production sector"
  ) %>% 
  ggplot(aes(x = valores_var_eh, y = coef, color = treatment)) +
  geom_hline(yintercept = 0, linewidth = 1.2, linetype = "dashed", color = "gray50") +
  geom_point(size = 2, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, 
                position = position_dodge(width = 0.5)) +
  scale_color_manual(values = colores) +
  coord_flip() +
  labs(x = "", y = "Coefficient", color = "", title = "Production sector") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 16),
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
    legend.text = element_text(size = 18),
    axis.title = element_text(size = 14)
  )

# Gráfico para Commerce sector
graph_commerce_ing_hora <- eh %>% 
  dplyr::filter(
    depvar == "log_salario_hora",
    control == "Unrelated control",
    type_sector == "Commerce sector"
  ) %>% 
  ggplot(aes(x = valores_var_eh, y = coef, color = treatment)) +
  geom_hline(yintercept = 0, linewidth = 1.2, linetype = "dashed", color = "gray50") +
  geom_point(size = 2, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, 
                position = position_dodge(width = 0.5)) +
  scale_color_manual(values = colores) +
  coord_flip() +
  labs(x = "", y = "Coefficient", color = "", title = "Commerce sector") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 16),
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
    legend.text = element_text(size = 18),
    axis.title = element_text(size = 14)
  )

graph_eh_salario_hora_unre <- graph_production_ing_hora + graph_commerce_ing_hora

graph_eh_salario_hora_unre

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_salario_hora_unrelated.pdf"),
  graph_eh_salario_hora_unre,
  width = 10,
  height = 6,
  dpi = 300
)

# Horas totales trabajadas

# Gráfico para Production sector
graph_production_horatot <- eh %>% 
  dplyr::filter(
    depvar == "horastot_ci",
    control == "Unrelated control",
    type_sector == "Production sector"
  ) %>% 
  ggplot(aes(x = valores_var_eh, y = coef, color = treatment)) +
  geom_hline(yintercept = 0, linewidth = 1.2, linetype = "dashed", color = "gray50") +
  geom_point(size = 2, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, 
                position = position_dodge(width = 0.5)) +
  scale_color_manual(values = colores) +
  coord_flip() +
  labs(x = "", y = "Coefficient", color = "", title = "Production sector") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 16),
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
    legend.text = element_text(size = 18),
    axis.title = element_text(size = 14)
  )

# Gráfico para Commerce sector
graph_commerce_horastot <- eh %>% 
  dplyr::filter(
    depvar == "horastot_ci",
    control == "Unrelated control",
    type_sector == "Commerce sector"
  ) %>% 
  ggplot(aes(x = valores_var_eh, y = coef, color = treatment)) +
  geom_hline(yintercept = 0, linewidth = 1.2, linetype = "dashed", color = "gray50") +
  geom_point(size = 2, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, 
                position = position_dodge(width = 0.5)) +
  scale_color_manual(values = colores) +
  coord_flip() +
  labs(x = "", y = "Coefficient", color = "", title = "Commerce sector") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 16),
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
    legend.text = element_text(size = 18),
    axis.title = element_text(size = 14)
  )

graph_eh_horastot_unre <- graph_production_horatot + graph_commerce_horastot

graph_eh_horastot_unre

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_horas_tot_unrelated.pdf"),
  graph_eh_horastot_unre,
  width = 10,
  height = 6,
  dpi = 300
)

# Ingreso

# Gráfico para Production sector
graph_production_log_ing <- eh %>% 
  dplyr::filter(
    depvar == "log_ing",
    control == "Unrelated control",
    type_sector == "Production sector"
  ) %>% 
  ggplot(aes(x = valores_var_eh, y = coef, color = treatment)) +
  geom_hline(yintercept = 0, linewidth = 1.2, linetype = "dashed", color = "gray50") +
  geom_point(size = 2, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, 
                position = position_dodge(width = 0.5)) +
  scale_color_manual(values = colores) +
  coord_flip() +
  labs(x = "", y = "Coefficient", color = "", title = "Production sector") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 16),
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
    legend.text = element_text(size = 18),
    axis.title = element_text(size = 14)
  )

# Gráfico para Commerce sector
graph_commerce_log_ing <- eh %>% 
  dplyr::filter(
    depvar == "log_ing",
    control == "Unrelated control",
    type_sector == "Commerce sector"
  ) %>% 
  ggplot(aes(x = valores_var_eh, y = coef, color = treatment)) +
  geom_hline(yintercept = 0, linewidth = 1.2, linetype = "dashed", color = "gray50") +
  geom_point(size = 2, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, 
                position = position_dodge(width = 0.5)) +
  scale_color_manual(values = colores) +
  coord_flip() +
  labs(x = "", y = "Coefficient", color = "", title = "Commerce sector") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 16),
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
    legend.text = element_text(size = 18),
    axis.title = element_text(size = 14)
  )

graph_eh_log_ing_unre <- graph_production_log_ing + graph_commerce_log_ing

graph_eh_log_ing_unre

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_ingreso_unrelated.pdf"),
  graph_eh_log_ing_unre,
  width = 10,
  height = 6,
  dpi = 300
)






## Segunda opción de gráficas (Por all categories) y por tipo de variable dependiente ----



# INGRESO POR HORA

# Gráfico para Production sector
graph_production_ing_hora <- eh %>% 
  dplyr::filter(
    depvar == "log_salario_hora",
    control == "All categories",
    type_sector == "Production sector"
  ) %>% 
  ggplot(aes(x = valores_var_eh, y = coef, color = treatment)) +
  geom_hline(yintercept = 0, linewidth = 1.2, linetype = "dashed", color = "gray50") +
  geom_point(size = 2, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, 
                position = position_dodge(width = 0.5)) +
  scale_color_manual(values = colores) +
  coord_flip() +
  labs(x = "", y = "Coefficient", color = "", title = "Production sector") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 12),
    plot.title = element_text(size = 15, face = "bold", hjust = 0.5),
    legend.text = element_text(size = 13),
    axis.title = element_text(size = 12)
  )

# Gráfico para Commerce sector
graph_commerce_ing_hora <- eh %>% 
  dplyr::filter(
    depvar == "log_salario_hora",
    control == "All categories",
    type_sector == "Commerce sector"
  ) %>% 
  ggplot(aes(x = valores_var_eh, y = coef, color = treatment)) +
  geom_hline(yintercept = 0, linewidth = 1.2, linetype = "dashed", color = "gray50") +
  geom_point(size = 2, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, 
                position = position_dodge(width = 0.5)) +
  scale_color_manual(values = colores) +
  coord_flip() +
  labs(x = "", y = "Coefficient", color = "", title = "Commerce sector") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 12),
    plot.title = element_text(size = 15, face = "bold", hjust = 0.5),
    legend.text = element_text(size = 13),
    axis.title = element_text(size = 12)
  )

graph_eh_salario_hora_all <- graph_production_ing_hora + graph_commerce_ing_hora

graph_eh_salario_hora_all

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_salario_hora_all_categories.pdf"),
  graph_eh_salario_hora_all,
  width = 10,
  height = 6,
  dpi = 300
)

# Horas totales trabajadas

# Gráfico para Production sector
graph_production_horatot <- eh %>% 
  dplyr::filter(
    depvar == "horastot_ci",
    control == "All categories",
    type_sector == "Production sector"
  ) %>% 
  ggplot(aes(x = valores_var_eh, y = coef, color = treatment)) +
  geom_hline(yintercept = 0, linewidth = 1.2, linetype = "dashed", color = "gray50") +
  geom_point(size = 2, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, 
                position = position_dodge(width = 0.5)) +
  scale_color_manual(values = colores) +
  coord_flip() +
  labs(x = "", y = "Coefficient", color = "", title = "Production sector") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 12),
    plot.title = element_text(size = 15, face = "bold", hjust = 0.5),
    legend.text = element_text(size = 13),
    axis.title = element_text(size = 12)
  )

# Gráfico para Commerce sector
graph_commerce_horastot <- eh %>% 
  dplyr::filter(
    depvar == "horastot_ci",
    control == "All categories",
    type_sector == "Commerce sector"
  ) %>% 
  ggplot(aes(x = valores_var_eh, y = coef, color = treatment)) +
  geom_hline(yintercept = 0, linewidth = 1.2, linetype = "dashed", color = "gray50") +
  geom_point(size = 2, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, 
                position = position_dodge(width = 0.5)) +
  scale_color_manual(values = colores) +
  coord_flip() +
  labs(x = "", y = "Coefficient", color = "", title = "Commerce sector") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 12),
    plot.title = element_text(size = 15, face = "bold", hjust = 0.5),
    legend.text = element_text(size = 13),
    axis.title = element_text(size = 12)
  )

graph_eh_horastot_all <- graph_production_horatot + graph_commerce_horastot

graph_eh_horastot_all

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_horas_tot_all_categories.pdf"),
  graph_eh_horastot_all,
  width = 10,
  height = 6,
  dpi = 300
)

# Ingreso

# Gráfico para Production sector
graph_production_log_ing <- eh %>% 
  dplyr::filter(
    depvar == "log_ing",
    control == "All categories",
    type_sector == "Production sector"
  ) %>% 
  ggplot(aes(x = valores_var_eh, y = coef, color = treatment)) +
  geom_hline(yintercept = 0, linewidth = 1.2, linetype = "dashed", color = "gray50") +
  geom_point(size = 2, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, 
                position = position_dodge(width = 0.5)) +
  scale_color_manual(values = colores) +
  coord_flip() +
  labs(x = "", y = "Coefficient", color = "", title = "Production sector") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 12),
    plot.title = element_text(size = 15, face = "bold", hjust = 0.5),
    legend.text = element_text(size = 13),
    axis.title = element_text(size = 12)
  )

# Gráfico para Commerce sector
graph_commerce_log_ing <- eh %>% 
  dplyr::filter(
    depvar == "log_ing",
    control == "All categories",
    type_sector == "Commerce sector"
  ) %>% 
  ggplot(aes(x = valores_var_eh, y = coef, color = treatment)) +
  geom_hline(yintercept = 0, linewidth = 1.2, linetype = "dashed", color = "gray50") +
  geom_point(size = 2, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, 
                position = position_dodge(width = 0.5)) +
  scale_color_manual(values = colores) +
  coord_flip() +
  labs(x = "", y = "Coefficient", color = "", title = "Commerce sector") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 12),
    plot.title = element_text(size = 15, face = "bold", hjust = 0.5),
    legend.text = element_text(size = 13),
    axis.title = element_text(size = 12)
  )

graph_eh_log_ing_all <- graph_production_log_ing + graph_commerce_log_ing

graph_eh_log_ing_all

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_ingreso_all_categories.pdf"),
  graph_eh_log_ing_all,
  width = 10,
  height = 6,
  dpi = 300
)


# PROCESO PARA EFECTOS HETEROGÉNEOS POR SECTOR ----

eh_sector <- eh_sector %>% 
  dplyr::mutate(
    nombre_var_eh = case_when(
      hetero_var == "niv_edu_3" ~ "Education",
      hetero_var == "grupo_edad" ~ "Age group",
      hetero_var == "clase" ~ "Class",
      hetero_var == "collar" ~ "Collar",
      T ~ "Sexo"
    ),
    valores_var_eh = case_when(
      hetero_val == 1 & hetero_var == "niv_edu_3" ~ "Primary",
      hetero_val == 2 & hetero_var == "niv_edu_3" ~ "Secundary",
      hetero_val == 3 & hetero_var == "niv_edu_3" ~ "Tertiary",
      hetero_val == 1 & hetero_var == "grupo_edad" ~ "15-30 years",
      hetero_val == 2 & hetero_var == "grupo_edad" ~ "31-45 years",
      hetero_val == 3 & hetero_var == "grupo_edad" ~ "46-60 years",
      hetero_val == 4 & hetero_var == "grupo_edad" ~ "61 + years",
      hetero_val == 1 & hetero_var == "sexo_ci" ~ "Man",
      hetero_val == 2 & hetero_var == "sexo_ci" ~ "Woman",
      hetero_val == 1 & hetero_var == "clase" ~ "Urban",
      hetero_val == 1 & hetero_var == "collar" ~ "Blue collar",
      hetero_val == 2 & hetero_var == "collar" ~ "White collar",
      T ~ "Rural"
    ),
    valores_var_eh = factor(
      valores_var_eh,
      levels = c(
        "Primary", "Secundary", "Tertiary",
        "15-30 years", "31-45 years", "46-60 years", "61 + years",
        "Urban", "Rural",
        "Man", "Woman",
        "Blue collar", "White collar"
      )
    )
  )

eh_sector <- eh_sector %>% 
  dplyr::mutate(
    treatment = case_when(
      treatment == "nonalc" ~ "Non-alcoholic beverage",
      treatment == "retail" ~ "Retail trade",
      treatment == "wholesale" ~ "Wholesale trade",
      T ~ "Other food"
    ),
    control = case_when(
      control == "all" ~ "All categories",
      T ~ "Unrelated control"
    )
  ) %>% 
  dplyr::mutate(
    type_sector = case_when(
      treatment == "Non-alcoholic beverage" | treatment == "Other food" ~ "Production sector",
      T ~ "Commerce sector"
    ),
  )

# Gráfica EH ingreso sector - produccion ----

graph_eh_sector_log_ing_p <- eh_sector %>% 
  dplyr::filter(
    depvar == "log_ing",
    type_sector == "Production sector"
  ) %>% 
  ggplot(
    aes(
      x = valores_var_eh,
      y = coef,
      color = treatment
    )
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = valores_var_eh,
      ymin = ci_lower,
      ymax = ci_upper
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  coord_flip() +
  labs(
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 12),
    strip.text = element_text(size = 15,
                              face = "bold"),
    legend.text = element_text(size = 13),
    axis.title = element_text(size = 12)
  ) +
  facet_wrap(
    ~ control,
    scales = "free"
  )

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_sector_log_ing_produccion.pdf"),
  graph_eh_sector_log_ing_p,
  width = 10,
  height = 6,
  dpi = 300
)

# Gráfica EH ingreso sector - comercio ----

graph_eh_sector_log_ing_c <- eh_sector %>% 
  dplyr::filter(
    depvar == "log_ing",
    type_sector == "Commerce sector"
  ) %>% 
  ggplot(
    aes(
      x = valores_var_eh,
      y = coef,
      color = treatment
    )
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = valores_var_eh,
      ymin = ci_lower,
      ymax = ci_upper
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  coord_flip() +
  labs(
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 12),
    strip.text = element_text(size = 15,
                              face = "bold"),
    legend.text = element_text(size = 13),
    axis.title = element_text(size = 12)
  ) +
  facet_wrap(
    ~ control,
    scales = "free"
  )

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_sector_log_ing_comercio.pdf"),
  graph_eh_sector_log_ing_c,
  width = 10,
  height = 6,
  dpi = 300
)

# Gráfica EH sector población - produccion ----

graph_eh_sector_pob_p <- eh_sector %>% 
  dplyr::filter(
    depvar == "log_pob",
    type_sector == "Production sector"
  ) %>% 
  ggplot(
    aes(
      x = valores_var_eh,
      y = coef,
      color = treatment
    )
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = valores_var_eh,
      ymin = ci_lower,
      ymax = ci_upper
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  coord_flip() +
  labs(
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 12),
    strip.text = element_text(size = 15,
                              face = "bold"),
    legend.text = element_text(size = 13),
    axis.title = element_text(size = 12)
  ) +
  facet_wrap(
    ~ control,
    scales = "free"
  ) 

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_sector_empleo_produccion.pdf"),
  graph_eh_sector_pob_p,
  width = 10,
  height = 6,
  dpi = 300
)

# Gráfica EH sector población - comercio ----

graph_eh_sector_pob_c <- eh_sector %>% 
  dplyr::filter(
    depvar == "log_pob",
    type_sector == "Commerce sector"
  ) %>% 
  ggplot(
    aes(
      x = valores_var_eh,
      y = coef,
      color = treatment
    )
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = valores_var_eh,
      ymin = ci_lower,
      ymax = ci_upper
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  coord_flip() +
  labs(
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 12),
    strip.text = element_text(size = 15,
                              face = "bold"),
    legend.text = element_text(size = 13),
    axis.title = element_text(size = 12)
  ) +
  facet_wrap(
    ~ control,
    scales = "free"
  ) 

ggsave(
  glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_sector_empleo_comercio.pdf"),
  graph_eh_sector_pob_c,
  width = 10,
  height = 6,
  dpi = 300
)

