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
               "mlogit", "margins", "texreg", "xtable", "pscl","srvyr", "fixest",
               "patchwork")

lapply(packageList,require,character.only=TRUE)
options(scipen = 999)

## Área de trabajo ----

path <- "C:/Users/Usuario/Universidad del rosario/Envejecimiento y Food Policy Economia - Documentos/Food Policy"

# Cargar datos ----

datos_ind <- haven::read_dta(
  glue("{path}/Datos_procesados/GEIH/GEIH_caracteristicas_ocupados_depurada.dta")
)

# Preparación de los data frame ----

datos_ind <- datos_ind %>%
  # 1. Convertir variables a numeric (equivalente a destring)
  mutate(across(c(p6500, p3051, p3052, p6750, p3054, p3073, p3069, 
                  inglabo, fex_c18), as.numeric)) %>%
  
  # 2. Crear variables auxiliares para evitar división por cero
  mutate(
    p3051_aux = if_else(is.na(p3054) | p3054 == 0, 1, p3054),
    p3052_aux = if_else(is.na(p3054) | p3054 == 0, 1, p3054),
    p6750_aux = if_else(is.na(p3073) | p3073 == 0, 1, p3073)
  ) %>%
  
  # 3. Calcular variables corregidas
  mutate(
    p3051_corr = p3051 / p3051_aux,
    p3052_corr = p3052 / p3052_aux,
    p6750_corr = p6750 / p6750_aux
  ) %>%
  
  # 4. Sumar ingresos laborales (rowSums ignora NA automáticamente)
  mutate(
    lab_income = rowSums(dplyr::select(., p6500, p3051_corr, p3052_corr, p6750_corr), 
                         na.rm = TRUE)
  ) %>%
  
  # 5. Crear variable de fecha mensual
  mutate(
    fecha = make_date(year = anio, month = as.numeric(mes), day = 1),
    fecha_mensual = floor_date(fecha, "month")
  ) %>%
  
  # 6. Crear variable de trimestre
  mutate(
    trimestre = case_when(
      as.numeric(mes) %in% c(1, 2, 3) ~ 1,
      as.numeric(mes) %in% c(4, 5, 6) ~ 2,
      as.numeric(mes) %in% c(7, 8, 9) ~ 3,
      as.numeric(mes) %in% c(10, 11, 12) ~ 4
    )
  ) %>%
  
  # 7. Crear variable año-trimestre como string
  mutate(
    anio_trim = paste0(anio, " Q", trimestre)
  ) %>%
  
  # 8. Crear fecha trimestral (último mes del trimestre)
  mutate(
    fec_anio_trim = make_date(
      year = anio, 
      month = trimestre * 3, 
      day = 1
    )
  ) %>%
  
  # 9. Crear log del ingreso
  mutate(
    log_ing = log(lab_income + 0.00001)
  ) %>%
  
  # 10. Crear panel id
  group_by(directorio, secuencia_p, orden) %>%
  mutate(id = cur_group_id()) %>%
  ungroup() %>%
  
  # Ordenar por fecha y id (equivalente a xtset)
  arrange(fec_anio_trim, id) %>%
  
  # 11. Crear variable de tratamiento
  mutate(
    tratamiento = if_else(rama4d_r4 %in% c("1103", "1104", "8292"), 1, 0)
  ) %>%
  
  # 12. Crear variable post (asumiendo que 256 es una fecha específica)
  # Nota: ajusta según el formato real de fec_anio_trim en tu caso
  mutate(
    post = if_else((anio == 2023 & trimestre >= 3) | anio > 2023, 1, 0)
  ) %>%
  
  # 13. Ajustar horastot_ci
  mutate(
    horastot_ci = if_else(horastot_ci > 80, 80, horastot_ci)
  ) %>%
  
  # 14. Calcular salario por hora
  mutate(
    salario_hora = inglabo / (horastot_ci * 4),
    log_salario_hora = log(salario_hora),
    tipo_tratamiento = case_when(
      rama4d_r4 %in% c("1103", "1104", "8292", "1089", "1011", "1012", "1040", "1071") ~ "Production",
      rama4d_r4 %in% c("4631", "4632", "4724", "4729") ~ "Commerce",
      T ~ NA_character_
    )
  )

## Creación de tablas para nuevos event study ----

# 1. Definir grupos de tratamiento
grupos_tratamiento <- list(
  nab = c("1103", "1104", "8292"),
  other_food = c("1089", "1011", "1012", "1040", "1071"),
  wholesale = c("4631", "4632"),
  retail = c("4724", "4729")
)

# 2. Definir unrelated control
unrelated_control <- c("4111", "0520", "4921", "2816", "1620", "8412", 
                       "5920", "8530", "3700", "9003", "2732", "6612", 
                       "8211", "6494", "6615", "9006", "6521", "0990", 
                       "2394", "5912", "3822", "2813")

# 3. Crear dummies de trimestre

# datos_ind <- datos_ind %>%
#   mutate(
#     qu = as.factor(fec_anio_trim),
#     qu_num = as.numeric(qu)
  # )

# 4. Función para correr event study
run_event_study <- function(data, grupo_nombre, grupo_trat, tipo_control, var_dep) {
  
  # Preparar datos según tipo de control
  if (tipo_control == "all_others") {
    todos_grupos <- unlist(grupos_tratamiento)
    otros_tratamientos <- todos_grupos[!todos_grupos %in% grupo_trat]
    data_modelo <- data %>%
      filter(!rama4d_r4 %in% otros_tratamientos)
    
  } else {
    data_modelo <- data %>%
      filter(rama4d_r4 %in% c(grupo_trat, unrelated_control))
  }
  
  # ✅ CREAR qu_num DESPUÉS del filtro y la variable tratamiento
  data_modelo <- data_modelo %>%
    mutate(
      tratamiento = if_else(rama4d_r4 %in% grupo_trat, 1, 0),
      qu_factor = as.factor(fec_anio_trim),
      qu_num = as.numeric(qu_factor)
    )
  
  # Fórmula del modelo
  formula_str <- paste0(
    var_dep, " ~ ",
    "i(qu_num, tratamiento, ref = 8)",
    " | rama4d_r4 + fec_anio_trim"
  )
  
  # ✅ Usar tipo de error según número de clusters
  if (tipo_control == "all_others") {
    # Muchos clusters: usar clustering con ajustes
    modelo <- feols(
      as.formula(formula_str),
      data = data_modelo,
      cluster = ~rama4d_r4,
      ssc = ssc(adj = TRUE, cluster.adj = TRUE)
    )
  } else {
    # Pocos clusters: usar errores robustos
    modelo <- feols(
      as.formula(formula_str),
      data = data_modelo,
      vcov = "hetero"
    )
  }
  
  # Extraer coeficientes
  coefs <- broom::tidy(modelo, conf.int = TRUE) %>%
    filter(str_detect(term, "qu_num")) %>%
    mutate(
      trimestre = str_extract(term, "\\d+"),
      trimestre = as.numeric(trimestre),
      grupo = grupo_nombre,
      control = tipo_control,
      var_dep = var_dep
    ) %>%
    dplyr::select(grupo, control, var_dep, trimestre, 
                  estimate, std.error, conf.low, conf.high, p.value)
  
  return(coefs)
}

# 5. Correr todos los modelos
resultados <- expand_grid(
  grupo = names(grupos_tratamiento),
  control = c("all_others", "unrelated_control"),
  var_dep = c("log_ing", "log_salario_hora")
) %>%
  pmap_dfr(function(grupo, control, var_dep) {
    cat("Corriendo:", grupo, "-", control, "-", var_dep, "\n")
    
    run_event_study(
      data = datos_ind,
      grupo_nombre = grupo,
      grupo_trat = grupos_tratamiento[[grupo]],
      tipo_control = control,
      var_dep = var_dep
    )
  })

# 6. Crear etiquetas de trimestre
resultados <- resultados %>%
  mutate(
    trimestre_label = case_when(
      trimestre == 1 ~ "2022q1",
      trimestre == 2 ~ "2022q2",
      trimestre == 3 ~ "2022q3",
      trimestre == 4 ~ "2022q4",
      trimestre == 5 ~ "2023q1",
      trimestre == 6 ~ "2023q2",
      trimestre == 7 ~ "2023q3",
      trimestre == 8 ~ "2023q4 (t=0)",
      trimestre == 9 ~ "2024q1",
      trimestre == 10 ~ "2024q2",
      trimestre == 11 ~ "2024q3",
      trimestre == 12 ~ "2024q4"
    ),
    periodo = if_else(trimestre <= 7, "pre", "post")
  )

# 7. Exportar resultados
# Formato largo
write_csv(resultados, 
          glue("{path}/Segundo documento/Salidas/csv/event_study_resultados_completo.csv")
)

# Formato ancho (más fácil de leer)

resultados_ancho <- resultados %>%
  dplyr::select(grupo, control, var_dep, trimestre_label, estimate, std.error, p.value) %>%
  pivot_wider(
    names_from = c(control, var_dep),
    values_from = c(estimate, std.error, p.value),
    names_sep = "_"
  )

openxlsx::write.xlsx(
  list(
    "Completo" = resultados,
    "Formato_ancho" = resultados_ancho
  ),
  glue("{path}/Segundo documento/Salidas/csv/event_study_resultados.xlsx")
)

# ✅ DIAGNÓSTICO: Verificar número de clusters por especificación
diagnostico_clusters <- expand_grid(
  grupo = names(grupos_tratamiento),
  control = c("all_others", "unrelated_control")
) %>%
  pmap_dfr(function(grupo, control) {
    
    if (control == "all_others") {
      todos_grupos <- unlist(grupos_tratamiento)
      otros_tratamientos <- todos_grupos[!todos_grupos %in% grupos_tratamiento[[grupo]]]
      data_temp <- datos_ind %>%
        filter(!rama4d_r4 %in% otros_tratamientos)
    } else {
      data_temp <- datos_ind %>%
        filter(rama4d_r4 %in% c(grupos_tratamiento[[grupo]], unrelated_control))
    }
    
    tibble(
      grupo = grupo,
      control = control,
      n_clusters = n_distinct(data_temp$rama4d_r4),
      n_obs = nrow(data_temp),
      n_tratados = sum(data_temp$rama4d_r4 %in% grupos_tratamiento[[grupo]])
    )
  })

print("=== DIAGNÓSTICO DE CLUSTERS ===")
print(diagnostico_clusters)

# Guardar diagnóstico
write_csv(diagnostico_clusters,
          glue("{path}/Segundo documento/Salidas/csv/diagnostico_clusters.csv"))

# =======================================================

# Gráficas de Event Study -----
resultados <- resultados %>% 
  dplyr::mutate(
    control = case_when(
      control == "all_others" ~ "All sectors",
      T ~ "Unrelated control"
    ),
    grupo = case_when(
      grupo == "nab" ~ "Non-alcholic beverage",
      grupo == "other_food" ~ "Other food",
      grupo == "wholesale" ~ "Wholesale",
      T ~ "Retail"
    )
  ) %>% 
  dplyr::mutate(
    tipo = case_when(
      grupo %in% c("Non-alcholic beverage", "Other food") ~ "production",
      T ~ "commerce"
    )
  )

tipos <- c("production", "commerce")
variable_dependiente <- c("log_ing", "log_salario_hora")

# TODAS las combinaciones

parametros <- expand_grid(
  tipo = tipos,
  var_dep = variable_dependiente
)

## Apartado gráficas event stidy solo para all categories ----

datos_fantasma <- resultados %>%
  filter(trimestre == 9) %>%  # Usar estructura de 2024q1
  mutate(
    trimestre = 8,
    trimestre_label = "2023q4 (t=0)",
    estimate = NA,        # Coeficiente = 0 por ser referencia
    conf.low = NA,
    conf.high = NA,
    std.error = NA,
    p.value = NA
  ) %>%
  distinct(grupo, control, var_dep, tipo, .keep_all = TRUE)

# Unir con datos originales
resultados_completo <- bind_rows(resultados, datos_fantasma) %>%
  arrange(grupo, control, var_dep, trimestre)

# Salario - hora

grafica_sala_hora_pro <- resultados_completo %>%
  filter(
    control == "All sectors",
    var_dep == "log_salario_hora",
    tipo == "production"
  ) %>% 
  ggplot(
    aes(
      x = trimestre_label,
      y = estimate,
      color = grupo
    )
  ) +
  geom_vline(
    xintercept = "2023q4 (t=0)",  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "black" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = trimestre_label,
      ymin = conf.low,
      ymax = conf.high
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  labs(
    title = "Production sector",
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  # coord_flip() +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(
      size = 15,
      face = "bold",
      hjust = 0.5
      ),
    legend.text = element_text(
      size = 12
    ),
    axis.text = element_text(
      size = 12,
    ),
    axis.text.x = element_text(
      angle = 90
    ),
    axis.title = element_text(
      size = 12
    )
  )

grafica_sala_hora_comer <- resultados_completo %>%
  filter(
    control == "All sectors",
    var_dep == "log_salario_hora",
    tipo == "commerce"
  ) %>% 
  ggplot(
    aes(
      x = trimestre_label,
      y = estimate,
      color = grupo
    )
  ) +
  geom_vline(
    xintercept = "2023q4 (t=0)",  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "black" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = trimestre_label,
      ymin = conf.low,
      ymax = conf.high
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  labs(
    title = "Commerce sector",
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  # coord_flip() +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(
      size = 15,
      face = "bold",
      hjust = 0.5
    ),
    legend.text = element_text(
      size = 12
    ),
    axis.text = element_text(
      size = 12,
    ),
    axis.text.x = element_text(
      angle = 90
    ),
    axis.title = element_text(
      size = 12
    )
  )

grafica_sala_hora <- grafica_sala_hora_pro + grafica_sala_hora_comer

ggsave(
  glue("{path}/Segundo documento/Graficas/event_study_nuevo_all_categories_salario_hora.pdf"),
  grafica_sala_hora,
  width = 10,
  height = 6,
  dpi = 300
)

# Log salario

grafica_log_ing_pro <- resultados_completo %>%
  filter(
    control == "All sectors",
    var_dep == "log_ing",
    tipo == "production"
  ) %>% 
  ggplot(
    aes(
      x = trimestre_label,
      y = estimate,
      color = grupo
    )
  ) +
  geom_vline(
    xintercept = "2023q4 (t=0)",  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "black" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = trimestre_label,
      ymin = conf.low,
      ymax = conf.high
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  labs(
    title = "Production sector",
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  # coord_flip() +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(
      size = 15,
      face = "bold",
      hjust = 0.5
    ),
    legend.text = element_text(
      size = 12
    ),
    axis.text = element_text(
      size = 12,
    ),
    axis.text.x = element_text(
      angle = 90
    ),
    axis.title = element_text(
      size = 12
    )
  )

grafica_log_ing_comer <- resultados_completo %>%
  filter(
    control == "All sectors",
    var_dep == "log_ing",
    tipo == "commerce"
  ) %>% 
  ggplot(
    aes(
      x = trimestre_label,
      y = estimate,
      color = grupo
    )
  ) +
  geom_vline(
    xintercept = "2023q4 (t=0)",  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "black" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = trimestre_label,
      ymin = conf.low,
      ymax = conf.high
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  labs(
    title = "Commerce sector",
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  # coord_flip() +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(
      size = 15,
      face = "bold",
      hjust = 0.5
    ),
    legend.text = element_text(
      size = 12
    ),
    axis.text = element_text(
      size = 12,
    ),
    axis.text.x = element_text(
      angle = 90
    ),
    axis.title = element_text(
      size = 12
    )
  )

grafica_log_ing <- grafica_log_ing_pro + grafica_log_ing_comer

ggsave(
  glue("{path}/Segundo documento/Graficas/event_study_nuevo_all_categories_log_ing.pdf"),
  grafica_log_ing,
  width = 10,
  height = 6,
  dpi = 300
)

# Fin del apartado de all categories

funcion_graficas <- function(tipo, var_dep) {
  
  tipo_filtro <- tipo
  var_filtro <- var_dep
  # PASO 1: Filtrar
  datos_plot <- resultados %>% 
    filter(
      tipo == tipo_filtro,
      var_dep == var_filtro
    )
  
  # PASO 2: Verificar qué grupos hay
  cat("\n=== Tipo:", tipo, "- Variable:", var_dep, "===\n")
  cat("Grupos únicos:", unique(datos_plot$grupo), "\n")
  cat("Número de filas:", nrow(datos_plot), "\n")
  
  # PASO 3: Graficar
  grafica <- datos_plot %>%
    ggplot(
      aes(
        x = trimestre_label,
        y = estimate,
        color = grupo
      )
    ) +
    geom_vline(
      xintercept = "2023q3",  
      linewidth = 1.2,
      linetype = "dashed",
      color = "gray50" 
    ) +
    geom_hline(
      yintercept = 0,  
      linewidth = 1.2,
      linetype = "dashed",
      color = "black" 
    ) +
    geom_point(
      size = 2,
      position = position_dodge(width = 0.5)
    ) +
    geom_errorbar(
      aes(
        x = trimestre_label,
        ymin = conf.low,
        ymax = conf.high
      ),
      width = 0.2,
      position = position_dodge(width = 0.5)
    ) +
    labs(
      x = "",
      y = "Coefficient",
      color = ""
    ) +
    # coord_flip() +
    theme_minimal() +
    theme(
      legend.position = "bottom",
      strip.text = element_text(
        size = 15,
        face = "bold"
      ),
      legend.text = element_text(
        size = 12
      ),
      axis.text = element_text(
        size = 12,
      ),
      axis.text.x = element_text(
        angle = 90
      ),
      axis.title = element_text(
        size = 12
      )
    ) +
    facet_wrap(~control)
  
  ggsave(
    glue("{path}/Segundo documento/Graficas/event_study_nuevo_{tipo}_{var_dep}.pdf"),
    grafica,
    width = 10,
    height = 6,
    dpi = 300
  )
  
  return(grafica)
}

# Generar todas las gráficas
pmap(parametros, funcion_graficas)

#### Unrelated event study ---

## Apartado gráficas event stidy solo para unrelated ----

resultados <- read.csv(
  glue("{path}/Segundo documento/Salidas/csv/event_study_resultados_completo.csv")
)

datos_fantasma <- resultados %>%
  filter(trimestre == 9) %>%  # Usar estructura de 2024q1
  mutate(
    trimestre = 8,
    trimestre_label = "2023q4 (t=0)",
    estimate = NA,        # Coeficiente = 0 por ser referencia
    conf.low = NA,
    conf.high = NA,
    std.error = NA,
    p.value = NA
  ) %>%
  distinct(grupo, control, var_dep, tipo, .keep_all = TRUE)

# Unir con datos originales
resultados_completo_uc <- bind_rows(resultados, datos_fantasma) %>%
  arrange(grupo, control, var_dep, trimestre)

# Salario - hora

grafica_sala_hora_pro_uc <- resultados_completo_uc %>%
  filter(
    control != "All sectors",
    var_dep == "log_salario_hora",
    tipo == "production"
  ) %>% 
  ggplot(
    aes(
      x = trimestre_label,
      y = estimate,
      color = grupo
    )
  ) +
  geom_vline(
    xintercept = "2023q4 (t=0)",  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "black" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = trimestre_label,
      ymin = conf.low,
      ymax = conf.high
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  labs(
    title = "Production sector",
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  # coord_flip() +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(
      size = 15,
      face = "bold",
      hjust = 0.5
    ),
    legend.text = element_text(
      size = 12
    ),
    axis.text = element_text(
      size = 12,
    ),
    axis.text.x = element_text(
      angle = 90
    ),
    axis.title = element_text(
      size = 12
    )
  )

grafica_sala_hora_comer_uc <- resultados_completo_uc %>%
  filter(
    control != "All sectors",
    var_dep == "log_salario_hora",
    tipo == "commerce"
  ) %>% 
  ggplot(
    aes(
      x = trimestre_label,
      y = estimate,
      color = grupo
    )
  ) +
  geom_vline(
    xintercept = "2023q4 (t=0)",  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "black" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = trimestre_label,
      ymin = conf.low,
      ymax = conf.high
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  labs(
    title = "Commerce sector",
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  # coord_flip() +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(
      size = 15,
      face = "bold",
      hjust = 0.5
    ),
    legend.text = element_text(
      size = 12
    ),
    axis.text = element_text(
      size = 12,
    ),
    axis.text.x = element_text(
      angle = 90
    ),
    axis.title = element_text(
      size = 12
    )
  )

grafica_sala_hora_uc <- grafica_sala_hora_pro_uc + grafica_sala_hora_comer_uc

ggsave(
  glue("{path}/Segundo documento/Graficas/event_study_nuevo_unrelated_control_salario_hora.pdf"),
  grafica_sala_hora_uc,
  width = 10,
  height = 6,
  dpi = 300
)

# Log salario

grafica_log_ing_pro_uc <- resultados_completo_uc %>%
  filter(
    control != "All sectors",
    var_dep == "log_ing",
    tipo == "production"
  ) %>% 
  ggplot(
    aes(
      x = trimestre_label,
      y = estimate,
      color = grupo
    )
  ) +
  geom_vline(
    xintercept = "2023q4 (t=0)",  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "black" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = trimestre_label,
      ymin = conf.low,
      ymax = conf.high
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  labs(
    title = "Production sector",
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  # coord_flip() +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(
      size = 15,
      face = "bold",
      hjust = 0.5
    ),
    legend.text = element_text(
      size = 12
    ),
    axis.text = element_text(
      size = 12,
    ),
    axis.text.x = element_text(
      angle = 90
    ),
    axis.title = element_text(
      size = 12
    )
  )

grafica_log_ing_comer_uc <- resultados_completo_uc %>%
  filter(
    control != "All sectors",
    var_dep == "log_ing",
    tipo == "commerce"
  ) %>% 
  ggplot(
    aes(
      x = trimestre_label,
      y = estimate,
      color = grupo
    )
  ) +
  geom_vline(
    xintercept = "2023q4 (t=0)",  
    linewidth = 1.2,
    linetype = "dashed",
    color = "gray50" 
  ) +
  geom_hline(
    yintercept = 0,  
    linewidth = 1.2,
    linetype = "dashed",
    color = "black" 
  ) +
  geom_point(
    size = 2,
    position = position_dodge(width = 0.5)
  ) +
  geom_errorbar(
    aes(
      x = trimestre_label,
      ymin = conf.low,
      ymax = conf.high
    ),
    width = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  labs(
    title = "Commerce sector",
    x = "",
    y = "Coefficient",
    color = ""
  ) +
  # coord_flip() +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(
      size = 15,
      face = "bold",
      hjust = 0.5
    ),
    legend.text = element_text(
      size = 12
    ),
    axis.text = element_text(
      size = 12,
    ),
    axis.text.x = element_text(
      angle = 90
    ),
    axis.title = element_text(
      size = 12
    )
  )

grafica_log_ing_uc <- grafica_log_ing_pro_uc + grafica_log_ing_comer_uc

ggsave(
  glue("{path}/Segundo documento/Graficas/event_study_nuevo_unrelated_log_ing.pdf"),
  grafica_log_ing_uc,
  width = 10,
  height = 6,
  dpi = 300
)

# Fin del apartado de all categories

funcion_graficas <- function(tipo, var_dep) {
  
  tipo_filtro <- tipo
  var_filtro <- var_dep
  # PASO 1: Filtrar
  datos_plot <- resultados %>% 
    filter(
      tipo == tipo_filtro,
      var_dep == var_filtro
    )
  
  # PASO 2: Verificar qué grupos hay
  cat("\n=== Tipo:", tipo, "- Variable:", var_dep, "===\n")
  cat("Grupos únicos:", unique(datos_plot$grupo), "\n")
  cat("Número de filas:", nrow(datos_plot), "\n")
  
  # PASO 3: Graficar
  grafica <- datos_plot %>%
    ggplot(
      aes(
        x = trimestre_label,
        y = estimate,
        color = grupo
      )
    ) +
    geom_vline(
      xintercept = "2023q3",  
      linewidth = 1.2,
      linetype = "dashed",
      color = "gray50" 
    ) +
    geom_hline(
      yintercept = 0,  
      linewidth = 1.2,
      linetype = "dashed",
      color = "black" 
    ) +
    geom_point(
      size = 2,
      position = position_dodge(width = 0.5)
    ) +
    geom_errorbar(
      aes(
        x = trimestre_label,
        ymin = conf.low,
        ymax = conf.high
      ),
      width = 0.2,
      position = position_dodge(width = 0.5)
    ) +
    labs(
      x = "",
      y = "Coefficient",
      color = ""
    ) +
    # coord_flip() +
    theme_minimal() +
    theme(
      legend.position = "bottom",
      strip.text = element_text(
        size = 15,
        face = "bold"
      ),
      legend.text = element_text(
        size = 12
      ),
      axis.text = element_text(
        size = 12,
      ),
      axis.text.x = element_text(
        angle = 90
      ),
      axis.title = element_text(
        size = 12
      )
    ) +
    facet_wrap(~control)
  
  ggsave(
    glue("{path}/Segundo documento/Graficas/event_study_nuevo_{tipo}_{var_dep}.pdf"),
    grafica,
    width = 10,
    height = 6,
    dpi = 300
  )
  
  return(grafica)
}

# Generar todas las gráficas
pmap(parametros, funcion_graficas)

