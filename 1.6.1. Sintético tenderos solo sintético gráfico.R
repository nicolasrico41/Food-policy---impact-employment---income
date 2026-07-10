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

path <- "C:/Users/Usuario/Universidad del rosario/Envejecimiento y Food Policy Economia - Documentos/Food Policy"

## Data

datos_ind <- haven::read_dta(
  glue("{path}/Datos_procesados/GEIH/GEIH_caracteristicas_ocupados_depurada.dta")
)

## Procesamiento de datos inicial ----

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
  ) %>% 
  # Crear variable collar
  dplyr::mutate(
    collar = case_when(
      oficio_c8 > 0 & oficio_c8 < 5000 ~ "Blue collar",
      T ~ "White collar"
    )
  ) %>% 
  # Crear vartiable de educación
  dplyr::mutate(
    niv_edu_3 = case_when(
      p3042 <= 3 | p3042 == 99 ~ 0,
      p3042 >= 4 & p3042 <= 7 ~ 1,
      T ~ 3,
    )
  ) %>% 
  # Crear variable de grupo de edad 
  dplyr::mutate(
    grupo_edad = case_when(
      as.numeric(p6040) >= 15 & as.numeric(p6040) < 30 ~ 1,
      as.numeric(p6040) >= 30 & as.numeric(p6040) < 45 ~ 2,
      as.numeric(p6040) >= 45 & as.numeric(p6040) < 60 ~ 3,
      as.numeric(p6040) >= 60 ~ 4,
      T ~ NA_integer_
    )
  )

## Generar variables independientes y dependientes ----

var_dep <- c("log_ing", "log_emp", "log_mean_hora_salario", 
             "hora_mean_interp", "informalidad_interp") ## hora_mean no estaba, pero toca incluirlo
# solo_info <- c("log_informalidad")

## Procesamiento para panel por sectores ----

# Se filtra los registros para quedarse únicamente con los tenderos

datos_ind <- datos_ind %>% 
  dplyr::mutate(
    tenderos = case_when(
      rama4d_r4 %in% c("4729", "4724", "4755", "4711") & 
        p3069 <= 4 & 
        p7077 %in% c("1", "2", "3", "7", "8") ~ 1,
      rama4d_r4 %in% c("4729", "4724", "4755", "4711") ~ 0,
      TRUE ~ NA_integer_
    ) 
  ) %>% 
  dplyr::filter(
    tenderos != 0 | is.na(tenderos)
  )


data_obs <- datos_ind %>% 
  group_by(anio, trimestre, rama4d_r4) %>% 
  summarise(
    ing_total = sum(lab_income * fex_c18, na.rm = TRUE),
    emp_total = sum(fex_c18, na.rm = TRUE),
    hora_mean = mean(horastot_ci, na.rm = TRUE),
    mean_salario_hora = mean(salario_hora, na.rm = TRUE),
    informalidad_n = sum(informal_ci*fex_c18, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  mutate(
    time = as.yearqtr(paste(anio, trimestre), format = "%Y %q"),
    informalidad = informalidad_n / emp_total
  )

# Crear secuencia completa de tiempos
tiempos <- sort(unique(data_obs$time))
tiempos_num <- as.numeric(tiempos)

# Completar panel con NA
data_obs <- data_obs %>%
  tidyr::complete(
    rama4d_r4,
    time = tiempos,
    fill = list(
      ing_total = NA_real_,
      emp_total = NA_real_,
      hora_mean = NA_real_,
      mean_salario_hora = NA_real_,
      informalidad = NA_real_
    )
  )

# Contar huecos y eliminar sectores con muchos NA
contar_huecos <- data_obs %>% 
  filter(is.na(hora_mean)) %>% 
  group_by(rama4d_r4) %>% 
  summarise(nulos = n()) %>% 
  arrange(desc(nulos)) %>% 
  filter(nulos > 4)

actividades_fuera <- unique(contar_huecos$rama4d_r4)

data_obs <- data_obs %>% 
  filter(!rama4d_r4 %in% actividades_fuera)

# Re-completar después de filtrar
data_obs <- data_obs %>%
  ungroup() %>%
  tidyr::complete(
    rama4d_r4,
    time = sort(unique(time)),
    fill = list(
      ing_total = NA_real_,
      emp_total = NA_real_,
      hora_mean = NA_real_,
      mean_salario_hora = NA_real_,
      informalidad = NA_real_
    )
  ) %>%
  group_by(rama4d_r4) %>%
  arrange(time) %>%
  # Interpolación lineal
  mutate(
    ing_total_interp = na.approx(
      ing_total,
      x = as.numeric(time),
      na.rm = FALSE,
      rule = 2
    ),
    emp_total_interp = na.approx(
      emp_total,
      x = as.numeric(time),
      na.rm = FALSE,
      rule = 2
    ),
    hora_mean_interp = na.approx(
      hora_mean,
      x = as.numeric(time),
      na.rm = FALSE,
      rule = 2
    ),
    mean_salario_hora_interp = na.approx(
      mean_salario_hora,
      x = as.numeric(time),
      na.rm = FALSE,
      rule = 2
    ),
    informalidad_interp = na.approx(
      informalidad,
      x = as.numeric(time),
      na.rm = FALSE,
      rule = 2
    )
  ) %>%
  # Last observation carried forward/backward
  mutate(
    ing_total_interp = na.locf(ing_total_interp, na.rm = FALSE),
    ing_total_interp = na.locf(ing_total_interp, fromLast = TRUE, na.rm = FALSE),
    emp_total_interp = na.locf(emp_total_interp, na.rm = FALSE),
    emp_total_interp = na.locf(emp_total_interp, fromLast = TRUE, na.rm = FALSE),
    hora_mean_interp = na.locf(hora_mean_interp, na.rm = FALSE),
    hora_mean_interp = na.locf(hora_mean_interp, fromLast = TRUE, na.rm = FALSE),
    mean_salario_hora_interp = na.locf(mean_salario_hora_interp, na.rm = FALSE),
    mean_salario_hora_interp = na.locf(mean_salario_hora_interp, fromLast = TRUE, na.rm = FALSE),
    informalidad_interp = na.locf(informalidad_interp, na.rm = FALSE),
    informalidad_interp = na.locf(informalidad_interp, fromLast = TRUE, na.rm = FALSE)
  ) %>%
  ungroup()

# Crear variables finales con logs y tratamiento ----

todos_codigos <- c("4729", "4724", "4755", "4711")

data_obs <- data_obs %>% 
  mutate(
    log_ing = log(ing_total_interp + 0.0001),
    log_emp = log(emp_total_interp + 0.0001),
    log_mean_hora_salario = log(mean_salario_hora_interp + 0.0001),
    log_informalidad = log(informalidad_interp + 0.0001),
    treatment = case_when(
      rama4d_r4 %in% todos_codigos & time >= as.yearqtr("2023 Q3") ~ 1,
      TRUE ~ 0
    )
  )

# Función para correr con las distintas variables dependientes ----

geih_bal <- makeBalancedPanel(
  data_obs,
  idname = "rama4d_r4",
  tname  = "time"
)

## Verificar consistencia de la función desde acá -----

funcion_sdid <- function(x){
  
  cat("Procesando variable:", x, "\n")
  
  # Verificar que la variable existe en los datos
  if (!x %in% colnames(geih_bal)) {
    stop(paste("La variable", x, "no existe en los datos"))
  }
  
  # Verificar que no hay valores faltantes en las variables clave
  required_vars <- c("rama4d_r4", "time", x, "treatment")
  missing_vars <- required_vars[!required_vars %in% colnames(geih_bal)]
  
  if (length(missing_vars) > 0) {
    stop(paste("Las siguientes variables no existen en los datos:", paste(missing_vars, collapse = ", ")))
  }
  
  # Verificar datos faltantes
  na_check <- sapply(geih_bal[required_vars], function(col) sum(is.na(col)))
  if (any(na_check > 0)) {
    cat("Advertencia: Se encontraron valores faltantes en:\n")
    print(na_check[na_check > 0])
  }
  
  # Verificar la estructura de los datos
  cat("Dimensiones de los datos:", dim(geih_bal), "\n")
  cat("Número de unidades únicas:", length(unique(geih_bal$rama4d_r4)), "\n")
  cat("Número de períodos únicos:", length(unique(geih_bal$time)), "\n")
  cat("Valores únicos de treatment:", unique(geih_bal$treatment), "\n")
  
  # Intentar crear el panel con manejo de errores
  tryCatch({
    panel <- synthdid::panel.matrices(
      geih_bal,
      unit      = "rama4d_r4",
      time      = "time",
      outcome   = x,         
      treatment = "treatment"
    )
    
    # Verificar que el panel se creó correctamente
    if (is.null(panel) || is.null(panel$Y) || is.null(panel$N0) || is.null(panel$T0)) {
      stop("El panel no se creó correctamente")
    }
    
    cat("Panel creado exitosamente para variable:", x, "\n")
    cat("Dimensiones de Y:", dim(panel$Y), "\n")
    cat("N0:", panel$N0, ", T0:", panel$T0, "\n")
    
  }, error = function(e) {
    cat("Error al crear el panel para variable", x, ":\n")
    cat("Mensaje de error:", e$message, "\n")
    return(NULL)
  })
  
  # Si llegamos aquí, el panel se creó exitosamente
  tau_hat <- synthdid::synthdid_estimate(
    panel$Y, panel$N0, panel$T0
  )
  
  ## Extraer pesos del sintético ----
  
  res <- summary(tau_hat)
  
  # Extrae la tabla de controles: filas = sector, columna = peso omega
  df_omega <- as.data.frame(res$controls)
  df_omega$sector <- rownames(df_omega)
  colnames(df_omega)[1] <- "omega"
  
  # Ordena por peso descendente
  df_omega <- df_omega %>% 
    rename(peso = omega) %>% 
    arrange(desc(peso)) %>% 
    dplyr::select(sector, peso)
  
  openxlsx::write.xlsx(df_omega,
                       glue("{path}/Segundo documento/Salidas/xlsx/pesos_sectores_synthdid_{x}_tenderos.xlsx"))
  
  ## Gráfica de sintético y diferencias en diferencias sintético ----
  
  # Efecto del tratamiento
  efect_graph <- plot(tau_hat,overlay = 1,
                      facet.vertical=FALSE,
                      se.method='placebo',
                      line.width = 1,
                      effect.alpha = 0,
                      effect.curvature = 0) +
    theme(
      legend.position = "bottom",
      axis.text = element_text(size = 15),
      legend.text = element_text(size = 15),
      legend.title = element_text(size = 15),
      strip.text = element_text(size = 18,
                                face = "bold")
    )
  
  ggsave(
    glue("{path}/Segundo documento/Graficas/synth_did_{x}_tenderos_sinlineas.pdf"),
    efect_graph,
    width = 14,
    height = 10,
    dpi = 300
  )
  
  # Gráfico de contribuciones
  contributions_graph <- synthdid_units_plot(
    tau_hat,
    se.method = 'placebo'
  )
  
  ## Gráfico que junta las tres metodologías ----
  
  tau_sc <- synthdid::sc_estimate(panel$Y, panel$N0, panel$T0)
  
  ## Extraer pesos del sintético ----
  
  res_sc <- summary(tau_sc)
  
  # Extrae la tabla de controles: filas = sector, columna = peso omega
  df_omega_sc <- as.data.frame(res_sc$controls)
  df_omega_sc$sector <- rownames(df_omega_sc)
  colnames(df_omega_sc)[1] <- "omega"
  
  # Ordena por peso descendente
  df_omega_sc <- df_omega_sc %>% 
    rename(peso = omega) %>% 
    arrange(desc(peso)) %>% 
    dplyr::select(sector, peso)
  
  openxlsx::write.xlsx(df_omega_sc,
                       glue("{path}/Segundo documento/Salidas/xlsx/pesos_sectores_sc_{x}_tenderos.xlsx"))
  
  ## Replicar para las otras metodologías y otras variables
  
  tau_did <- synthdid::did_estimate(panel$Y, panel$N0, panel$T0)
  
  ### Mirar intervalos de confiaza para ver si es significativo ----
  
  se_tau_hat <- sqrt(vcov(tau_hat, method = "placebo"))
  se_tau_sc <- sqrt(vcov(tau_sc, method = "placebo"))
  se_tau_did <- sqrt(vcov(tau_did, method = "placebo"))
  
  results <- tibble(
    Model     = c("SynthDiD", "SynthControl", "Diff-in-Diff"),
    Estimate  = c(tau_hat, tau_sc, tau_did),
    `Std. Error` = c(se_tau_hat, se_tau_sc, se_tau_did)
  ) %>%
    mutate(
      `CI Lower` = Estimate - 1.96 * `Std. Error`,
      `CI Upper` = Estimate + 1.96 * `Std. Error`
    )
  
  print(results)
  latex_code <- kable(
    results,
    format    = "latex",
    booktabs  = TRUE,
    digits    = 2,
    col.names = c("Model", "Estimate", "Std. Error", "CI Lower", "CI Upper"),
    caption   = "95\\% Confidence Intervals by Method"
  )
  cat(
    latex_code,
    file = glue("{path}/Segundo documento/Salidas/xlsx/results_{x}_tenderos.txt"),
    sep = "\n"
  )
  
  #*mmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmm#
  
  estimates <- list(tau_did, tau_sc, tau_hat)
  
  names(estimates) <-  c('Diff-in-Diff', 'Synthetic Control', 'Synthetic Diff-in-Diff')
  
  graph_holistic <- synthdid::synthdid_plot(estimates,
                                            overlay = 1,
                                            facet.vertical=FALSE,
                                            se.method='placebo',
                                            line.width = 1,
                                            effect.alpha = 0,
                                            effect.curvature = 0) +
    theme(
      legend.position = "bottom",
      axis.text = element_text(size = 15),
      legend.text = element_text(size = 15),
      legend.title = element_text(size = 15),
      strip.text = element_text(size = 18,
                                face = "bold")
    )
  
  ggsave(
    glue("{path}/Segundo documento/Graficas/all_methods_{x}_vertical_tenderos.pdf"),
    graph_holistic,
    width = 14,
    height = 10,
    dpi = 300
  )
  
  graph_holistic_ver_sinli <- synthdid::synthdid_plot(estimates,
                                                      diagram.alpha = 0,
                                                      facet.vertical=FALSE,
                                                      se.method='placebo',
                                                      line.width = 1,
                                                      effect.alpha = 0,
                                                      effect.curvature = 0) +
    theme(
      legend.position = "bottom",
      axis.text = element_text(size = 15),
      legend.text = element_text(size = 15),
      legend.title = element_text(size = 15),
      strip.text = element_text(size = 18,
                                face = "bold")
    )
  
  ggsave(
    glue("{path}/Segundo documento/Graficas/all_methods_{x}_vertical_sinlineas_tenderos.pdf"),
    graph_holistic_ver_sinli,
    width = 14,
    height = 10,
    dpi = 300
  )
  
  graph_holistic_hotizontal <- synthdid::synthdid_plot(estimates,
                                                       se.method='placebo',
                                                       line.width = 1,
                                                       effect.alpha = 0,
                                                       effect.curvature = 0) +
    theme(
      legend.position = "bottom",
      axis.text = element_text(size = 15),
      legend.text = element_text(size = 15),
      legend.title = element_text(size = 15),
      strip.text = element_text(size = 18,
                                face = "bold")
    )
  
  ggsave(
    glue("{path}/Segundo documento/Graficas/all_methods_{x}_horizontal_tenderos.pdf"),
    graph_holistic_hotizontal,
    width = 14,
    height = 10,
    dpi = 300
  )
  
  cat("Procesamiento completado para variable:", x, "\n\n")
}

# Ejecutar con manejo de errores para cada variable
for (var in var_dep) {
  tryCatch({
    funcion_sdid(var)
  }, error = function(e) {
    cat("Error procesando variable", var, ":\n")
    cat("Mensaje:", e$message, "\n\n")
  })
}
