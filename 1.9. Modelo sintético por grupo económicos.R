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

## Definir grupos de tratamiento ----

grupos_tratamiento <- list(
  nab = c("1103", "1104", "8292"),
  other_food = c("1089", "1011", "1012", "1040", "1071"),
  wholesale = c("4631", "4632"),
  retail = c("4724", "4729")
)

# Todos los sectores tratados (para filtros)
todos_tratados <- unlist(grupos_tratamiento, use.names = FALSE)

## Generar variables independientes y dependientes ----

var_dep <- c("log_ing", "log_emp", "log_mean_hora_salario", "hora_mean_interp", "informalidad_interp") ## hora_mean no estaba, pero toca incluirlo

## FUNCIÓN sacar modelo grupos tratamiento ----


funcion_synh_grupos <- function(y, z, nombre_grupo) {
  
  cat("\n========================================\n")
  cat("Procesando:\n")
  cat("  Variable dependiente:", z, "\n")
  cat("  Grupo tratamiento:", nombre_grupo, "\n")
  cat("========================================\n")
  
  # Filtrar y agregar datos
  data_obs <- datos_ind %>% 
    group_by(anio, trimestre, rama4d_r4) %>% 
    summarise(
      ing_total         = sum(lab_income * fex_c18, na.rm = TRUE),
      emp_total         = sum(fex_c18, na.rm = TRUE),
      hora_mean         = mean(horastot_ci, na.rm = TRUE),
      mean_salario_hora = mean(salario_hora, na.rm = TRUE),
      informalidad_n    = sum(informal_ci * fex_c18, na.rm = TRUE),
      .groups = "drop"
    ) %>% 
    mutate(
      time         = as.yearqtr(paste(anio, trimestre), format = "%Y %q"),
      informalidad = informalidad_n / emp_total
    )
  
  # Crear secuencia completa de tiempos y completar panel
  tiempos <- sort(unique(data_obs$time))
  
  data_obs <- data_obs %>%
    tidyr::complete(
      rama4d_r4,
      time = tiempos,
      fill = list(
        ing_total         = NA_real_,
        emp_total         = NA_real_,
        hora_mean         = NA_real_,
        mean_salario_hora = NA_real_,
        informalidad      = NA_real_
      )
    )
  
  # Eliminar sectores con demasiados NA (más de 4 periodos)
  contar_huecos <- data_obs %>% 
    filter(is.na(hora_mean)) %>% 
    group_by(rama4d_r4) %>% 
    summarise(nulos = n()) %>% 
    filter(nulos > 4)
  
  actividades_fuera <- unique(contar_huecos$rama4d_r4)
  
  data_obs <- data_obs %>% 
    filter(!rama4d_r4 %in% actividades_fuera)
  
  # Re-completar e interpolar
  data_obs <- data_obs %>%
    ungroup() %>%
    tidyr::complete(
      rama4d_r4,
      time = sort(unique(time)),
      fill = list(
        ing_total         = NA_real_,
        emp_total         = NA_real_,
        hora_mean         = NA_real_,
        mean_salario_hora = NA_real_,
        informalidad      = NA_real_
      )
    ) %>%
    group_by(rama4d_r4) %>%
    arrange(time) %>%
    mutate(
      across(
        c(ing_total, emp_total, hora_mean, mean_salario_hora, informalidad),
        ~ na.approx(.x, x = as.numeric(time), na.rm = FALSE, rule = 2),
        .names = "{.col}_interp"
      )
    ) %>%
    mutate(
      across(
        ends_with("_interp"),
        ~ na.locf(na.locf(.x, na.rm = FALSE), fromLast = TRUE, na.rm = FALSE)
      )
    ) %>%
    ungroup()
  
  # Logs, tratamiento y exclusión de otros grupos tratados
  otros_tratados <- setdiff(todos_tratados, y)
  
  data_obs <- data_obs %>% 
    mutate(
      log_ing = log(ing_total_interp + 0.0001),
      log_emp = log(emp_total_interp + 0.0001),
      log_mean_hora_salario = log(mean_salario_hora_interp + 0.0001),
      treatment = case_when(
        rama4d_r4 %in% y & time >= as.yearqtr("2023 Q3") ~ 1,
        TRUE ~ 0
      )
    ) %>%
    # Eliminar otros grupos tratados del donor pool
    filter(!rama4d_r4 %in% otros_tratados)
  
  if (nrow(data_obs) == 0) {
    cat("  ⚠ Sin datos suficientes para:", nombre_grupo, "-", z, "\n")
    return(NULL)
  }
  
  # Balancear panel y estimar
  resultado <- tryCatch({
    
    geih_bal <- makeBalancedPanel(
      data_obs,
      idname = "rama4d_r4",
      tname  = "time"
    )
    
    panel <- synthdid::panel.matrices(
      geih_bal,
      unit      = "rama4d_r4",
      time      = "time",
      outcome   = z,
      treatment = "treatment"
    )
    
    if (is.null(panel) || is.null(panel$Y) || is.null(panel$N0) || is.null(panel$T0)) {
      stop("El panel no se creó correctamente")
    }
    
    cat("  ✓ Panel OK — Dimensiones Y:", dim(panel$Y), 
        "| N0:", panel$N0, "| T0:", panel$T0, "\n")
    
    tau_hat <- synthdid::synthdid_estimate(panel$Y, panel$N0, panel$T0)
    
    saveRDS(
      tau_hat,
      file = glue("{path}/Segundo documento/Salidas/rds/Synth_{nombre_grupo}_{z}.rds")
    )
    
    cat("  ✓ RDS guardado: Synth_{nombre_grupo}_{z}.rds\n")
    return(tau_hat)
    
  }, error = function(e) {
    cat("  ✗ Error en", nombre_grupo, "-", z, ":", e$message, "\n")
    return(NULL)
  })
  
  return(resultado)
}

## EJECUTAR PARA TODAS LAS COMBINACIONES ----

combinaciones <- expand.grid(
  grupo_trat = names(grupos_tratamiento),
  var_dep    = var_dep,
  stringsAsFactors = FALSE
)

cat("\n═══════════════════════════════════════\n")
cat("INICIANDO ANÁLISIS\n")
cat("Total combinaciones:", nrow(combinaciones), "\n")
cat("═══════════════════════════════════════\n\n")

resultados_finales <- list()

for (i in seq_len(nrow(combinaciones))) {
  
  cat("\n━━━━ COMBINACIÓN", i, "de", nrow(combinaciones), "━━━━\n")
  
  resultados_finales[[
    paste(combinaciones$grupo_trat[i], combinaciones$var_dep[i], sep = "_")
  ]] <- tryCatch({
    funcion_synh_grupos(
      y           = grupos_tratamiento[[combinaciones$grupo_trat[i]]],
      z           = combinaciones$var_dep[i],
      nombre_grupo = combinaciones$grupo_trat[i]
    )
  }, error = function(e) {
    cat("✗ Error en combinación", i, ":", e$message, "\n")
    return(NULL)
  })
}

cat("\n═══════════════════════════════════════\n")
cat("ANÁLISIS COMPLETADO\n")
cat("═══════════════════════════════════════\n\n")