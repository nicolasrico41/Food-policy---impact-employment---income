## Script para análisis exclusivo de hora_mean_interp ####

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

## CARGAR RESULTADOS ANTERIORES ----

cat("\n")
cat("═══════════════════════════════════════\n")
cat("CARGANDO RESULTADOS ANTERIORES\n")
cat("═══════════════════════════════════════\n")

resultados_anteriores <- openxlsx::read.xlsx(
  glue("{path}/Segundo documento/Salidas/xlsx/resultados_consolidados_heterogeneos.xlsx")
)

cat("✓ Resultados anteriores cargados\n")
cat("  Total de filas:", nrow(resultados_anteriores), "\n")
cat("  Variables dependientes actuales:", 
    paste(unique(resultados_anteriores$var_dep), collapse = ", "), "\n\n")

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
  
  # 12. Crear variable post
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
      TRUE ~ NA_character_
    ),
    informalidad_n = sum(informal_ci * fex_c18)
  ) %>% 
  # Crear variable collar
  mutate(
    collar = case_when(
      oficio_c8 > 0 & oficio_c8 < 5000 ~ "Blue collar",
      TRUE ~ "White collar"
    )
  ) %>% 
  # Crear variable de educación
  mutate(
    niv_edu_3 = case_when(
      p3042 <= 3 | p3042 == 99 ~ 0,
      p3042 >= 4 & p3042 <= 7 ~ 1,
      TRUE ~ 3
    )
  ) %>% 
  # Crear variable de grupo de edad 
  mutate(
    grupo_edad = case_when(
      as.numeric(p6040) >= 15 & as.numeric(p6040) < 30 ~ 1,
      as.numeric(p6040) >= 30 & as.numeric(p6040) < 45 ~ 2,
      as.numeric(p6040) >= 45 & as.numeric(p6040) < 60 ~ 3,
      as.numeric(p6040) >= 60 ~ 4,
      TRUE ~ NA_integer_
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

## Generar variables independientes ----

var_ind <- c("collar", "sexo_ci", "niv_edu_3", "clase", "grupo_edad")

## FUNCIÓN DE EFECTOS HETEROGÉNEOS (SOLO PARA hora_mean_interp) ----

funcion_efecto_heterogeneo_horas <- function(x, y, nombre_grupo) {
  
  cat("\n========================================\n")
  cat("Procesando:\n")
  cat("  Variable independiente:", x, "\n")
  cat("  Grupo tratamiento:", nombre_grupo, "\n")
  cat("  Variable dependiente: hora_mean_interp\n")
  cat("========================================\n")
  
  # Lista para acumular resultados de todos los valores de x
  resultados_lista <- list()
  
  # Se crean los resultados únicos de cada variable independiente
  datos_vardep <- unique(datos_ind[[x]])
  datos_vardep <- datos_vardep[!is.na(datos_vardep)]
  
  cat("Valores únicos encontrados:", paste(datos_vardep, collapse = ", "), "\n\n")
  
  for (dato in datos_vardep){
    
    cat("  → Procesando valor:", dato, "\n")
    
    # Filtrar y agregar datos
    data_obs <- datos_ind %>% 
      dplyr::filter(!!sym(x) == dato) %>% 
      group_by(anio, trimestre, rama4d_r4) %>% 
      summarise(
        ing_total = sum(lab_income * fex_c18, na.rm = TRUE),
        emp_total = sum(fex_c18, na.rm = TRUE),
        hora_mean = mean(horastot_ci, na.rm = TRUE),
        mean_salario_hora = mean(salario_hora, na.rm = TRUE),
        informalidad_n = sum(informal_ci * fex_c18, na.rm = T),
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
          mean_salario_hora = NA_real_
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
    
    # Crear variables finales con logs y tratamiento
    data_obs <- data_obs %>% 
      mutate(
        log_ing = log(ing_total_interp + 0.0001),
        log_emp = log(emp_total_interp + 0.0001),
        log_mean_hora_salario = log(mean_salario_hora_interp + 0.0001),
        treatment = case_when(
          rama4d_r4 %in% y & time >= as.yearqtr("2023 Q3") ~ 1,
          TRUE ~ 0
        )
      )
    
    # Identificar sectores tratados que NO son del grupo actual
    otros_tratados <- setdiff(todos_tratados, y)
    
    # Eliminar sectores con NA y otros grupos tratados (pero NO el grupo actual)
    borrar_nulos_mean <- data_obs %>% 
      filter(
        is.na(hora_mean_interp) | rama4d_r4 %in% otros_tratados
      )
    
    actividades_fuera_horas <- unique(borrar_nulos_mean$rama4d_r4)
    
    data_obs <- data_obs %>% 
      filter(!rama4d_r4 %in% actividades_fuera_horas)
    
    # Verificar si hay suficientes datos
    if(nrow(data_obs) == 0) {
      cat("    ⚠ No hay datos suficientes para:", dato, "\n")
      next
    }
    
    # Verificar que quedaron sectores tratados y controles
    cat("    Sectores tratados:", sum(unique(data_obs$rama4d_r4) %in% y), "\n")
    cat("    Sectores control:", sum(!unique(data_obs$rama4d_r4) %in% y), "\n")
    
    # Balancear panel
    tryCatch({
      geih_bal <- makeBalancedPanel(
        data_obs,
        idname = "rama4d_r4",
        tname = "time"
      )
      
      # Crear matrices de panel
      panel <- synthdid::panel.matrices(
        geih_bal,
        unit = "rama4d_r4",
        time = "time",
        outcome = "informalidad_interp",
        treatment = "treatment"
      )
      
      # Verificar que el panel se creó correctamente
      if (is.null(panel) || is.null(panel$Y) || is.null(panel$N0) || is.null(panel$T0)) {
        stop("El panel no se creó correctamente")
      }
      
      cat("    ✓ Panel creado - Dimensiones Y:", dim(panel$Y), "| N0:", panel$N0, "| T0:", panel$T0, "\n")
      
      # Estimar efectos
      tau_hat <- synthdid::synthdid_estimate(panel$Y, panel$N0, panel$T0)
      tau_sc <- synthdid::sc_estimate(panel$Y, panel$N0, panel$T0)
      tau_did <- synthdid::did_estimate(panel$Y, panel$N0, panel$T0)
      
      # Errores estándar
      se_tau_hat <- sqrt(vcov(tau_hat, method = "placebo"))
      se_tau_sc <- sqrt(vcov(tau_sc, method = "placebo"))
      se_tau_did <- sqrt(vcov(tau_did, method = "placebo"))
      
      # Guardar resultados
      results <- tibble(
        grupo_trat = nombre_grupo,
        var_indep = x,
        valor_var_indep = as.character(dato),
        var_dep = "informalidad_interp",
        Model = c("SynthDiD", "SynthControl", "Diff-in-Diff"),
        Estimate = c(tau_hat, tau_sc, tau_did),
        `Std. Error` = c(se_tau_hat, se_tau_sc, se_tau_did)
      ) %>%
        mutate(
          `CI Lower` = Estimate - 1.96 * `Std. Error`,
          `CI Upper` = Estimate + 1.96 * `Std. Error`,
          Significativo = ifelse(
            (`CI Lower` > 0 & `CI Upper` > 0) | (`CI Lower` < 0 & `CI Upper` < 0),
            "Sí", "No"
          )
        )
      
      # Agregar a lista
      key <- paste(nombre_grupo, x, dato, "informalidad_interp", sep = "_")
      resultados_lista[[key]] <- results
      
      cat("    ✓ Estimaciones completadas\n")
      
      # Extraer y guardar pesos SynthDiD
      res <- summary(tau_hat)
      df_omega <- as.data.frame(res$controls)
      df_omega$sector <- rownames(df_omega)
      colnames(df_omega)[1] <- "omega"
      
      df_omega <- df_omega %>% 
        rename(peso = omega) %>% 
        arrange(desc(peso)) %>% 
        dplyr::select(sector, peso)
      
      openxlsx::write.xlsx(
        df_omega,
        glue("{path}/Segundo documento/Salidas/xlsx/pesos_sectores_synthdid_{nombre_grupo}_{x}_{dato}_informalidad_interp.xlsx")
      )
      
      # Extraer y guardar pesos SC
      res_sc <- summary(tau_sc)
      df_omega_sc <- as.data.frame(res_sc$controls)
      df_omega_sc$sector <- rownames(df_omega_sc)
      colnames(df_omega_sc)[1] <- "omega"
      
      df_omega_sc <- df_omega_sc %>% 
        rename(peso = omega) %>% 
        arrange(desc(peso)) %>% 
        dplyr::select(sector, peso)
      
      openxlsx::write.xlsx(
        df_omega_sc,
        glue("{path}/Segundo documento/Salidas/xlsx/pesos_sectores_sc_{nombre_grupo}_{x}_{dato}_informalidad_interp.xlsx")
      )
      
    }, error = function(e) {
      cat("    ✗ Error al procesar", dato, ":", e$message, "\n")
      return(NULL)
    })
    
  } # Fin loop dato
  
  # Retornar todos los resultados consolidados
  if(length(resultados_lista) > 0) {
    return(bind_rows(resultados_lista))
  } else {
    return(NULL)
  }
  
} # Fin función

## EJECUTAR ANÁLISIS SOLO PARA hora_mean_interp ----

# Crear grid de combinaciones solo para hora_mean_interp
combinaciones_horas <- expand.grid(
  var_ind = var_ind,
  grupo_trat = names(grupos_tratamiento),
  stringsAsFactors = FALSE
)

cat("\n")
cat("═══════════════════════════════════════\n")
cat("ANÁLISIS EXCLUSIVO PARA hora_mean_interp\n")
cat("═══════════════════════════════════════\n")
cat("Total de combinaciones:", nrow(combinaciones_horas), "\n\n")

# Ejecutar función para cada combinación
resultados_horas <- list()

for(i in 1:nrow(combinaciones_horas)) {
  
  cat("\n")
  cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
  cat("COMBINACIÓN", i, "de", nrow(combinaciones_horas), "\n")
  cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
  
  resultado <- tryCatch({
    funcion_efecto_heterogeneo_horas(
      x = combinaciones_horas$var_ind[i],
      y = grupos_tratamiento[[combinaciones_horas$grupo_trat[i]]],
      nombre_grupo = combinaciones_horas$grupo_trat[i]
    )
  }, error = function(e) {
    cat("✗ Error en combinación", i, ":", e$message, "\n")
    return(NULL)
  })
  
  if(!is.null(resultado)) {
    resultados_horas[[i]] <- resultado
  }
}

## CONSOLIDAR CON RESULTADOS ANTERIORES ----

cat("\n")
cat("═══════════════════════════════════════\n")
cat("CONSOLIDANDO CON RESULTADOS ANTERIORES\n")
cat("═══════════════════════════════════════\n")

# Consolidar nuevos resultados
df_horas <- bind_rows(resultados_horas)

if(nrow(df_horas) > 0) {
  
  cat("✓ Nuevos resultados para hora_mean_interp generados\n")
  cat("  Total de nuevas filas:", nrow(df_horas), "\n\n")
  
  # Eliminar las filas incorrectas de informalidad antes de combinar
  resultados_sin_informalidad <- resultados_anteriores %>%
    filter(var_dep != "informalidad_interp")
  
  df_final_actualizado <- bind_rows(resultados_sin_informalidad, df_horas)
  
  cat("✓ Resultados combinados\n")
  cat("  Filas anteriores:", nrow(resultados_anteriores), "\n")
  cat("  Filas nuevas:", nrow(df_horas), "\n")
  cat("  Total filas finales:", nrow(df_final_actualizado), "\n\n")
  
  # Guardar archivo actualizado
  openxlsx::write.xlsx(
    df_final_actualizado,
    glue("{path}/Segundo documento/Salidas/xlsx/resultados_consolidados_heterogeneos.xlsx")
  )
  
  cat("✓ Archivo actualizado guardado en:\n")
  cat("  ", glue("{path}/Segundo documento/Salidas/xlsx/resultados_consolidados_heterogeneos.xlsx"), "\n\n")
  
  cat("Resumen final:\n")
  cat("  Total de estimaciones:", nrow(df_final_actualizado), "\n")
  cat("  Grupos de tratamiento:", paste(unique(df_final_actualizado$grupo_trat), collapse = ", "), "\n")
  cat("  Variables independientes:", paste(unique(df_final_actualizado$var_indep), collapse = ", "), "\n")
  cat("  Variables dependientes:", paste(unique(df_final_actualizado$var_dep), collapse = ", "), "\n")
  
} else {
  cat("⚠ No se generaron nuevos resultados para hora_mean_interp\n")
}

cat("\n")
cat("═══════════════════════════════════════\n")
cat("ANÁLISIS COMPLETADO\n")
cat("═══════════════════════════════════════\n\n")

## Corregir variables df_final-... ----

df_final_actualizado <-  df_final_actualizado %>% 
  dplyr::mutate(
    `Std..Error` = case_when(
      var_dep == "informalidad_interp" ~ `Std. Error`,
      T ~ `Std..Error`
    ),
    `CI.Lower` = case_when(
      var_dep == "informalidad_interp" ~ `CI Lower`,
      T ~ `CI.Lower`
    ),
    `CI.Upper` = case_when(
      var_dep == "informalidad_interp" ~ `CI Upper`,
      T ~ `CI.Upper`
    )
  ) %>% 
  dplyr::select(
    -`Std. Error`, -`CI Lower`, -`CI Upper`
  )

## Reescribir resultados en el excel .... ----

openxlsx::write.xlsx(
  df_final_actualizado,
  glue("{path}/Segundo documento/Salidas/xlsx/resultados_consolidados_heterogeneos.xlsx")
)
