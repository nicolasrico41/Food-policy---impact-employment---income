## Objetivo es realizar el sintético y sdid para comercio al por mayor (versión 2)####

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

geih_4d <- geih_4d %>% 
  mutate(
    log_ing = log(valor_interp + 0.0001),
    log_pob = log(pob_interp + 0.0001),
    treatment = case_when(
      rama4d_r4 %in% c("4632", "4631") &  time >= as.yearqtr("2023 Q3") ~ 1,
      TRUE ~ 0
    )
  )

borrar_nulos_mean <- geih_4d %>% 
  dplyr::filter(
    is.na(mean_horas_interp) |
    rama4d_r4 %in% c("4724", "1103", "1104", "8292", "4729", "1011", "1012", "1040",
                     "1071", "1089")
  )

actividades_fuera_horas <- unique(borrar_nulos_mean$rama4d_r4)

geih_4d <- geih_4d %>% 
  dplyr::filter(
    !rama4d_r4 %in% actividades_fuera_horas
  )

# Panel para SDiD (Inicio Sdid) ---- 

geih_bal <- makeBalancedPanel(
  geih_4d,
  idname = "rama4d_r4",
  tname  = "time"
)

variables <- c("log_ing", "log_pob", "mean_horas_interp")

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
                       glue("{datos}/Segundo documento/Salidas/xlsx/pesos_sectores_synthdid_{x}_c_mayor.xlsx"))
  
  ## Gráfica de sintético y diferencias en diferencias sintético ----
  
  # Efecto del tratamiento
  efect_graph <- plot(tau_hat, overlay=0.8, se.method='placebo',
                      line.width = 1.2) +
    theme(
      legend.position = "bottom",
      axis.text = element_text(size = 15),
      legend.text = element_text(size = 15),
      legend.title = element_text(size = 15)
    )
  
  ggsave(
    glue("{datos}/Segundo documento/Graficas/synth_did_{x}_c_mayor.pdf"),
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
                       glue("{datos}/Segundo documento/Salidas/pesos_sectores_sc_{x}_c_mayor.xlsx"))
  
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
    file = glue("{datos}/Segundo documento/Salidas/txt/results_{x}_c_mayor.txt"),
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
    glue("{datos}/Segundo documento/Graficas/all_methods_{x}_vertical_c_mayor.pdf"),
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
    glue("{datos}/Segundo documento/Graficas/all_methods_{x}_vertical_sinlineas_c_mayor.pdf"),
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
    glue("{datos}/Segundo documento/Graficas/all_methods_{x}_horizontal_c_mayor.pdf"),
    graph_holistic_hotizontal,
    width = 14,
    height = 10,
    dpi = 300
  )
  
  cat("Procesamiento completado para variable:", x, "\n\n")
}

# Ejecutar con manejo de errores para cada variable
for (var in variables) {
  tryCatch({
    funcion_sdid(var)
  }, error = function(e) {
    cat("Error procesando variable", var, ":\n")
    cat("Mensaje:", e$message, "\n\n")
  })
}