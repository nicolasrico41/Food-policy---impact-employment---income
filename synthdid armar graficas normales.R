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
               "synthdid", "glue", "pracma", "BMisc", "knitr", "grid")

lapply(packageList,require,character.only=TRUE)
set.seed(12345)
## Traer base de datos ----

# path <- "C:/Users/Usuario/Universidad del rosario/Envejecimiento y Food Policy Economia - Documentos/Food Policy"
path <- "C:/Users/jrico/OneDrive - Universidad del rosario/Envejecimiento y Food Policy Economia - Documentos/Food Policy"

# Variables del loop

var_dep <- c("log_ing", "log_emp", "log_mean_hora_salario", 
             "hora_mean_interp", "informalidad_interp")

# Función que le saca las cosas al objeto de synthdid
extract_synthdid_plot_ready <- function(est,
                                        overlay = 0,
                                        include_controls = TRUE,
                                        controls_from = c("Y_raw", "Y_adjusted")) {
  controls_from <- match.arg(controls_from)
  
  setup   <- attr(est, "setup")
  weights <- attr(est, "weights")
  
  # adjusted Y used by synthdid_plot()
  Y_adj <- setup$Y - synthdid:::contract3(setup$X, weights$beta)
  
  N0 <- setup$N0
  T0 <- setup$T0
  N1 <- nrow(Y_adj) - N0
  T1 <- ncol(Y_adj) - T0
  
  lambda.synth  <- c(weights$lambda, rep(0, T1))
  lambda.target <- c(rep(0, T0), rep(1 / T1, T1))
  omega.synth   <- c(weights$omega,  rep(0, N1))
  omega.target  <- c(rep(0, N0), rep(1 / N1, N1))
  
  if (!is.null(attr(est, "overlay"))) overlay <- attr(est, "overlay")
  intercept.offset <- overlay * c((omega.target - omega.synth) %*% Y_adj %*% lambda.synth)
  
  treated_traj   <- as.numeric(omega.target %*% Y_adj)
  synthetic_traj <- as.numeric(omega.synth  %*% Y_adj) + intercept.offset
  
  tt <- as.numeric(timesteps(Y_adj))
  if (length(tt) == 0 || !all(is.finite(tt))) tt <- seq_len(T0 + T1)
  
  intervention_time <- tt[T0 + 1]
  
  # foreground (treated + synthetic), already long
  main_long <- data.frame(
    time   = rep(tt, times = 2),
    value  = c(treated_traj, synthetic_traj),
    series = factor(rep(c("treated", "synthetic"), each = length(tt)),
                    levels = c("synthetic", "treated"))
  )
  
  # background controls, already long
  controls_long <- NULL
  if (include_controls) {
    Y_ctrl <- if (controls_from == "Y_raw") setup$Y[1:N0, , drop = FALSE] else Y_adj[1:N0, , drop = FALSE]
    controls_long <- data.frame(
      time = rep(tt, times = N0),
      unit = rep(paste0("control_", seq_len(N0)), each = length(tt)),
      value = as.vector(t(Y_ctrl))
    )
  }
  
  list(
    main_long = main_long,
    controls_long = controls_long,
    intervention_time = intervention_time,
    meta = list(N0 = N0, T0 = T0, N1 = N1, T1 = T1, overlay = overlay, controls_from = controls_from)
  )
}

# Aquí sí van los datos de verdad ============================

trimestres_num <- seq(2022, 2024.75, by = 0.25)

etiquetado_trimestres <- function(x) {
  anio <- floor(x)
  trim <- (x - anio) * 4 + 1
  paste0(anio-2000, "Q", trim)
}

# Luego lo cargamos para hacer las graficas

for (x in var_dep) {

  tau.hat <- readRDS(
    glue(
      "{path}/Segundo documento/Salidas/rds/Synth_{x}_all.rds"
      )
    )
  plot_dat <- extract_synthdid_plot_ready(tau.hat,
                                          include_controls = T,
                                          controls_from = "Y_raw")
  
  # Aquí pintamos normalito ==================================
  
  grafico <- ggplot() +
    geom_line(
      data = plot_dat$main_long,
      aes(x = time, y = value, color = series, linetype = series), 
      linewidth = 1.8
    ) +
    geom_vline(
      xintercept = plot_dat$intervention_time,
      linetype = "dashed",
      linewidth = 0.8,
      show.legend = F
    ) +
    geom_vline(xintercept = trimestres_num, 
               linetype = "dashed", 
               color = "gray50", 
               linewidth = 0.4,
               show.legend = F) +
    labs(
      title = "",
      x = "",
      y = "",
      color = NULL,
      linetype = NULL
    ) +
    scale_color_manual(
      values = c(synthetic = "#E64B35", treated = "#00A1D5"),
      labels = c(synthetic = "Synthetic", treated = "Treated")
    ) +
    scale_linetype_manual(
      values = c(synthetic = "dashed", treated = "solid"),
      labels = c(synthetic = "Synthetic", treated = "Treated")
    ) +
    scale_x_continuous(
      breaks = trimestres_num, 
      labels = etiquetado_trimestres
    ) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom",
          panel.grid.minor = element_blank(),
          legend.text = element_text(
            size = 18
            ),
          axis.text = element_text(size = 16)
          )
    
  ggsave(
    glue("{path}/Segundo documento/Graficas/Solo_synth_ok_{x}.pdf"),
    grafico,
    width = 10,
    height = 6,
    dpi = 300
  )

}

## Gráfica de solo Syth DiD por sectores ----

grupos_tratamiento <- c(
  "nab",
  "other_food",
  "wholesale",
  "retail"
)

funcion_graficas_sectores_sdid <- function(sector, vardep){
  
  tau.hat <- readRDS(
    glue(
      "{path}/Segundo documento/Salidas/rds/Synth_{sector}_{vardep}.rds"
    )
  )
  plot_dat <- extract_synthdid_plot_ready(tau.hat,
                                          include_controls = T,
                                          controls_from = "Y_raw")
  
  # Etiqueta del eje Y según la variable dependiente ==================
  etiqueta_y <- dplyr::case_when(
    vardep == "log_ing"                  ~ "Log income",
    vardep == "log_emp"                  ~ "Log employment",
    vardep == "log_mean_hora_salario"    ~ "Log hourly wage",
    vardep == "hora_mean_interp"         ~ "Hours worked per week",
    vardep == "informalidad_interp"      ~ "Informality rate (%)",
    TRUE                                 ~ vardep
  )
  
  # Límites del eje Y según la variable dependiente ===================
  ylim_low <- dplyr::case_when(
    vardep == "log_ing"                  ~ 23.5,
    vardep == "log_emp"                  ~ 9.5,
    vardep == "log_mean_hora_salario"    ~ 8,
    vardep == "hora_mean_interp"         ~ 41,
    vardep == "informalidad_interp"      ~ 0.1
  )
  
  ylim_high <- dplyr::case_when(
    vardep == "log_ing"                  ~ 27,
    vardep == "log_emp"                  ~ 13,
    vardep == "log_mean_hora_salario"    ~ 9.3,
    vardep == "hora_mean_interp"         ~ 49,
    vardep == "informalidad_interp"      ~ 0.9
  )
  
  # Aquí pintamos normalito ==================================
  
  grafico <- ggplot() +
    geom_line(
      data = plot_dat$main_long,
      aes(x = time, y = value, color = series, linetype = series), 
      linewidth = 1.8
    ) +
    geom_vline(
      xintercept = plot_dat$intervention_time,
      linetype = "dashed",
      linewidth = 0.8,
      show.legend = F
    ) +
    geom_vline(xintercept = trimestres_num, 
               linetype = "dashed", 
               color = "gray50", 
               linewidth = 0.4,
               show.legend = F) +
    labs(
      title = "",
      x = "",
      y = etiqueta_y,
      color = NULL,
      linetype = NULL
    ) +
    scale_color_manual(
      values = c(synthetic = "#E64B35", treated = "#00A1D5"),
      labels = c(synthetic = "Synthetic", treated = "Treated")
    ) +
    scale_linetype_manual(
      values = c(synthetic = "dashed", treated = "solid"),
      labels = c(synthetic = "Synthetic", treated = "Treated")
    ) +
    guides(
      color = guide_legend(
        override.aes = list(
          linetype  = c("dashed", "solid"),
          linewidth = 1.2
        ),
        keywidth = unit(2.5, "cm")
      ),
      linetype = "none"  
    ) +
    scale_x_continuous(
      breaks = trimestres_num, 
      labels = etiquetado_trimestres
    ) +
    coord_cartesian(ylim = c(ylim_low, ylim_high)) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom",
          panel.grid.minor = element_blank(),
          legend.text = element_text(size = 20),
          axis.title.y = element_text(size = 18, color = "grey30"),
          axis.text = element_text(size = 18)
    )
  
  ggsave(
    glue("{path}/Segundo documento/Graficas/Solo_synth_{sector}_{vardep}.pdf"),
    grafico,
    width = 10,
    height = 6,
    dpi = 300
  )
  
}
# Se realizan las combinaciones necesarias -

combinaciones <- expand.grid(
  grupo_trat = grupos_tratamiento,
  var_dep    = var_dep,
  stringsAsFactors = FALSE
)

pmap(
  list(
    sector = combinaciones$grupo_trat,
    vardep = combinaciones$var_dep
  ),
  funcion_graficas_sectores_sdid
)

#### Gráficas para los tenderos ----

for (x in var_dep) {
  
  tau.hat <- readRDS(
    glue(
      "{path}/Segundo documento/Salidas/rds/synth_tenderos_{x}.rds"
    )
  )
  plot_dat <- extract_synthdid_plot_ready(tau.hat,
                                          include_controls = T,
                                          controls_from = "Y_raw")
  
  # Etiqueta del eje Y según la variable dependiente ==================
  etiqueta_y <- dplyr::case_when(
    x == "log_ing"                  ~ "Log income",
    x == "log_emp"                  ~ "Log employment",
    x == "log_mean_hora_salario"    ~ "Log hourly wage",
    x == "hora_mean_interp"         ~ "Hours worked per week",
    x == "informalidad_interp"      ~ "Informality rate (%)",
    TRUE                                 ~ x  # fallback por si acaso
  )
  
  # Aquí pintamos normalito ==================================
  
  grafico <- ggplot() +
    geom_line(
      data = plot_dat$main_long,
      aes(x = time, y = value, color = series, linetype = series), 
      linewidth = 1.8
    ) +
    geom_vline(
      xintercept = plot_dat$intervention_time,
      linetype = "dashed",
      linewidth = 0.8,
      show.legend = F
    ) +
    geom_vline(xintercept = trimestres_num, 
               linetype = "dashed", 
               color = "gray50", 
               linewidth = 0.4,
               show.legend = F) +
    labs(
      title = "",
      x = "",
      y = etiqueta_y,
      color = NULL,
      linetype = NULL
    ) +
    scale_color_manual(
      values = c(synthetic = "#E64B35", treated = "#00A1D5"),
      labels = c(synthetic = "Synthetic", treated = "Treated")
    ) +
    scale_linetype_manual(
      values = c(synthetic = "dashed", treated = "solid"),
      labels = c(synthetic = "Synthetic", treated = "Treated")
    ) +
    guides(
      color = guide_legend(
        override.aes = list(
          linetype  = c("dashed", "solid"),
          linewidth = 1.2
        ),
        keywidth = unit(2.5, "cm")
      ),
      linetype = "none"  
    ) +
    scale_x_continuous(
      breaks = trimestres_num, 
      labels = etiquetado_trimestres
    ) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom",
          panel.grid.minor = element_blank(),
          legend.text = element_text(
            size = 18
          ),
          axis.text = element_text(size = 16),
          axis.title.y = element_text(
            size = 18,
            color = "grey30"
          )
    )
  
  ggsave(
    glue("{path}/Segundo documento/Graficas/Solo_synth_tenderos_{x}.pdf"),
    grafico,
    width = 10,
    height = 6,
    dpi = 300
  )
  
}
