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
               "synthdid", "glue", "pracma", "BMisc", "knitr","grid")

lapply(packageList,require,character.only=TRUE)
set.seed(12345)
## Traer base de datos ----

path <- "C:/Users/Usuario/Universidad del rosario/Envejecimiento y Food Policy Economia - Documentos/Food Policy"
ruta <- glue("{path}/Segundo documento/Salidas/rds/Synth_nab_log_emp.rds")
## Extraer estimaciones y SE de los RDS ----

# Mapeo de nombres internos a etiquetas de la tabla
label_vardep <- c(
  "log_ing"              = "Log income",
  "log_emp"              = "Log employment",
  "hora_mean_interp"     = "Hours worked per week",
  "informalidad_interp"  = "Informality",
  "log_mean_hora_salario"= "Log income per hour"
)

# Orden deseado en la tabla
orden_vardep <- c("log_ing", "log_emp", "hora_mean_interp", 
                  "informalidad_interp", "log_mean_hora_salario")

sectores <- c("nab", "other_food", "wholesale", "retail")

# Función para extraer coef + SE de un objeto synthdid
extraer_est <- function(sector, vardep) {
  
  ruta <- glue("{path}/Segundo documento/Salidas/rds/Synth_{sector}_{vardep}.rds")
  
  if (!file.exists(ruta)) {
    return(list(coef = NA, se = NA))
  }
  
  tau.hat <- readRDS(ruta)
  
  coef_val <- as.numeric(tau.hat)
  
  # SE via placebo (mismo método que usaste en el análisis)
  se_val <- tryCatch({
    sqrt(vcov(tau.hat, method = "placebo"))
  }, error = function(e) NA_real_)
  
  list(coef = coef_val, se = se_val)
}

# Construir data frame con todos los resultados
resultados <- expand.grid(
  vardep  = orden_vardep,
  sector  = sectores,
  stringsAsFactors = FALSE
) %>%
  rowwise() %>%
  mutate(
    est  = extraer_est(sector, vardep)$coef,
    se   = extraer_est(sector, vardep)$se,
    # Significancia
    pval_stars = case_when(
      is.na(est) | is.na(se) ~ "",
      abs(est / se) > qnorm(0.995) ~ "***",
      abs(est / se) > qnorm(0.975) ~ "**",
      abs(est / se) > qnorm(0.95)  ~ "*",
      TRUE ~ ""
    ),
    coef_fmt = if_else(
      is.na(est), ".", 
      paste0(formatC(est, digits = 3, format = "f"), pval_stars)
    ),
    se_fmt = if_else(
      is.na(se), ".",
      paste0("(", formatC(se, digits = 3, format = "f"), ")")
    )
  ) %>%
  ungroup()

## Generar el cuerpo de la tabla LaTeX ----

generar_latex <- function(resultados) {
  
  lineas <- c()
  
  for (vd in orden_vardep) {
    
    label <- label_vardep[[vd]]
    
    coefs <- resultados %>%
      filter(vardep == vd) %>%
      arrange(match(sector, sectores)) %>%
      pull(coef_fmt)
    
    ses <- resultados %>%
      filter(vardep == vd) %>%
      arrange(match(sector, sectores)) %>%
      pull(se_fmt)
    
    lineas <- c(
      lineas,
      paste0(label, " & ", paste(coefs, collapse = " & "), " \\\\"),
      paste0(" & ",         paste(ses,   collapse = " & "), " \\\\")
    )
  }
  
  paste(lineas, collapse = "\n")
}

cuerpo <- generar_latex(resultados)

## Tabla LaTeX completa ----

tabla_latex <- paste0(
  '\\begin{table}[H]
\\caption{SDiD estimates for adjustment mechanisms}
\\label{tab:adjustmentmech}
\\centering
\\small
\\setlength{\\tabcolsep}{4pt}
\\adjustbox{max width=\\textwidth}{
\\begin{tabular}{lcccc}
\\toprule
Outcome & \\multicolumn{2}{c}{Production sectors} & \\multicolumn{2}{c}{Commerce sectors} \\\\
\\cmidrule(lr){2-3} \\cmidrule(lr){4-5}
 & A. Non-alcoholic beverages & B. Other food & C. Wholesale commerce & D. Retail commerce \\\\
\\midrule
', cuerpo, '
\\bottomrule
\\end{tabular}
}
\\begin{flushleft}
\\footnotesize Notes: SDiD estimates using GEIH 2022--2024 data. Each row reports the estimated
post-treatment effect from a separate regression, where the dependent variable corresponds to the
outcome listed in the row. Standard errors computed via jackknife method in parentheses.
Significance levels: * $p<0.10$, ** $p<0.05$, *** $p<0.01$.
\\end{flushleft}
\\end{table}')

writeLines(
  tabla_latex,
  glue("{path}/Segundo documento/Salidas/txt/tabla_sdid_mecanismos.tex")
)

cat(tabla_latex)
