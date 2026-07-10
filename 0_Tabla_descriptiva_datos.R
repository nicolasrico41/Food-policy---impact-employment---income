## Objetivo es realizar el sintético y sdid ####

## Cargar paquetes ----

rm(list=ls())

packageList<-c("tidyverse", "stringr", "RCurl", "glue","rgeos","readr","ggrepel",
               "haven","raster","rgdal","survey", "readxl", "gridExtra","xlsx",
               "XLConnect", "scales","colorspace", "broom","janitor","rlang",
               "samplingbook", "sf", "openxlsx", "RSQLite", "DBI", "networkD3",
               "ggalluvial", "ggplot2", "skimr", "lubridate", "svglite", "httr",
               "jsonlite", "purrr","robotstxt", "XML", "ggdensity", "gganimate",
               "ggpubr", "forecast", "tsibble", "timetk", "broom", "zoo",
               "synthdid", "glue", "pracma", "BMisc", "knitr", "kableExtra")

lapply(packageList,require,character.only=TRUE)

## Traer base de datos ----

datos <- "C:/Users/Usuario/Universidad del rosario/Envejecimiento y Food Policy Economia - Documentos/Food Policy"

## Carga de datos ----

geih_ind <- read_dta(
  glue("{datos}/Datos_procesados/GEIH/GEIH_caracteristicas_ocupados_depurada.dta")
)

# Non-Alcoholic beverage ----

tratados <- geih_ind %>% 
  dplyr::filter(
    rama4d_r4 %in% c("1103", "1104", "8292") 
  ) %>% 
  dplyr::mutate(
    trimestre = case_when(
      mes %in% c("01", "02", "03") ~ 1,
      mes %in% c("04", "05", "06") ~ 2,
      mes %in% c("07", "08", "09") ~ 3,
      TRUE ~ 4
    )
  ) %>% 
  dplyr::mutate(
    time = as.yearqtr(paste(anio, trimestre),
                      format = "%Y %q")
  ) %>% 
  dplyr::mutate(
    periodo = case_when(
      time <= "2023 Q3" ~ "Pre",
      TRUE ~ "Post"
    )
  )

## Saber cuantos hay en total en tratados (el resultado debe ser un número) ----

cantidad_tratados_pre_post <- tratados %>% 
  dplyr::mutate(
    inglabo = as.numeric(inglabo),
    fex_c18 = as.numeric(fex_c18)
  ) %>% 
  dplyr::group_by(
    periodo
  ) %>% 
  dplyr::summarise(
    cantidad = round(sum(fex_c18, na.rm = T)/36,0)
  )

#########################################

base_trat <- tratados %>% 
  dplyr::mutate(
    inglabo = as.numeric(inglabo),
    fex_c18 = as.numeric(fex_c18)
  ) %>% 
  dplyr::group_by(
    rama4d_r4,
    periodo
  ) %>% 
  summarise(
    sum_empleo = round(sum(fex_c18, na.rm =T)/36,0),
    mean_ing = mean(inglabo, w = (fex_c18/36),na.rm = T),
    count_ing_missing = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)]/36,
                                      na.rm = TRUE),0),
    per_miss =(sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex = (sum(fex_c18[is.na(inglabo)]/36, na.rm = TRUE) / (sum(fex_c18, na.rm = T)/36)) * 100
  )

## Verificación de suma trat de cantidad de registros ----

verifi <- base_trat %>% 
  dplyr::group_by(
    periodo
  ) %>% 
  dplyr::summarise(
    cantidad = sum(sum_empleo, na.rm = T)
  )

#######################################


base_trat_junta <- tratados %>% 
  dplyr::mutate(
    inglabo = as.numeric(inglabo),
    fex_c18 = as.numeric(fex_c18)
  ) %>% 
  dplyr::group_by(
    periodo
  ) %>% 
  summarise(
    sum_empleo = sum(fex_c18)/36,
    mean_ing = mean(inglabo, w = (fex_c18/36),na.rm = T),
    count_ing_missing = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)]/36,
                                      na.rm = TRUE),0),
    per_miss =(sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex = (sum(fex_c18[is.na(inglabo)]/36, na.rm = TRUE) / (sum(fex_c18, na.rm = T)/36)) * 100
  )

# Other food ----

similar <- geih_ind %>% 
  dplyr::filter(
    rama4d_r4 %in% c("1011", "1012", "1040", "1071", "1089")
  ) %>% 
  dplyr::mutate(
    trimestre = case_when(
      mes %in% c("01", "02", "03") ~ 1,
      mes %in% c("04", "05", "06") ~ 2,
      mes %in% c("07", "08", "09") ~ 3,
      TRUE ~ 4
    )
  ) %>% 
  dplyr::mutate(
    time = as.yearqtr(paste(anio, trimestre),
                      format = "%Y %q")
  ) %>% 
  dplyr::mutate(
    periodo = case_when(
      time <= "2023 Q3" ~ "Pre",
      TRUE ~ "Post"
    )
  )

base_simil <- similar %>% 
  dplyr::mutate(
    inglabo = as.numeric(inglabo),
    fex_c18 = as.numeric(fex_c18)
  ) %>% 
  dplyr::group_by(
    rama4d_r4,
    periodo
  ) %>% 
  summarise(
    sum_empleo = sum(fex_c18)/36,
    mean_ing = mean(inglabo, w = (fex_c18/36),na.rm = T),
    count_ing_missing = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)]/36,
                                      na.rm = TRUE),0),
    per_miss =(sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex = (sum(fex_c18[is.na(inglabo)]/36, na.rm = TRUE) / (sum(fex_c18, na.rm = T)/36)) * 100
  )

base_simil_junta <- similar %>% 
  dplyr::mutate(
    inglabo = as.numeric(inglabo),
    fex_c18 = as.numeric(fex_c18)
  ) %>% 
  dplyr::group_by(
    periodo
  ) %>% 
  summarise(
    sum_empleo = sum(fex_c18)/36,
    mean_ing = mean(inglabo, w = (fex_c18/36),na.rm = T),
    count_ing_missing = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)]/36,
                                      na.rm = TRUE),0),
    per_miss =(sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex = (sum(fex_c18[is.na(inglabo)]/36, na.rm = TRUE) / (sum(fex_c18, na.rm = T)/36)) * 100
  )

# Wholesale trade ----

wholesale <- geih_ind %>% 
  dplyr::filter(
    rama4d_r4 %in% c("4632", "4631")
  ) %>% 
  dplyr::mutate(
    trimestre = case_when(
      mes %in% c("01", "02", "03") ~ 1,
      mes %in% c("04", "05", "06") ~ 2,
      mes %in% c("07", "08", "09") ~ 3,
      TRUE ~ 4
    )
  ) %>% 
  dplyr::mutate(
    time = as.yearqtr(paste(anio, trimestre),
                      format = "%Y %q")
  ) %>% 
  dplyr::mutate(
    periodo = case_when(
      time <= "2023 Q3" ~ "Pre",
      TRUE ~ "Post"
    )
  )

base_wholesale <- wholesale %>% 
  dplyr::mutate(
    inglabo = as.numeric(inglabo),
    fex_c18 = as.numeric(fex_c18)
  ) %>% 
  dplyr::group_by(
    rama4d_r4,
    periodo
  ) %>% 
  summarise(
    sum_empleo = sum(fex_c18)/36,
    mean_ing = mean(inglabo, w = (fex_c18/36),na.rm = T),
    count_ing_missing = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)]/36,
                                      na.rm = TRUE),0),
    per_miss =(sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex = (sum(fex_c18[is.na(inglabo)]/36, na.rm = TRUE) / (sum(fex_c18, na.rm = T)/36)) * 100
  )

base_wholesale_junta <- wholesale %>% 
  dplyr::mutate(
    inglabo = as.numeric(inglabo),
    fex_c18 = as.numeric(fex_c18)
  ) %>% 
  dplyr::group_by(
    periodo
  ) %>% 
  summarise(
    sum_empleo = sum(fex_c18)/36,
    mean_ing = mean(inglabo, w = (fex_c18/36),na.rm = T),
    count_ing_missing = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)]/36,
                                      na.rm = TRUE),0),
    per_miss =(sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex = (sum(fex_c18[is.na(inglabo)]/36, na.rm = TRUE) / (sum(fex_c18, na.rm = T)/36)) * 100
  )

# Retail sector ----

retail <- geih_ind %>% 
  dplyr::filter(
    rama4d_r4 %in% c("4724", "4729")
  ) %>% 
  dplyr::mutate(
    trimestre = case_when(
      mes %in% c("01", "02", "03") ~ 1,
      mes %in% c("04", "05", "06") ~ 2,
      mes %in% c("07", "08", "09") ~ 3,
      TRUE ~ 4
    )
  ) %>% 
  dplyr::mutate(
    time = as.yearqtr(paste(anio, trimestre),
                      format = "%Y %q")
  ) %>% 
  dplyr::mutate(
    periodo = case_when(
      time <= "2023 Q3" ~ "Pre",
      TRUE ~ "Post"
    )
  )

base_retail <- retail %>% 
  dplyr::mutate(
    inglabo = as.numeric(inglabo),
    fex_c18 = as.numeric(fex_c18)
  ) %>% 
  dplyr::group_by(
    rama4d_r4,
    periodo
  ) %>% 
  summarise(
    sum_empleo = sum(fex_c18)/36,
    mean_ing = mean(inglabo, w = (fex_c18/36),na.rm = T),
    count_ing_missing = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)]/36,
                                      na.rm = TRUE),0),
    per_miss =(sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex = (sum(fex_c18[is.na(inglabo)]/36, na.rm = TRUE) / (sum(fex_c18, na.rm = T)/36)) * 100
  )

base_retail_junta <- retail %>% 
  dplyr::mutate(
    inglabo = as.numeric(inglabo),
    fex_c18 = as.numeric(fex_c18)
  ) %>% 
  dplyr::group_by(
    periodo
  ) %>% 
  summarise(
    sum_empleo = sum(fex_c18)/36,
    mean_ing = mean(inglabo, w = (fex_c18/36),na.rm = T),
    count_ing_missing = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)]/36,
                                      na.rm = TRUE),0),
    per_miss =(sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex = (sum(fex_c18[is.na(inglabo)]/36, na.rm = TRUE) / (sum(fex_c18, na.rm = T)/36)) * 100
  )


# Unrelated controls ----

unrelated <- geih_ind %>% 
  dplyr::filter(
    rama4d_r4 %in% c("4111", "0520", "4921", "2816", "1620", "8412", "5920", "8530",
                     "3700", "9003", "2732", "6612", "8211", "6494", "6615", "9006",
                     "6521", "0990", "2394", "5912", "3822", "2813")
  ) %>% 
  dplyr::mutate(
    trimestre = case_when(
      mes %in% c("01", "02", "03") ~ 1,
      mes %in% c("04", "05", "06") ~ 2,
      mes %in% c("07", "08", "09") ~ 3,
      TRUE ~ 4
    )
  ) %>% 
  dplyr::mutate(
    time = as.yearqtr(paste(anio, trimestre),
                      format = "%Y %q")
  ) %>% 
  dplyr::mutate(
    periodo = case_when(
      time <= "2023 Q3" ~ "Pre",
      TRUE ~ "Post"
    )
  )

base_unre <- unrelated %>% 
  dplyr::mutate(
    inglabo = as.numeric(inglabo),
    fex_c18 = as.numeric(fex_c18)
  ) %>% 
  dplyr::group_by(
    rama4d_r4,
    periodo
  ) %>% 
  summarise(
    sum_empleo = sum(fex_c18)/36,
    mean_ing = mean(inglabo, w = (fex_c18/36),na.rm = T),
    count_ing_missing = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)]/36,
                                      na.rm = TRUE),0),
    per_miss =(sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex = (sum(fex_c18[is.na(inglabo)]/36, na.rm = TRUE) / (sum(fex_c18, na.rm = T)/36)) * 100
  )

base_unre_junta <- unrelated %>% 
  dplyr::mutate(
    inglabo = as.numeric(inglabo),
    fex_c18 = as.numeric(fex_c18)
  ) %>% 
  dplyr::group_by(
    periodo
  ) %>% 
  summarise(
    sum_empleo = sum(fex_c18)/36,
    mean_ing = mean(inglabo, w = (fex_c18/36),na.rm = T),
    count_ing_missing = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)]/36,
                                      na.rm = TRUE),0),
    per_miss =(sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex = (sum(fex_c18[is.na(inglabo)]/36, na.rm = TRUE) / (sum(fex_c18, na.rm = T)/36)) * 100
  )

## Unir bases ---- 

base_simil_junta <- base_simil_junta %>% 
  dplyr::mutate(
    rama4d_r4 = "Other_food"
  ) %>% 
  dplyr::select(
    rama4d_r4, periodo, sum_empleo, mean_ing, count_ing_missing,
    count_ing_missing_fex, per_miss, per_mis_fex
  )

base_trat_junta <- base_trat_junta %>% 
  dplyr::mutate(
    rama4d_r4 = "Non_alcohol_beverage"
  ) %>% 
  dplyr::select(
    rama4d_r4, periodo, sum_empleo, mean_ing, count_ing_missing,
    count_ing_missing_fex, per_miss, per_mis_fex
  )

base_wholesale_junta <- base_wholesale_junta %>% 
  dplyr::mutate(
    rama4d_r4 = "Wholesale_trade"
  ) %>% 
  dplyr::select(
    rama4d_r4, periodo, sum_empleo, mean_ing, count_ing_missing,
    count_ing_missing_fex, per_miss, per_mis_fex
  )

base_retail_junta <- base_retail_junta %>% 
  dplyr::mutate(
    rama4d_r4 = "Retail_commerce"
  ) %>% 
  dplyr::select(
    rama4d_r4, periodo, sum_empleo, mean_ing, count_ing_missing,
    count_ing_missing_fex, per_miss, per_mis_fex
  )


base_unre_junta <- base_unre_junta %>% 
  dplyr::mutate(
    rama4d_r4 = "All_unre"
  ) %>% 
  dplyr::select(
    rama4d_r4, periodo, sum_empleo, mean_ing, count_ing_missing,
    count_ing_missing_fex, per_miss, per_mis_fex
  )

# Union de bases 

todo <- base_trat_junta %>%
  bind_rows(
    base_trat,
    base_simil_junta ,
    base_simil,
    base_wholesale_junta,
    base_wholesale,
    base_retail_junta,
    base_retail,
    base_unre_junta,
    base_unre
  )

todo_wider <- todo %>% 
  pivot_wider(
    names_from = periodo,
    values_from = c(sum_empleo, mean_ing, count_ing_missing, count_ing_missing_fex,
                    per_miss, per_mis_fex)
  )

### Se configura la salida en latex ===========

# Mapeo de códigos a nombres en inglés
sector_names <- c(
  "1103" = "Malt beverage production",
  "1104" = "Non-alcoholic beverage production",
  "8292" = "Packaging and bottling",
  "1011" = "Meat processing",
  "1012" = "Fish processing",
  "1040" = "Dairy production",
  "1071" = "Sugar refining",
  "1089" = "Other food manufacturing",
  "4632" = "Wholesale of beverages and tobacco",
  "4631" = "Wholesale of food",
  "4724" = "Retail of beverages and tobacco",
  "4729" = "Retail of other food",
  "4111" = "Residential construction",
  "0520" = "Lignite mining",
  "4921" = "Passenger transport",
  "2816" = "Lifting equipment manufacturing",
  "1620" = "Wood veneer manufacturing",
  "8412" = "Public admin executive activities",
  "5920" = "Sound recording and editing",
  "8530" = "Combined education",
  "3700" = "Wastewater treatment",
  "9003" = "Theatrical creation",
  "2732" = "Wiring devices manufacturing",
  "6612" = "Brokerage activities",
  "8211" = "Office admin services",
  "6494" = "Fund distribution",
  "6615" = "Foreign exchange activities",
  "9006" = "Theatrical activities",
  "6521" = "Health social security services",
  "0990" = "Mining support activities",
  "2394" = "Cement, lime, plaster manufacturing",
  "5912" = "Film/video post-production",
  "3822" = "Waste treatment and disposal",
  "2813" = "Pump, compressor, tap manufacturing"
)

# Función para formatear números con coma de miles
format_thousands <- function(x) {
  format(x, big.mark = "{,}", scientific = FALSE, trim = TRUE)
}

# Función para generar una línea de la tabla
generate_line <- function(name, code, miss_pre, miss_post, perc_pre, perc_post, is_total = FALSE) {
  if (is_total) {
    sprintf("\\textit{Total (sector)} &  & \\textbf{%s} & \\textbf{%s} & \\textbf{%.1f} & \\textbf{%.1f} \\\\",
            format_thousands(miss_pre), format_thousands(miss_post), perc_pre, perc_post)
  } else {
    sprintf("%-45s & %s & %-3s & %-3s & %.1f & %.1f \\\\",
            name, code, miss_pre, miss_post, perc_pre, perc_post)
  }
}

# Generar la tabla LaTeX
generate_latex_table <- function(data) {
  
  # Iniciar tabla
  cat("\\begin{table}[H]\n")
  cat("\\caption{Missing values by sector}\n")
  cat("\\label{apx:missings}\n")
  cat("\\centering\n")
  cat("\\begin{adjustbox}{max width=\\textwidth}\n")
  cat("\\begin{tabular}{l r rr rr}\n")
  cat("\\toprule\n")
  cat("\\multicolumn{2}{c}{} & \\multicolumn{4}{c}{\\textbf{Income}} \\\\\n")
  cat("\\cmidrule(lr){3-6}\n")
  cat("\\textbf{Sector} & \\textbf{Code}\n")
  cat("& \\textbf{Missing Pre} & \\textbf{Missing Post}\n")
  cat("& \\textbf{\\% Missing Pre} & \\textbf{\\% Missing Post} \\\\\n")
  cat("\\midrule\n")
  
  # Panel A: Non Alcoholic Beverages
  cat("\\multicolumn{6}{c}{\\textbf{Panel A: Non Alcoholic Beverages}} \\\\\n")
  cat("\\midrule\n")
  
  # Sectores individuales
  panel_a_codes <- c("1103", "1104", "8292")
  panel_a <- data %>% filter(rama4d_r4 %in% panel_a_codes)
  for (i in 1:nrow(panel_a)) {
    cat(generate_line(
      sector_names[panel_a$rama4d_r4[i]],
      panel_a$rama4d_r4[i],
      panel_a$count_ing_missing_Pre[i],
      panel_a$count_ing_missing_Post[i],
      panel_a$per_miss_Pre[i],
      panel_a$per_miss_Post[i]
    ), "\n")
  }
  
  # Total Panel A
  total_a <- data %>% filter(rama4d_r4 == "Non_alcohol_beverage")
  cat("\\addlinespace\n")
  cat(generate_line("", "", 
                    total_a$count_ing_missing_Pre,
                    total_a$count_ing_missing_Post,
                    total_a$per_miss_Pre,
                    total_a$per_miss_Post,
                    is_total = TRUE), "\n")
  cat("\\addlinespace\n")
  cat("\\midrule\n")
  
  # Panel B: Other food
  cat("\\multicolumn{6}{c}{\\textbf{Panel B: Other food}} \\\\\n")
  cat("\\midrule\n")
  
  panel_b_codes <- c("1011", "1012", "1040", "1071", "1089")
  panel_b <- data %>% filter(rama4d_r4 %in% panel_b_codes)
  for (i in 1:nrow(panel_b)) {
    cat(generate_line(
      sector_names[panel_b$rama4d_r4[i]],
      panel_b$rama4d_r4[i],
      panel_b$count_ing_missing_Pre[i],
      panel_b$count_ing_missing_Post[i],
      panel_b$per_miss_Pre[i],
      panel_b$per_miss_Post[i]
    ), "\n")
  }
  
  # Total Panel B
  total_b <- data %>% filter(rama4d_r4 == "Other_food")
  cat("\\addlinespace\n")
  cat(generate_line("", "", 
                    total_b$count_ing_missing_Pre,
                    total_b$count_ing_missing_Post,
                    total_b$per_miss_Pre,
                    total_b$per_miss_Post,
                    is_total = TRUE), "\n")
  cat("\\addlinespace\n")
  cat("\\midrule\n")
  
  # Panel C: Wholesale trade
  cat("\\multicolumn{6}{c}{\\textbf{Panel C: Wholesale trade}} \\\\\n")
  cat("\\midrule\n")
  
  panel_c_codes <- c("4631", "4632")
  panel_c <- data %>% filter(rama4d_r4 %in% panel_c_codes)
  for (i in 1:nrow(panel_c)) {
    cat(generate_line(
      sector_names[panel_c$rama4d_r4[i]],
      panel_c$rama4d_r4[i],
      panel_c$count_ing_missing_Pre[i],
      panel_c$count_ing_missing_Post[i],
      panel_c$per_miss_Pre[i],
      panel_c$per_miss_Post[i]
    ), "\n")
  }
  
  # Total Panel C
  total_c <- data %>% filter(rama4d_r4 == "Wholesale_trade")
  cat("\\addlinespace\n")
  cat(generate_line("", "", 
                    total_c$count_ing_missing_Pre,
                    total_c$count_ing_missing_Post,
                    total_c$per_miss_Pre,
                    total_c$per_miss_Post,
                    is_total = TRUE), "\n")
  cat("\\addlinespace\n")
  cat("\\midrule\n")
  
  # Panel D: Retail commerce
  cat("\\multicolumn{6}{c}{\\textbf{Panel D: Retail commerce}} \\\\\n")
  cat("\\midrule\n")
  
  panel_d_codes <- c("4724", "4729")
  panel_d <- data %>% filter(rama4d_r4 %in% panel_d_codes)
  for (i in 1:nrow(panel_d)) {
    cat(generate_line(
      sector_names[panel_d$rama4d_r4[i]],
      panel_d$rama4d_r4[i],
      panel_d$count_ing_missing_Pre[i],
      panel_d$count_ing_missing_Post[i],
      panel_d$per_miss_Pre[i],
      panel_d$per_miss_Post[i]
    ), "\n")
  }
  
  # Total Panel D
  total_d <- data %>% filter(rama4d_r4 == "Retail_commerce")
  cat("\\addlinespace\n")
  cat(generate_line("", "", 
                    total_d$count_ing_missing_Pre,
                    total_d$count_ing_missing_Post,
                    total_d$per_miss_Pre,
                    total_d$per_miss_Post,
                    is_total = TRUE), "\n")
  cat("\\addlinespace\n")
  cat("\\midrule\n")
  
  # Panel E: Unrelated
  cat("\\multicolumn{6}{c}{\\textbf{Panel E: Unrelated}} \\\\\n")
  cat("\\midrule\n")
  
  panel_e_codes <- c("4111", "0520", "4921", "2816", "1620", "8412", "5920", "8530", 
                     "3700", "9003", "2732", "6612", "8211", "6494", "6615", "9006",
                     "6521", "0990", "2394", "5912", "3822", "2813")
  panel_e <- data %>% filter(rama4d_r4 %in% panel_e_codes)
  for (i in 1:nrow(panel_e)) {
    cat(generate_line(
      sector_names[panel_e$rama4d_r4[i]],
      panel_e$rama4d_r4[i],
      panel_e$count_ing_missing_Pre[i],
      panel_e$count_ing_missing_Post[i],
      panel_e$per_miss_Pre[i],
      panel_e$per_miss_Post[i]
    ), "\n")
  }
  
  # Total Panel E
  total_e <- data %>% filter(rama4d_r4 == "All_unre")
  cat("\\addlinespace\n")
  cat(generate_line("", "", 
                    total_e$count_ing_missing_Pre,
                    total_e$count_ing_missing_Post,
                    total_e$per_miss_Pre,
                    total_e$per_miss_Post,
                    is_total = TRUE), "\n")
  
  # Cerrar tabla
  cat("\\bottomrule\n")
  cat("\\end{tabular}\n")
  cat("\\end{adjustbox}\n")
  cat("\\begin{flushleft}\n")
  cat("\\footnotesize \\textit{Notes:} The columns \"Missing\" and \"\\% Missing\" refer to the \\textbf{Income} variable. Source: GEIH 2022--2024. *** $p<0.01$, ** $p<0.05$, * $p<0.1$.\n")
  cat("\\end{flushleft}\n")
  cat("\\end{table}\n")
}

# Ejecutar y guardar en archivo
sink(glue("{datos}/Segundo documento/Salidas/txt/missings_table.tex"))
generate_latex_table(todo_wider)
sink()

#================================================

# Test de medias 

sig_stars <- function(p){
  if (is.na(p)) return("")
  else if (p < 0.01) return("***")
  else if (p < 0.05) return("**")
  else if (p < 0.1) return("*")
  else return("")
}

cod_trat <- c("1103", "1104", "8292")
cod_sim  <- c("1011", "1012", "1040", "1071", "1089")
cod_whole <- c("4632", "4631")
cod_retail <- c("4724", "4729")
cod_unre <- c("4111", "0520", "4921", "2816", "1620", "8412", "5920", "8530",
              "3700", "9003", "2732", "6612", "8211", "6494", "6615", "9006",
              "6521", "0990", "2394", "5912", "3822", "2813")

safe_p <- function(model) {
  out <- tryCatch(broom::tidy(model), error = function(e) NULL)
  if (is.null(out)) return(NA_real_)
  pv <- out$p.value[out$term == "post"]
  if (length(pv) == 0) return(NA_real_)
  return(as.numeric(pv[1]))
}

geih3 <- geih_ind %>%
  dplyr::filter(rama4d_r4 %in% c(cod_trat, cod_sim, cod_unre, cod_whole, cod_retail)) %>%
  dplyr::mutate(
    trimestre = dplyr::case_when(
      mes %in% c("01","02","03") ~ 1,
      mes %in% c("04","05","06") ~ 2,
      mes %in% c("07","08","09") ~ 3,
      TRUE ~ 4
    ),
    time    = as.yearqtr(paste(anio, trimestre), format = "%Y %q"),
    periodo = dplyr::if_else(time <= "2023 Q3", "Pre", "Post"),
    post    = as.integer(periodo == "Post"),
    inglabo = as.numeric(inglabo),
    fex_c18 = as.numeric(fex_c18),
    w       = fex_c18/36,
    miss    = as.integer(is.na(inglabo)),
    grupo3  = dplyr::case_when(
      rama4d_r4 %in% cod_trat ~ "Non_alcohol_beverage",
      rama4d_r4 %in% cod_sim  ~ "Other_food",
      rama4d_r4 %in% cod_unre ~ "All_unre",
      rama4d_r4 %in% cod_whole ~ "Wholesale",
      rama4d_r4 %in% cod_retail ~ "Retail",
      TRUE ~ NA_character_
    )
  ) %>%
  dplyr::filter(!is.na(grupo3))

pvals <- geih3 %>%
  group_split(grupo3) %>% 
  map_df(function(df){
    g <- unique(df$grupo3)
    p_sum_empleo            <- safe_p(lm(w ~ post, data = df))
    p_mean_ing              <- safe_p(lm(inglabo ~ post, data = df, weights = w))
    p_count_ing_missing     <- safe_p(lm(miss ~ post, data = df))
    p_count_ing_missing_fex <- safe_p(lm(miss ~ post, data = df, weights = w))
    
    tibble(
      rama4d_r4 = g,
      p_sum_empleo = p_sum_empleo,
      p_mean_ing = p_mean_ing,
      p_count_ing_missing = p_count_ing_missing,
      p_count_ing_missing_fex = p_count_ing_missing_fex
    )
  })

# --- añadir columnas de estrellas ---
pvals <- pvals %>%
  mutate(
    star_sum_empleo            = sapply(p_sum_empleo, sig_stars),
    star_mean_ing              = sapply(p_mean_ing, sig_stars),
    star_count_ing_missing     = sapply(p_count_ing_missing, sig_stars),
    star_count_ing_missing_fex = sapply(p_count_ing_missing_fex, sig_stars)
  ) %>%
  dplyr::select(rama4d_r4, starts_with("star_"))


fmt_num <- function(x, digits = 0) {
  
  ifelse(is.na(x), NA_character_, formatC(round(as.numeric(x), digits),
                                          format = "f", digits = digits,
                                          big.mark = ",", decimal.mark = "."))
}

grupo_labels <- c("Non_alcohol_beverage","Other_food","All_unre", "Wholesale", "Retail")


todo_wider_sig <- todo_wider %>%
  left_join(pvals, by = "rama4d_r4") %>%
  mutate(
    sum_empleo_Post            = ifelse(rama4d_r4 %in% grupo_labels,
                                        paste0(fmt_num(sum_empleo_Post, 0),            star_sum_empleo),
                                        fmt_num(sum_empleo_Post, 0)),
    mean_ing_Post              = ifelse(rama4d_r4 %in% grupo_labels,
                                        paste0(fmt_num(mean_ing_Post, 0),              star_mean_ing),
                                        fmt_num(mean_ing_Post, 0)),
    count_ing_missing_Post     = ifelse(rama4d_r4 %in% grupo_labels,
                                        paste0(fmt_num(count_ing_missing_Post, 0),     star_count_ing_missing),
                                        fmt_num(count_ing_missing_Post, 0)),
    count_ing_missing_fex_Post = ifelse(rama4d_r4 %in% grupo_labels,
                                        paste0(fmt_num(count_ing_missing_fex_Post, 0), star_count_ing_missing_fex),
                                        fmt_num(count_ing_missing_fex_Post, 0)),
    per_miss_Post              = ifelse(rama4d_r4 %in% grupo_labels,
                                        paste0(fmt_num(per_miss_Post, 2),              star_count_ing_missing),
                                        fmt_num(per_miss_Post, 2)),
    per_mis_fex_Post           = ifelse(rama4d_r4 %in% grupo_labels,
                                        paste0(fmt_num(per_mis_fex_Post, 2),           star_count_ing_missing_fex),
                                        fmt_num(per_mis_fex_Post, 2))
  ) %>%
  dplyr::select(-starts_with("star_"))


# Ahora por código de actividad


geih_rama <- geih_ind %>%
  filter(rama4d_r4 %in% c("1103", "1104", "8292", "1011", "1012", "1040", "1071", "1089",
                          "4632", "4631", "4724", "4729", "4111", "0520", "4921", "2816", "1620", "8412", "5920", "8530",
                          "3700", "9003", "2732", "6612", "8211", "6494", "6615", "9006",
                          "6521", "0990", "2394", "5912", "3822", "2813")) %>%
  mutate(
    trimestre = case_when(
      mes %in% c("01","02","03") ~ 1,
      mes %in% c("04","05","06") ~ 2,
      mes %in% c("07","08","09") ~ 3,
      TRUE ~ 4
    ),
    time    = as.yearqtr(paste(anio, trimestre), format = "%Y %q"),
    periodo = if_else(time <= "2023 Q3", "Pre", "Post"),
    post    = as.integer(periodo == "Post"),
    inglabo = as.numeric(inglabo),
    fex_c18  = as.numeric(fex_c18),
    w       = fex_c18/36,
    miss    = as.integer(is.na(inglabo))
  )

pvals_r <- geih_rama %>%
  group_split(rama4d_r4) %>%
  map_df(function(df) {
    r <- unique(df$rama4d_r4)
    p_sum_empleo            <- safe_p(lm(w ~ post, data = df))
    p_mean_ing              <- safe_p(lm(inglabo ~ post, data = df, weights = w))
    p_count_ing_missing     <- safe_p(lm(miss ~ post, data = df))
    p_count_ing_missing_fex <- safe_p(lm(miss ~ post, data = df, weights = w))
    tibble(
      rama4d_r4 = r,
      p_sum_empleo = p_sum_empleo,
      p_mean_ing = p_mean_ing,
      p_count_ing_missing = p_count_ing_missing,
      p_count_ing_missing_fex = p_count_ing_missing_fex
    )
  })

pvals_r <- pvals_r %>%
  mutate(
    star_sum_empleo            = sapply(p_sum_empleo, sig_stars),
    star_mean_ing              = sapply(p_mean_ing, sig_stars),
    star_count_ing_missing     = sapply(p_count_ing_missing, sig_stars),
    star_count_ing_missing_fex = sapply(p_count_ing_missing_fex, sig_stars)
  ) %>%
  dplyr::select(rama4d_r4, starts_with("star_"))

todo_wider_sig <- todo_wider %>%
  left_join(pvals_r, by = "rama4d_r4") %>%
  mutate(
    sum_empleo_Post            = paste0(fmt_num(as.numeric(sum_empleo_Post), 0),            coalesce(star_sum_empleo, "")),
    mean_ing_Post              = paste0(fmt_num(as.numeric(mean_ing_Post), 0),              coalesce(star_mean_ing, "")),
    count_ing_missing_Post     = paste0(fmt_num(as.numeric(count_ing_missing_Post), 0),     coalesce(star_count_ing_missing, "")),
    count_ing_missing_fex_Post = paste0(fmt_num(as.numeric(count_ing_missing_fex_Post), 0), coalesce(star_count_ing_missing_fex, "")),
    per_miss_Post              = paste0(fmt_num(as.numeric(per_miss_Post), 2),              coalesce(star_count_ing_missing, "")),
    per_mis_fex_Post           = paste0(fmt_num(as.numeric(per_mis_fex_Post), 2),           coalesce(star_count_ing_missing_fex, ""))
  ) %>%
  dplyr::select(-starts_with("star_"))

todo_wider_sig %>%
  kable(format = "latex", booktabs = TRUE, caption = "Mi tabla con significancia en Post (por grupo)")

# "8412","8530","2394","4111","8211","6494","9003","6612",
# "0520","1620","2732"
# Executive activities of the public administration (8412)
# Establishments combining different levels of education (8530)
# Manufacture of cement, lime and plaster (2394)
# Construction of residential buildings (4111)
# Combined office administrative services activities (8211)
# Other fund distribution activities (6494)
# Theatrical creation (9003)
# Securities and commodity contract brokerage (6612)
# Lignite coal mining (0520)
# Manufacture of wood veneer sheets (1620)
# Manufacture of wiring devices (2732)

libro_excel <- createWorkbook()
addWorksheet(libro_excel, sheetName = "tabla_sector")
writeData(libro_excel,
          sheet = "tabla_sector",
          todo_wider)

## Tabla individual ----

geih_ind <- geih_ind %>% 
  dplyr::mutate(
    tipo_experimento = case_when(
      rama4d_r4 %in% cod_trat ~ "Non-alcoholic beverage",
      rama4d_r4 %in% cod_sim ~ "Other food",
      rama4d_r4 %in% cod_whole ~ "Wholesale trade",
      rama4d_r4 %in% cod_retail ~ "Retail commerce",
      rama4d_r4 %in% cod_unre ~ "Unrelated control",
      T ~ "Other"
    ),
    trimestre = case_when(
      mes %in% c("01", "02", "03") ~ 1,
      mes %in% c("04", "05", "06") ~ 2,
      mes %in% c("07", "08", "09") ~ 3,
      TRUE ~ 4
    ),
    inglabo = as.numeric(inglabo),
    horaspri_ci = as.numeric(horaspri_ci),
    informal_ci = as.numeric(informal_ci),
    fex_c18 = as.numeric(fex_c18),
    clase = as.numeric(clase),
    niv_edu = case_when(
      p3042 == 3 ~ "Primary",
      p3042 %in% c("4", "5", "6", "7") ~ "Secundary",
      p3042 %in% c("8", "9", "10", "11", "12", "13") ~ "Tertiary",
      TRUE ~ NA_character_
    )
  ) %>% 
  dplyr::mutate(
    time = as.yearqtr(paste(anio, trimestre),
                      format = "%Y %q")
  ) %>% 
  dplyr::mutate(
    periodo = case_when(
      time <= "2023 Q3" ~ "Pre",
      TRUE ~ "Post"
    )
  )

descriptiva_ind <- geih_ind %>% 
  filter(
    tipo_experimento != "Other"
  ) %>% 
  dplyr::group_by(
    tipo_experimento,
    periodo
  ) %>% 
  dplyr::summarise(
    Labor_income = mean(inglabo, w = (fex_c18/36), na.rm = T),
    hour_worked = mean(horastot_ci, w = (fex_c18/36), na.rm = T),
    informality = 100 * mean(informal_ci, w = (fex_c18/36), na.rm = T),
    small_firm = 100 * sum(ifelse(tamemp_ci == 1, fex_c18/36, 0), na.rm = TRUE) / sum(if_else(!is.na(tamemp_ci),fex_c18/36,0)),
    medium_firm = 100 * sum(ifelse(tamemp_ci == 2, fex_c18/36, 0), na.rm = TRUE) / sum(if_else(!is.na(tamemp_ci),fex_c18/36,0)),
    large_firm = 100 * sum(ifelse(tamemp_ci == 3, fex_c18/36, 0), na.rm = TRUE) / sum(if_else(!is.na(tamemp_ci),fex_c18/36,0)),
    urban = 100 * sum(ifelse(clase == 1, fex_c18/36, 0), na.rm = T) / sum(if_else(!is.na(clase),fex_c18/36,0)),
    rural = 100 * sum(ifelse(clase == 2, fex_c18/36, 0), na.rm = T) / sum(if_else(!is.na(clase),fex_c18/36,0)),
    female = 100 * sum(ifelse(sexo_ci == 2, fex_c18/36, 0), na.rm = T) / sum(if_else(!is.na(sexo_ci),fex_c18/36,0)),
    male = 100 * sum(ifelse(sexo_ci == 1, fex_c18/36, 0), na.rm = T) / sum(if_else(!is.na(sexo_ci),fex_c18/36,0)),
    primary = 100 * sum(ifelse(niv_edu == "Primary", fex_c18/36, 0), na.rm = T) / sum(if_else(!is.na(niv_edu),fex_c18/36,0)),
    secundary = 100 * sum(ifelse(niv_edu == "Secundary", fex_c18/36, 0), na.rm = T) / sum(if_else(!is.na(niv_edu),fex_c18/36,0)),
    tertiary = 100 * sum(ifelse(niv_edu == "Tertiary", fex_c18/36, 0), na.rm = T) / sum(if_else(!is.na(niv_edu),fex_c18/36,0)),
    Total = sum(fex_c18)/36
  )

descriptiva_ind_long <- descriptiva_ind %>% 
  pivot_longer(
    cols = c(Labor_income, hour_worked, informality, small_firm, medium_firm,
             large_firm, urban, rural, female, male, primary, secundary,
             tertiary, Total),
    names_to = "variable",
    values_to = "valor"
  ) %>% 
  pivot_wider(
    names_from = c(tipo_experimento, periodo),
    values_from = valor,
    names_glue = "mean_{tipo_experimento}_{periodo}"
  )



addWorksheet(libro_excel, sheetName = "tabla_individual")
writeData(libro_excel,
          sheet = "tabla_individual",
          descriptiva_ind_long)

# Adjuntar estrellas de diferencia de medias

# 0) Variables a testear (ajusta si quieres eliminar/agregar)
vars_to_test <- c(
  # continuas
  "inglabo",
  "horastot_ci",
  "informal_ci",
  # dummies (estas se interpretan como % si multiplicas por 100)
  "small_firm", "medium_firm", "large_firm",
  "urban", "rural",
  "female", "male",
  "primary", "secundary", "tertiary"
)

# 1) Preparar microdatos: crear dummies que correspondan a tus proporciones
geih_ind2 <- geih_ind %>%
  filter(tipo_experimento != "Other") %>%
  mutate(
    small_firm = if_else(tamemp_ci == 1, 1, 0),
    medium_firm = if_else(tamemp_ci == 2, 1, 0),
    large_firm = if_else(tamemp_ci == 3, 1, 0),
    urban = if_else(clase == 1, 1, 0),
    rural = if_else(clase == 2, 1, 0),
    female = if_else(sexo_ci == 2, 1, 0),
    male   = if_else(sexo_ci == 1, 1, 0),
    primary   = if_else(niv_edu == "Primary", 1, 0),
    secundary = if_else(niv_edu == "Secundary", 1, 0),
    tertiary  = if_else(niv_edu == "Tertiary", 1, 0)
  )

# 2) Diseño muestral con tu factor de expansión
des <- svydesign(ids = ~1, weights = ~I(fex_c18/36), data = geih_ind2)

# 3) Función auxiliar para detectar pre/post (si tus niveles son 'pre' y 'post' lo deja como tal)
detect_period_labels <- function(design_sub) {
  periods <- unique(na.omit(as.character(design_sub$variables$periodo)))
  periods <- as.character(periods)
  if (length(periods) != 2) return(NULL)
  low <- tolower(periods)
  if (any(str_detect(low, "pre")) && any(str_detect(low, "post"))) {
    pre <- periods[which(str_detect(low, "pre"))[1]]
    post <- periods[which(str_detect(low, "post"))[1]]
    return(c(pre = pre, post = post))
  } else {
    # fallback: tomar el primero como "pre" y el segundo como "post"
    return(c(pre = periods[1], post = periods[2]))
  }
}

# 4) Función que corre tests para una variable y un tipo_experimento
run_test_var_te <- function(var, te, design) {
  sub_des <- tryCatch(subset(design, tipo_experimento == te), error = function(e) NULL)
  if (is.null(sub_des)) {
    return(tibble(tipo_experimento = te, variable = var,
                  mean_pre = NA_real_, se_pre = NA_real_,
                  mean_post = NA_real_, se_post = NA_real_,
                  diff = NA_real_, se_diff = NA_real_,
                  t_approx = NA_real_, p_value = NA_real_))
  }
  
  labels <- detect_period_labels(sub_des)
  if (is.null(labels)) {
    return(tibble(tipo_experimento = te, variable = var,
                  mean_pre = NA_real_, se_pre = NA_real_,
                  mean_post = NA_real_, se_post = NA_real_,
                  diff = NA_real_, se_diff = NA_real_,
                  t_approx = NA_real_, p_value = NA_real_))
  }
  
  # medias (svymean) para cada periodo por separado
  mean_pre_obj <- tryCatch(svymean(as.formula(paste0("~", var)), design = subset(sub_des, periodo == labels["pre"]), na.rm = TRUE),
                           error = function(e) NULL)
  mean_post_obj <- tryCatch(svymean(as.formula(paste0("~", var)), design = subset(sub_des, periodo == labels["post"]), na.rm = TRUE),
                            error = function(e) NULL)
  
  if (is.null(mean_pre_obj) || is.null(mean_post_obj)) {
    return(tibble(tipo_experimento = te, variable = var,
                  mean_pre = NA_real_, se_pre = NA_real_,
                  mean_post = NA_real_, se_post = NA_real_,
                  diff = NA_real_, se_diff = NA_real_,
                  t_approx = NA_real_, p_value = NA_real_))
  }
  
  mean_pre  <- as.numeric(coef(mean_pre_obj))
  se_pre    <- as.numeric(SE(mean_pre_obj))
  mean_post <- as.numeric(coef(mean_post_obj))
  se_post   <- as.numeric(SE(mean_post_obj))
  
  # svyttest para p-valor (test directo pre vs post)
  svytest_obj <- tryCatch(svyttest(as.formula(paste0(var, " ~ periodo")), design = sub_des),
                          error = function(e) NULL)
  p_val <- if (!is.null(svytest_obj)) {
    # svyttest devuelve objeto con elemento 'p.value'
    svytest_obj$p.value
  } else {
    NA_real_
  }
  
  diff <- mean_post - mean_pre
  se_diff <- ifelse(!is.na(se_pre) & !is.na(se_post),
                    sqrt(se_pre^2 + se_post^2),
                    NA_real_)
  t_approx <- ifelse(!is.na(se_diff) & se_diff > 0, diff / se_diff, NA_real_)
  
  tibble(
    tipo_experimento = te,
    variable = var,
    mean_pre  = mean_pre,
    se_pre    = se_pre,
    mean_post = mean_post,
    se_post   = se_post,
    diff = diff,
    se_diff = se_diff,
    t_approx = t_approx,
    p_value = p_val
  )
}

# 5) Ejecutar para todos los experimentos y variables (esto puede tardar un poco dependiendo del tamaño)
experimentos <- unique(geih_ind2$tipo_experimento)

results_long <- map_dfr(experimentos, function(te) {
  map_dfr(vars_to_test, ~ run_test_var_te(.x, te, des))
})

# 6) Para las variables que representan dummies/proporciones, convertir medias a porcentajes
dummy_vars <- c("small_firm","medium_firm","large_firm",
                "urban","rural","female","male",
                "primary","secundary","tertiary")

results_long <- results_long %>%
  mutate(
    is_dummy = variable %in% dummy_vars,
    mean_pre  = if_else(is_dummy, mean_pre * 100, mean_pre),
    mean_post = if_else(is_dummy, mean_post * 100, mean_post),
    diff      = if_else(is_dummy, diff * 100, diff),
    se_pre    = if_else(is_dummy, se_pre * 100, se_pre),
    se_post   = if_else(is_dummy, se_post * 100, se_post),
    se_diff   = if_else(is_dummy, se_diff * 100, se_diff)
  ) %>%
  dplyr::select(-is_dummy)

# 7) Pivotar a wide para tener columnas por variable
results_wide <- results_long %>%
  pivot_wider(
    id_cols = tipo_experimento,
    names_from = variable,
    values_from = c(mean_pre, se_pre, mean_post, se_post, diff, se_diff, t_approx, p_value),
    names_glue = "{.value}_{variable}"
  )

# 8) Función para transformar p-valor a asteriscos
p_to_stars <- function(p) {
  if (is.na(p)) return("")
  if (p < 0.001) return("***")
  if (p < 0.01)  return("**")
  if (p < 0.05)  return("*")
  return("")
}

# 9) Formatear números y pegar asteriscos en todas las columnas *_mean_post
format_number <- function(x, digits = 2) {
  ifelse(is.na(x), NA_character_,
         prettyNum(round(x, digits), big.mark = ".", decimal.mark = ",", nsmall = digits))
}

# 10) Aplicar formato y añadir asteriscos en cada columna mean_post_{var} usando su p_value_{var}
for (v in vars_to_test) {
  mean_post_col <- paste0("mean_post_", v)
  p_col <- paste0("p_value_", v)
  
  if (mean_post_col %in% names(results_wide)) {
    # crear columna formateada con estrella
    results_wide <- results_wide %>%
      mutate(
        !!mean_post_col := {
          vec_mean <- .data[[mean_post_col]]
          vec_p    <- if (p_col %in% names(results_wide)) .data[[p_col]] else rep(NA_real_, nrow(.))
          formatted <- format_number(vec_mean, digits = ifelse(v %in% dummy_vars, 2, 2))
          # pegar estrellas
          mapply(function(m, p, f) {
            if (is.na(m)) return(NA_character_)
            paste0(f, ifelse(is.na(p), "", p_to_stars(p)))
          }, vec_mean, vec_p, formatted, SIMPLIFY = TRUE, USE.NAMES = FALSE)
        }
      )
  }
}

# 11) (Opcional) crear columnas *_mean_pre formateadas también (si prefieres)
for (v in vars_to_test) {
  mean_pre_col <- paste0("mean_pre_", v)
  if (mean_pre_col %in% names(results_wide)) {
    results_wide <- results_wide %>%
      mutate(
        !!mean_pre_col := format_number(.data[[mean_pre_col]], digits = ifelse(v %in% dummy_vars, 2, 2))
      )
  }
}

# 12) Reordenar columnas para que sea legible (tipo_experimento primero)
results_wide <- results_wide %>% dplyr::select(tipo_experimento, everything())

results_wide <- results_wide %>% 
  dplyr::select(
    tipo_experimento,
    contains("mean")
  )

mean_post_cols <- names(results_wide)[grepl("^mean_post_", names(results_wide))]

signif_by_experiment <- results_wide %>%
  dplyr::select(tipo_experimento, all_of(mean_post_cols)) %>%
  pivot_longer(-tipo_experimento,
               names_to = "col",
               values_to = "val") %>%
  mutate(
    variable = sub("^mean_post_", "", col),
    has_star = str_detect(as.character(val), "\\*")  # true si hay al menos un '*' en el string
  ) %>%
  filter(has_star) %>%
  group_by(tipo_experimento) %>%
  summarise(
    signif_vars = if(n()==0) "" else paste(variable, collapse = ", "),
    n_signif = n(),
    .groups = "drop"
  )

#########################################

openxlsx::saveWorkbook(
  libro_excel,
  glue("{datos}/Segundo documento/Salidas/xlsx/tabla_descriptiva.xlsx"),
  overwrite = TRUE
)


# todo_wider %>%
#   kable(format = "latex", booktabs = TRUE, caption = "Mi tabla")
# 
# # descriptiva_ind_long <- descriptiva_ind_long %>% 
# #   mutate(across(where(is.numeric), ~ round(.x, 0)))
# 
# descriptiva_ind_long %>%
#   kable(format = "latex", booktabs = TRUE, caption = "Mi tabla ind")

####################### GENERACIÓN DE LATEX PANEL ############################

# FUNCIÓN PARA FORMATEAR NÚMEROS

format_number <- function(x, decimals = 0) {
  if (is.na(x)) return("-")
  if (decimals == 0) {
    formatted <- format(round(x), big.mark = "{,}", scientific = FALSE, trim = TRUE)
  } else {
    formatted <- format(round(x, decimals), big.mark = "{,}", scientific = FALSE, trim = TRUE, nsmall = decimals)
  }
  return(formatted)
}

# ==============================================================================
# 1. PREPARAR DATOS INDIVIDUALES
# ==============================================================================

# Definir el orden de las variables
var_order <- c("Labor_income", "hour_worked", "informality", 
               "small_firm", "medium_firm", "large_firm",
               "urban", "rural", "female", "male",
               "primary", "secundary", "tertiary")

# Nombres legibles para la tabla
var_labels <- c(
  "Labor_income" = "Labor income",
  "hour_worked" = "Hours worked",
  "informality" = "Informality",
  "small_firm" = "Small firm",
  "medium_firm" = "Medium firm",
  "large_firm" = "Large firm",
  "urban" = "Urban",
  "rural" = "Rural",
  "female" = "Female",
  "male" = "Male",
  "primary" = "Primary",
  "secundary" = "Secondary",
  "tertiary" = "Tertiary"
)

# 2. DEFINIR ESTRUCTURA DE SECTORES

sectores_panel <- list(
  A = list(
    name = "Non-Alcoholic Beverages Production",
    group = "Non_alcohol_beverage",  # Nombre que viene en descriptiva_ind_long
    sectores = tribble(
      ~code, ~name,
      "1103", "Production of malt beverages",
      "1104", "Production of non-alcoholic beverages",
      "8292", "Packaging and bottling"
    )
  ),
  B = list(
    name = "Other Food Production",
    group = "Other_food",
    sectores = tribble(
      ~code, ~name,
      "1011", "Meat processing",
      "1012", "Fish processing",
      "1040", "Dairy products",
      "1071", "Sugar refining",
      "1089", "Manufacture of other food products"
    )
  ),
  C = list(
    name = "Wholesale Trade",
    group = "Wholesale_trade",
    sectores = tribble(
      ~code, ~name,
      "4632", "Wholesale of tobacco and beverages",
      "4631", "Wholesale of other food products"
    )
  ),
  D = list(
    name = "Retail Trade",
    group = "Retail_commerce",
    sectores = tribble(
      ~code, ~name,
      "4724", "Retail of tobacco and beverages",
      "4729", "Retail of other food products"
    )
  ),
  E = list(
    name = "Unrelated Control Sectors",
    group = "All_unre",
    sectores = tribble(
      ~code, ~name,
      "4111", "Residential building construction",
      "0520", "Lignite mining",
      "4921", "Passenger transport",
      "2816", "Manufacture of lifting equipment",
      "1620", "Manufacture of wood veneers",
      "8412", "Public administration activities",
      "5920", "Sound recording and editing",
      "8530", "Educational establishments",
      "3700", "Sewage treatment",
      "9003", "Theatrical creation",
      "2732", "Wiring devices",
      "6612", "Securities brokerage",
      "8211", "Combined office admin services",
      "6494", "Fund distribution activities",
      "6615", "Currency exchange activities",
      "9006", "Theatrical activities",
      "6521", "Health social insurance services",
      "0990", "Mining support activities",
      "2394", "Cement, lime and plaster",
      "5912", "Film post-production activities",
      "3822", "Waste treatment and disposal",
      "2813", "Manufacture of pumps and compressors"
    )
  )
)

# 3. PREPARAR DATOS INDIVIDUALES

ind_data <- descriptiva_ind_long %>%
  dplyr::select(variable, starts_with("mean_")) %>%
  pivot_longer(
    cols = starts_with("mean_"),
    names_to = "group_period",
    values_to = "value"
  ) %>%
  dplyr::mutate(
    # Extraer grupo y periodo
    group = case_when(
      str_detect(group_period, "Non-alcoholic beverage") ~ "Non_alcohol_beverage",
      str_detect(group_period, "Other food") ~ "Other_food",
      str_detect(group_period, "Wholesale trade") ~ "Wholesale_trade",
      str_detect(group_period, "Retail commerce") ~ "Retail_commerce",
      str_detect(group_period, "Unrelated control") ~ "All_unre",
      TRUE ~ NA_character_
    ),
    period = if_else(str_detect(group_period, "_Post$"), "Post", "Pre"),
    variable = factor(variable, levels = var_order)
  ) %>%
  dplyr::select(variable, group, period, value) %>%
  arrange(variable, group, period)

# 4. PREPARAR DATOS DE SECTOR

sector_data <- todo_wider %>%
  dplyr::select(rama4d_r4, sum_empleo_Pre, sum_empleo_Post, 
         mean_ing_Pre, mean_ing_Post) %>%
  dplyr::filter(!rama4d_r4 %in% c("Non_alcohol_beverage", "Other_food", 
                           "Wholesale_trade", "Retail_commerce", "All_unre"))

# 5. FUNCIÓN PARA GENERAR UNA FILA DE LA TABLA

generate_row <- function(var_name, pre_val, post_val, 
                         sector_name = NULL, sector_code = NULL,
                         count_pre = NULL, count_post = NULL,
                         mean_pre = NULL, mean_post = NULL) {
  
  # Formatear valores individuales
  if (var_name == "" || is.na(var_name)) {
    var_label <- ""
    pre_formatted <- ""
    post_formatted <- ""
  } else {
    var_label <- var_labels[var_name]
    
    if (var_name == "Labor_income") {
      pre_formatted <- format_number(pre_val, 0)
      post_formatted <- format_number(post_val, 0)
    } else if (var_name == "hour_worked") {
      pre_formatted <- format_number(pre_val, 1)
      post_formatted <- format_number(post_val, 1)
    } else {
      pre_formatted <- format_number(pre_val, 1)
      post_formatted <- format_number(post_val, 1)
    }
  }
  
  # Formatear valores de sector
  if (!is.null(sector_name)) {
    count_pre_fmt <- format_number(count_pre, 0)
    count_post_fmt <- format_number(count_post, 0)
    mean_pre_fmt <- format_number(mean_pre, 0)
    mean_post_fmt <- format_number(mean_post, 0)
    
    sector_cols <- glue("{sector_name} & {sector_code} & {count_pre_fmt} & {count_post_fmt} & {mean_pre_fmt} & {mean_post_fmt}")
  } else {
    sector_cols <- " &  - & - & -  & -  & - "
  }
  
  row <- glue("{var_label} & {pre_formatted} & {post_formatted} & {sector_cols} \\\\")
  
  return(as.character(row))
}

# ==============================================================================
# 6. FUNCIÓN PARA GENERAR UN PANEL
# ==============================================================================

generate_panel <- function(panel_info, panel_letter) {
  
  group_name <- panel_info$group
  
  # Filtrar datos individuales para este grupo
  ind_subset <- ind_data %>%
    dplyr::filter(group == group_name) %>%
    tidyr::pivot_wider(names_from = period, values_from = value, 
                       names_prefix = "period_") %>%
    dplyr::rename(Pre = period_Pre, Post = period_Post)
  
  # Filtrar datos de sector
  sector_codes <- panel_info$sectores$code
  sector_subset <- sector_data %>%
    dplyr::filter(rama4d_r4 %in% sector_codes) %>%
    dplyr::left_join(panel_info$sectores, by = c("rama4d_r4" = "code")) %>%
    dplyr::arrange(match(rama4d_r4, sector_codes))  # Mantener orden definido
  
  # Generar filas
  rows <- c()
  rows <- c(rows, "\\midrule")
  rows <- c(rows, glue("\\multicolumn{{9}}{{c}}{{\\textbf{{Panel {panel_letter}: {panel_info$name}}}}} \\\\"))
  rows <- c(rows, "\\midrule")
  
  # Número de variables y sectores
  n_vars <- nrow(ind_subset)
  n_sectors <- nrow(sector_subset)
  
  for (i in 1:max(n_vars, n_sectors)) {
    
    # Datos individuales
    if (i <= n_vars) {
      var_row <- ind_subset[i, ]
      var_name <- as.character(var_row$variable)
      pre_val <- var_row$Pre
      post_val <- var_row$Post
    } else {
      var_name <- ""
      pre_val <- NA
      post_val <- NA
    }
    
    # Datos de sector
    if (i <= n_sectors) {
      sector_row <- sector_subset[i, ]
      sector_name <- sector_row$name
      sector_code <- sector_row$rama4d_r4
      count_pre <- sector_row$sum_empleo_Pre
      count_post <- sector_row$sum_empleo_Post
      mean_pre <- sector_row$mean_ing_Pre
      mean_post <- sector_row$mean_ing_Post
    } else {
      sector_name <- NULL
      sector_code <- NULL
      count_pre <- NULL
      count_post <- NULL
      mean_pre <- NULL
      mean_post <- NULL
    }
    
    row <- generate_row(var_name, pre_val, post_val,
                        sector_name, sector_code,
                        count_pre, count_post,
                        mean_pre, mean_post)
    rows <- c(rows, row)
  }
  
  # CORRECCIÓN: Obtener totales de todo_wider que tiene los grupos agregados
  total_group <- todo_wider %>%
    dplyr::filter(rama4d_r4 == group_name)
  
  if (nrow(total_group) > 0) {
    total_ind_pre <- total_group$sum_empleo_Pre
    total_ind_post <- total_group$sum_empleo_Post
  } else {
    # Si no existe en todo_wider, sumar los sectores individuales
    total_ind_pre <- sum(sector_subset$sum_empleo_Pre, na.rm = TRUE)
    total_ind_post <- sum(sector_subset$sum_empleo_Post, na.rm = TRUE)
  }
  
  # Calcular total de sector (igual que total individual)
  total_sector_pre <- total_ind_pre
  total_sector_post <- total_ind_post
  
  rows <- c(rows, "\\midrule")
  rows <- c(rows, glue("\\textit{{Total (N)}} & {format_number(total_ind_pre, 0)} & {format_number(total_ind_post, 0)} & \\textit{{Total (sector)}} & - & {format_number(total_sector_pre, 0)} & {format_number(total_sector_post, 0)} & - & - \\\\"))
  
  if (panel_letter != "E") {
    rows <- c(rows, "\\addlinespace")
  }
  
  return(rows)
}

# ==============================================================================
# 7. GENERAR LA TABLA COMPLETA
# ==============================================================================

# Header
header <- c(
  "\\begin{table}[H]",
  "\\caption{Descriptive Statistics by Individual and Sector Characteristics} \\label{tab:desc_stats}",
  "\\centering",
  "\\begin{adjustbox}{max width=\\textwidth}",
  "\\begin{tabular}{l r r | l r rr rr}",
  "\\toprule",
  "\\multicolumn{3}{c}{\\textbf{Individual Level}} & \\multicolumn{6}{c}{\\textbf{Sector Level}} \\\\",
  "\\cmidrule(lr){1-3}\\cmidrule(lr){4-9}",
  "\\textbf{Variable} ",
  "  & \\makecell{\\textbf{Mean Pre}\\\\\\textbf{(1)}} ",
  "  & \\makecell{\\textbf{Mean Post}\\\\\\textbf{(2)}} ",
  "  & \\textbf{Sector} ",
  "  & \\textbf{Code} ",
  "  & \\makecell{\\textbf{Count Pre}\\\\\\textbf{(3)}} ",
  "  & \\makecell{\\textbf{Count Post}\\\\\\textbf{(4)}} ",
  "  & \\makecell{\\textbf{Mean Pre}\\\\\\textbf{(5)}} ",
  "  & \\makecell{\\textbf{Mean Post}\\\\\\textbf{(6)}} \\\\"
)

# Generar paneles
panel_a <- generate_panel(sectores_panel$A, "A")
panel_b <- generate_panel(sectores_panel$B, "B")
panel_c <- generate_panel(sectores_panel$C, "C")
panel_d <- generate_panel(sectores_panel$D, "D")
panel_e <- generate_panel(sectores_panel$E, "E")

# Footer
footer <- c(
  "\\bottomrule",
  "\\end{tabular}",
  "\\end{adjustbox}",
  "\\begin{flushleft}",
  "\\footnotesize \\textit{Notes: } Individual-level statistics (columns 1–2) report pre- and post-reform means for labor outcomes and worker characteristics. Sector-level statistics (columns 3–6) report total employment and average income at the ISIC 4-digit level. All statistics are calculated using sampling weights divided by 36 to obtain monthly averages, as the dataset pools 36 months of nationally representative survey data (2022–2024). Asterisks indicate statistically significant differences in means between pre- and post-periods based on mean comparison tests, applied only to columns reporting averages (columns 1, 2, 5, and 6). The sectors included in Panel E are based on the highest SCM/SDiD weights in the main results and are unrelated to the food value chain. \\newline",
  "*** $p<0.01$, ** $p<0.05$, * $p<0.1$. \\newline \\textit{Source: } Authors' calculations based on GEIH 2022--2024.",
  "\\end{flushleft}",
  "\\end{table}"
)

# Combinar todo
full_table <- c(header, panel_a, panel_b, panel_c, panel_d, panel_e, footer)

# Escribir a archivo
writeLines(full_table,
           glue("{datos}/Segundo documento/Salidas/txt/descriptive_table.tex")
)
# También imprimir en consola
cat(full_table, sep = "\n")
