## Objetivo es realizar el sintético y sdid ####

## Cargar paquetes ----

rm(list=ls())

packageList<-c("tidyverse", "stringr", "RCurl", "glue","readr","ggrepel",
               "haven","survey", "readxl", "gridExtra","xlsx",
               "XLConnect", "scales","colorspace", "broom","janitor","rlang",
               "samplingbook", "sf", "openxlsx", "RSQLite", "DBI", "networkD3",
               "ggalluvial", "ggplot2", "skimr", "lubridate", "svglite", "httr",
               "jsonlite", "purrr","robotstxt", "XML", "ggdensity", "gganimate",
               "ggpubr", "forecast", "tsibble", "timetk", "broom", "zoo",
               "synthdid", "glue", "pracma", "BMisc", "knitr", "kableExtra")

lapply(packageList, require, character.only = TRUE)

## Traer base de datos ----

datos <- "C:/Users/Usuario/Universidad del rosario/Envejecimiento y Food Policy Economia - Documentos/Food Policy"

## Carga de datos ----

geih_ind <- read_dta(
  glue("{datos}/Datos_procesados/GEIH/GEIH_caracteristicas_ocupados_depurada.dta")
)

# Non-Alcoholic beverage ----

tratados <- geih_ind %>%
  dplyr::filter(rama4d_r4 %in% c("1103", "1104", "8292")) %>%
  dplyr::mutate(
    trimestre = case_when(
      mes %in% c("01", "02", "03") ~ 1,
      mes %in% c("04", "05", "06") ~ 2,
      mes %in% c("07", "08", "09") ~ 3,
      TRUE ~ 4
    ),
    time    = as.yearqtr(paste(anio, trimestre), format = "%Y %q"),
    periodo = case_when(time <= "2023 Q3" ~ "Pre", TRUE ~ "Post")
  )

cantidad_tratados_pre_post <- tratados %>%
  dplyr::mutate(inglabo = as.numeric(inglabo), fex_c18 = as.numeric(fex_c18)) %>%
  dplyr::group_by(periodo) %>%
  dplyr::summarise(cantidad = round(sum(fex_c18, na.rm = TRUE) / 36, 0))

base_trat <- tratados %>%
  dplyr::mutate(inglabo = as.numeric(inglabo), fex_c18 = as.numeric(fex_c18)) %>%
  dplyr::group_by(rama4d_r4, periodo) %>%
  summarise(
    sum_empleo            = round(sum(fex_c18, na.rm = TRUE) / 36, 0),
    mean_ing              = mean(inglabo, w = (fex_c18 / 36), na.rm = TRUE),
    count_ing_missing     = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE), 0),
    per_miss              = (sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex           = (sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE) /
                               (sum(fex_c18, na.rm = TRUE) / 36)) * 100,
    .groups = "drop"
  )

base_trat_junta <- tratados %>%
  dplyr::mutate(inglabo = as.numeric(inglabo), fex_c18 = as.numeric(fex_c18)) %>%
  dplyr::group_by(periodo) %>%
  summarise(
    sum_empleo            = sum(fex_c18) / 36,
    mean_ing              = mean(inglabo, w = (fex_c18 / 36), na.rm = TRUE),
    count_ing_missing     = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE), 0),
    per_miss              = (sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex           = (sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE) /
                               (sum(fex_c18, na.rm = TRUE) / 36)) * 100,
    .groups = "drop"
  )

# Other food ----

similar <- geih_ind %>%
  dplyr::filter(rama4d_r4 %in% c("1011", "1012", "1040", "1071", "1089")) %>%
  dplyr::mutate(
    trimestre = case_when(
      mes %in% c("01", "02", "03") ~ 1,
      mes %in% c("04", "05", "06") ~ 2,
      mes %in% c("07", "08", "09") ~ 3,
      TRUE ~ 4
    ),
    time    = as.yearqtr(paste(anio, trimestre), format = "%Y %q"),
    periodo = case_when(time <= "2023 Q3" ~ "Pre", TRUE ~ "Post")
  )

base_simil <- similar %>%
  dplyr::mutate(inglabo = as.numeric(inglabo), fex_c18 = as.numeric(fex_c18)) %>%
  dplyr::group_by(rama4d_r4, periodo) %>%
  summarise(
    sum_empleo            = sum(fex_c18) / 36,
    mean_ing              = mean(inglabo, w = (fex_c18 / 36), na.rm = TRUE),
    count_ing_missing     = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE), 0),
    per_miss              = (sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex           = (sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE) /
                               (sum(fex_c18, na.rm = TRUE) / 36)) * 100,
    .groups = "drop"
  )

base_simil_junta <- similar %>%
  dplyr::mutate(inglabo = as.numeric(inglabo), fex_c18 = as.numeric(fex_c18)) %>%
  dplyr::group_by(periodo) %>%
  summarise(
    sum_empleo            = sum(fex_c18) / 36,
    mean_ing              = mean(inglabo, w = (fex_c18 / 36), na.rm = TRUE),
    count_ing_missing     = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE), 0),
    per_miss              = (sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex           = (sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE) /
                               (sum(fex_c18, na.rm = TRUE) / 36)) * 100,
    .groups = "drop"
  )

# Wholesale trade ----

wholesale <- geih_ind %>%
  dplyr::filter(rama4d_r4 %in% c("4632", "4631")) %>%
  dplyr::mutate(
    trimestre = case_when(
      mes %in% c("01", "02", "03") ~ 1,
      mes %in% c("04", "05", "06") ~ 2,
      mes %in% c("07", "08", "09") ~ 3,
      TRUE ~ 4
    ),
    time    = as.yearqtr(paste(anio, trimestre), format = "%Y %q"),
    periodo = case_when(time <= "2023 Q3" ~ "Pre", TRUE ~ "Post")
  )

base_wholesale <- wholesale %>%
  dplyr::mutate(inglabo = as.numeric(inglabo), fex_c18 = as.numeric(fex_c18)) %>%
  dplyr::group_by(rama4d_r4, periodo) %>%
  summarise(
    sum_empleo            = sum(fex_c18) / 36,
    mean_ing              = mean(inglabo, w = (fex_c18 / 36), na.rm = TRUE),
    count_ing_missing     = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE), 0),
    per_miss              = (sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex           = (sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE) /
                               (sum(fex_c18, na.rm = TRUE) / 36)) * 100,
    .groups = "drop"
  )

base_wholesale_junta <- wholesale %>%
  dplyr::mutate(inglabo = as.numeric(inglabo), fex_c18 = as.numeric(fex_c18)) %>%
  dplyr::group_by(periodo) %>%
  summarise(
    sum_empleo            = sum(fex_c18) / 36,
    mean_ing              = mean(inglabo, w = (fex_c18 / 36), na.rm = TRUE),
    count_ing_missing     = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE), 0),
    per_miss              = (sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex           = (sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE) /
                               (sum(fex_c18, na.rm = TRUE) / 36)) * 100,
    .groups = "drop"
  )

# Retail sector ----

retail <- geih_ind %>%
  dplyr::filter(rama4d_r4 %in% c("4724", "4729")) %>%
  dplyr::mutate(
    trimestre = case_when(
      mes %in% c("01", "02", "03") ~ 1,
      mes %in% c("04", "05", "06") ~ 2,
      mes %in% c("07", "08", "09") ~ 3,
      TRUE ~ 4
    ),
    time    = as.yearqtr(paste(anio, trimestre), format = "%Y %q"),
    periodo = case_when(time <= "2023 Q3" ~ "Pre", TRUE ~ "Post")
  )

base_retail <- retail %>%
  dplyr::mutate(inglabo = as.numeric(inglabo), fex_c18 = as.numeric(fex_c18)) %>%
  dplyr::group_by(rama4d_r4, periodo) %>%
  summarise(
    sum_empleo            = sum(fex_c18) / 36,
    mean_ing              = mean(inglabo, w = (fex_c18 / 36), na.rm = TRUE),
    count_ing_missing     = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE), 0),
    per_miss              = (sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex           = (sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE) /
                               (sum(fex_c18, na.rm = TRUE) / 36)) * 100,
    .groups = "drop"
  )

base_retail_junta <- retail %>%
  dplyr::mutate(inglabo = as.numeric(inglabo), fex_c18 = as.numeric(fex_c18)) %>%
  dplyr::group_by(periodo) %>%
  summarise(
    sum_empleo            = sum(fex_c18) / 36,
    mean_ing              = mean(inglabo, w = (fex_c18 / 36), na.rm = TRUE),
    count_ing_missing     = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE), 0),
    per_miss              = (sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex           = (sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE) /
                               (sum(fex_c18, na.rm = TRUE) / 36)) * 100,
    .groups = "drop"
  )

# Mom and pop stores ----

cod_tenderos <- c("4729", "4724", "4755", "4711")

tenderos <- geih_ind %>%
  dplyr::filter(rama4d_r4 %in% cod_tenderos) %>%
  dplyr::mutate(
    p3069   = as.numeric(p3069),
    p7077   = as.character(p7077),
    tendero = case_when(
      p3069 <= 4 & p7077 %in% c("1", "2", "3", "7", "8") ~ 1,
      TRUE ~ 0
    )
  ) %>%
  dplyr::filter(tendero == 1) %>%
  dplyr::mutate(
    trimestre = case_when(
      mes %in% c("01", "02", "03") ~ 1,
      mes %in% c("04", "05", "06") ~ 2,
      mes %in% c("07", "08", "09") ~ 3,
      TRUE ~ 4
    ),
    time    = as.yearqtr(paste(anio, trimestre), format = "%Y %q"),
    periodo = case_when(time <= "2023 Q3" ~ "Pre", TRUE ~ "Post")
  )

base_tenderos <- tenderos %>%
  dplyr::mutate(inglabo = as.numeric(inglabo), fex_c18 = as.numeric(fex_c18)) %>%
  dplyr::group_by(rama4d_r4, periodo) %>%
  summarise(
    sum_empleo            = sum(fex_c18) / 36,
    mean_ing              = mean(inglabo, w = (fex_c18 / 36), na.rm = TRUE),
    count_ing_missing     = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE), 0),
    per_miss              = (sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex           = (sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE) /
                               (sum(fex_c18, na.rm = TRUE) / 36)) * 100,
    .groups = "drop"
  )

base_tenderos_junta <- tenderos %>%
  dplyr::mutate(inglabo = as.numeric(inglabo), fex_c18 = as.numeric(fex_c18)) %>%
  dplyr::group_by(periodo) %>%
  summarise(
    sum_empleo            = sum(fex_c18) / 36,
    mean_ing              = mean(inglabo, w = (fex_c18 / 36), na.rm = TRUE),
    count_ing_missing     = sum(is.na(inglabo)),
    count_ing_missing_fex = round(sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE), 0),
    per_miss              = (sum(is.na(inglabo)) / n()) * 100,
    per_mis_fex           = (sum(fex_c18[is.na(inglabo)] / 36, na.rm = TRUE) /
                               (sum(fex_c18, na.rm = TRUE) / 36)) * 100,
    .groups = "drop"
  )

## Unir bases ----

base_simil_junta <- base_simil_junta %>%
  dplyr::mutate(rama4d_r4 = "Other_food") %>%
  dplyr::select(rama4d_r4, periodo, sum_empleo, mean_ing, count_ing_missing,
                count_ing_missing_fex, per_miss, per_mis_fex)

base_trat_junta <- base_trat_junta %>%
  dplyr::mutate(rama4d_r4 = "Non_alcohol_beverage") %>%
  dplyr::select(rama4d_r4, periodo, sum_empleo, mean_ing, count_ing_missing,
                count_ing_missing_fex, per_miss, per_mis_fex)

base_wholesale_junta <- base_wholesale_junta %>%
  dplyr::mutate(rama4d_r4 = "Wholesale_trade") %>%
  dplyr::select(rama4d_r4, periodo, sum_empleo, mean_ing, count_ing_missing,
                count_ing_missing_fex, per_miss, per_mis_fex)

base_retail_junta <- base_retail_junta %>%
  dplyr::mutate(rama4d_r4 = "Retail_commerce") %>%
  dplyr::select(rama4d_r4, periodo, sum_empleo, mean_ing, count_ing_missing,
                count_ing_missing_fex, per_miss, per_mis_fex)

base_tenderos_junta <- base_tenderos_junta %>%
  dplyr::mutate(rama4d_r4 = "Mom_pop_stores") %>%
  dplyr::select(rama4d_r4, periodo, sum_empleo, mean_ing, count_ing_missing,
                count_ing_missing_fex, per_miss, per_mis_fex)

# Union de bases (sin tenderos en todo para evitar duplicados con retail)
todo <- base_trat_junta %>%
  bind_rows(
    base_trat,
    base_simil_junta,
    base_simil,
    base_wholesale_junta,
    base_wholesale,
    base_retail_junta,
    base_retail,
    base_tenderos_junta
    # base_tenderos NO va aquí — se usa aparte para sector_data_tenderos
  )

todo_wider <- todo %>%
  pivot_wider(
    names_from  = periodo,
    values_from = c(sum_empleo, mean_ing, count_ing_missing,
                    count_ing_missing_fex, per_miss, per_mis_fex),
    values_fn   = list(
      sum_empleo            = sum,
      mean_ing              = mean,
      count_ing_missing     = sum,
      count_ing_missing_fex = sum,
      per_miss              = mean,
      per_mis_fex           = mean
    )
  )

# sector_data de tenderos directo desde base_tenderos (conteos reales filtrados)
sector_data_tenderos <- base_tenderos %>%
  dplyr::select(rama4d_r4, periodo, sum_empleo, mean_ing) %>%
  pivot_wider(
    id_cols     = rama4d_r4,          # <-- clave: una fila por sector
    names_from  = periodo,
    values_from = c(sum_empleo, mean_ing),
    values_fn   = list(sum_empleo = sum, mean_ing = mean)
  )

### Salida LaTeX — tabla de missings ===========

# Tabla de missings usa todo_wider normal para A-D
# y base_tenderos para E (igual que sector_data_tenderos pero con missings)
sector_data_tenderos_miss <- base_tenderos %>%
  pivot_wider(
    names_from  = periodo,
    values_from = c(sum_empleo, mean_ing, count_ing_missing,
                    count_ing_missing_fex, per_miss, per_mis_fex),
    values_fn   = list(
      sum_empleo            = sum,
      mean_ing              = mean,
      count_ing_missing     = sum,
      count_ing_missing_fex = sum,
      per_miss              = mean,
      per_mis_fex           = mean
    )
  )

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
  "4724" = "Retail of non-alcoholic beverages",
  "4729" = "Retail of other food products",
  "4711" = "Retail: non-specialised food stores",
  "4755" = "Retail of household equipment"
)

format_thousands <- function(x) {
  format(round(as.numeric(x)), big.mark = "{,}", scientific = FALSE, trim = TRUE)
}

generate_line <- function(name, code, miss_pre, miss_post,
                          perc_pre, perc_post, is_total = FALSE) {
  miss_pre  <- as.numeric(miss_pre[[1]])
  miss_post <- as.numeric(miss_post[[1]])
  perc_pre  <- as.numeric(perc_pre[[1]])
  perc_post <- as.numeric(perc_post[[1]])
  
  if (is_total) {
    sprintf(
      "\\textit{Total (sector)} &  & \\textbf{%s} & \\textbf{%s} & \\textbf{%.1f} & \\textbf{%.1f} \\\\",
      format_thousands(miss_pre), format_thousands(miss_post),
      perc_pre, perc_post
    )
  } else {
    sprintf(
      "%-45s & %s & %s & %s & %.1f & %.1f \\\\",
      name, code,
      format_thousands(miss_pre), format_thousands(miss_post),
      perc_pre, perc_post
    )
  }
}

generate_latex_table <- function(data, data_tenderos_miss) {
  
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
  
  print_panel <- function(label, codes, total_label, src = data) {
    cat(glue("\\multicolumn{{6}}{{c}}{{\\textbf{{{label}}}}} \\\\\n"))
    cat("\\midrule\n")
    panel <- src %>% filter(rama4d_r4 %in% codes)
    for (i in seq_len(nrow(panel))) {
      cat(generate_line(
        sector_names[panel$rama4d_r4[i]], panel$rama4d_r4[i],
        panel$count_ing_missing_Pre[i],  panel$count_ing_missing_Post[i],
        panel$per_miss_Pre[i],           panel$per_miss_Post[i]
      ), "\n")
    }
    total <- src %>% filter(rama4d_r4 == total_label)
    cat("\\addlinespace\n")
    cat(generate_line("", "",
                      total$count_ing_missing_Pre,  total$count_ing_missing_Post,
                      total$per_miss_Pre,            total$per_miss_Post,
                      is_total = TRUE), "\n")
    cat("\\addlinespace\n")
    cat("\\midrule\n")
  }
  
  print_panel("Panel A: Non Alcoholic Beverages",
              c("1103","1104","8292"), "Non_alcohol_beverage")
  print_panel("Panel B: Other food",
              c("1011","1012","1040","1071","1089"), "Other_food")
  print_panel("Panel C: Wholesale trade",
              c("4631","4632"), "Wholesale_trade")
  print_panel("Panel D: Retail commerce",
              c("4724","4729"), "Retail_commerce")
  
  # Panel E usa data_tenderos_miss (conteos reales de tenderos)
  cat("\\multicolumn{6}{c}{\\textbf{Panel E: Mom and Pop Stores}} \\\\\n")
  cat("\\midrule\n")
  panel_e <- data_tenderos_miss %>% filter(rama4d_r4 %in% cod_tenderos)
  for (i in seq_len(nrow(panel_e))) {
    cat(generate_line(
      sector_names[panel_e$rama4d_r4[i]], panel_e$rama4d_r4[i],
      panel_e$count_ing_missing_Pre[i],  panel_e$count_ing_missing_Post[i],
      panel_e$per_miss_Pre[i],           panel_e$per_miss_Post[i]
    ), "\n")
  }
  total_e <- data %>% filter(rama4d_r4 == "Mom_pop_stores")
  cat("\\addlinespace\n")
  cat(generate_line("", "",
                    total_e$count_ing_missing_Pre,  total_e$count_ing_missing_Post,
                    total_e$per_miss_Pre,           total_e$per_miss_Post,
                    is_total = TRUE), "\n")
  
  cat("\\bottomrule\n")
  cat("\\end{tabular}\n")
  cat("\\end{adjustbox}\n")
  cat("\\begin{flushleft}\n")
  cat("\\footnotesize \\textit{Notes:} Missing and \\% Missing refer to the \\textbf{Income} variable. Mom and pop stores are defined as workers in retail food sectors (ISIC 4711, 4724, 4729, 4755) in establishments with 4 or fewer employees and self-employed or family labor. Source: GEIH 2022--2024.\n")
  cat("\\end{flushleft}\n")
  cat("\\end{table}\n")
}

sink(glue("{datos}/Segundo documento/Salidas/txt/missings_table.tex"))
generate_latex_table(todo_wider, sector_data_tenderos_miss)
sink()

## Tabla descriptiva individual ----

cod_trat   <- c("1103", "1104", "8292")
cod_sim    <- c("1011", "1012", "1040", "1071", "1089")
cod_whole  <- c("4632", "4631")
cod_retail <- c("4724", "4729")

geih_ind <- geih_ind %>%
  dplyr::mutate(
    p3069   = as.numeric(p3069),
    p7077   = as.character(p7077),
    tipo_experimento = case_when(
      rama4d_r4 %in% cod_trat   ~ "Non-alcoholic beverage",
      rama4d_r4 %in% cod_sim    ~ "Other food",
      rama4d_r4 %in% cod_whole  ~ "Wholesale trade",
      rama4d_r4 %in% cod_retail ~ "Retail commerce",
      rama4d_r4 %in% cod_tenderos &
        p3069 <= 4 &
        p7077 %in% c("1","2","3","7","8") ~ "Mom and pop stores",
      TRUE ~ "Other"
    ),
    trimestre = case_when(
      mes %in% c("01", "02", "03") ~ 1,
      mes %in% c("04", "05", "06") ~ 2,
      mes %in% c("07", "08", "09") ~ 3,
      TRUE ~ 4
    ),
    inglabo     = as.numeric(inglabo),
    horaspri_ci = as.numeric(horaspri_ci),
    informal_ci = as.numeric(informal_ci),
    fex_c18     = as.numeric(fex_c18),
    clase       = as.numeric(clase),
    niv_edu = case_when(
      p3042 == 3                                ~ "Primary",
      p3042 %in% c("4","5","6","7")             ~ "Secundary",
      p3042 %in% c("8","9","10","11","12","13") ~ "Tertiary",
      TRUE ~ NA_character_
    ),
    time    = as.yearqtr(paste(anio, trimestre), format = "%Y %q"),
    periodo = case_when(time <= "2023 Q3" ~ "Pre", TRUE ~ "Post")
  )

descriptiva_ind <- geih_ind %>%
  filter(tipo_experimento != "Other") %>%
  dplyr::group_by(tipo_experimento, periodo) %>%
  dplyr::summarise(
    Labor_income = mean(inglabo, w = (fex_c18 / 36), na.rm = TRUE),
    hour_worked  = mean(horastot_ci, w = (fex_c18 / 36), na.rm = TRUE),
    informality  = 100 * mean(informal_ci, w = (fex_c18 / 36), na.rm = TRUE),
    small_firm   = 100 * sum(ifelse(tamemp_ci == 1, fex_c18 / 36, 0), na.rm = TRUE) /
      sum(if_else(!is.na(tamemp_ci), fex_c18 / 36, 0)),
    medium_firm  = 100 * sum(ifelse(tamemp_ci == 2, fex_c18 / 36, 0), na.rm = TRUE) /
      sum(if_else(!is.na(tamemp_ci), fex_c18 / 36, 0)),
    large_firm   = 100 * sum(ifelse(tamemp_ci == 3, fex_c18 / 36, 0), na.rm = TRUE) /
      sum(if_else(!is.na(tamemp_ci), fex_c18 / 36, 0)),
    urban        = 100 * sum(ifelse(clase == 1, fex_c18 / 36, 0), na.rm = TRUE) /
      sum(if_else(!is.na(clase), fex_c18 / 36, 0)),
    rural        = 100 * sum(ifelse(clase == 2, fex_c18 / 36, 0), na.rm = TRUE) /
      sum(if_else(!is.na(clase), fex_c18 / 36, 0)),
    female       = 100 * sum(ifelse(sexo_ci == 2, fex_c18 / 36, 0), na.rm = TRUE) /
      sum(if_else(!is.na(sexo_ci), fex_c18 / 36, 0)),
    male         = 100 * sum(ifelse(sexo_ci == 1, fex_c18 / 36, 0), na.rm = TRUE) /
      sum(if_else(!is.na(sexo_ci), fex_c18 / 36, 0)),
    primary      = 100 * sum(ifelse(niv_edu == "Primary",   fex_c18 / 36, 0), na.rm = TRUE) /
      sum(if_else(!is.na(niv_edu), fex_c18 / 36, 0)),
    secundary    = 100 * sum(ifelse(niv_edu == "Secundary", fex_c18 / 36, 0), na.rm = TRUE) /
      sum(if_else(!is.na(niv_edu), fex_c18 / 36, 0)),
    tertiary     = 100 * sum(ifelse(niv_edu == "Tertiary",  fex_c18 / 36, 0), na.rm = TRUE) /
      sum(if_else(!is.na(niv_edu), fex_c18 / 36, 0)),
    Total        = sum(fex_c18) / 36,
    .groups = "drop"
  )

descriptiva_ind_long <- descriptiva_ind %>%
  pivot_longer(
    cols      = c(Labor_income, hour_worked, informality, small_firm, medium_firm,
                  large_firm, urban, rural, female, male, primary, secundary,
                  tertiary, Total),
    names_to  = "variable",
    values_to = "valor"
  ) %>%
  pivot_wider(
    names_from  = c(tipo_experimento, periodo),
    values_from = valor,
    names_glue  = "mean_{tipo_experimento}_{periodo}"
  )

## Excel ----

libro_excel <- createWorkbook()
addWorksheet(libro_excel, sheetName = "tabla_sector")
writeData(libro_excel, sheet = "tabla_sector", todo_wider)
addWorksheet(libro_excel, sheetName = "tabla_individual")
writeData(libro_excel, sheet = "tabla_individual", descriptiva_ind_long)

openxlsx::saveWorkbook(
  libro_excel,
  glue("{datos}/Segundo documento/Salidas/xlsx/tabla_descriptiva.xlsx"),
  overwrite = TRUE
)

####################### GENERACIÓN DE LATEX PANEL ############################

format_number <- function(x, decimals = 0) {
  if (is.na(x)) return("-")
  if (decimals == 0) {
    format(round(x), big.mark = "{,}", scientific = FALSE, trim = TRUE)
  } else {
    format(round(x, decimals), big.mark = "{,}", scientific = FALSE,
           trim = TRUE, nsmall = decimals)
  }
}

var_order <- c("Labor_income", "hour_worked", "informality",
               "small_firm", "medium_firm", "large_firm",
               "urban", "rural", "female", "male",
               "primary", "secundary", "tertiary")

var_labels <- c(
  "Labor_income" = "Labor income",
  "hour_worked"  = "Hours worked",
  "informality"  = "Informality",
  "small_firm"   = "Small firm",
  "medium_firm"  = "Medium firm",
  "large_firm"   = "Large firm",
  "urban"        = "Urban",
  "rural"        = "Rural",
  "female"       = "Female",
  "male"         = "Male",
  "primary"      = "Primary",
  "secundary"    = "Secondary",
  "tertiary"     = "Tertiary"
)

sectores_panel <- list(
  A = list(
    name     = "Non-Alcoholic Beverages Production",
    group    = "Non_alcohol_beverage",
    sectores = tribble(
      ~code,  ~name,
      "1103", "Production of malt beverages",
      "1104", "Production of non-alcoholic beverages",
      "8292", "Packaging and bottling"
    )
  ),
  B = list(
    name     = "Other Food Production",
    group    = "Other_food",
    sectores = tribble(
      ~code,  ~name,
      "1011", "Meat processing",
      "1012", "Fish processing",
      "1040", "Dairy products",
      "1071", "Sugar refining",
      "1089", "Manufacture of other food products"
    )
  ),
  C = list(
    name     = "Wholesale Trade",
    group    = "Wholesale_trade",
    sectores = tribble(
      ~code,  ~name,
      "4632", "Wholesale of tobacco and beverages",
      "4631", "Wholesale of other food products"
    )
  ),
  D = list(
    name     = "Retail Trade",
    group    = "Retail_commerce",
    sectores = tribble(
      ~code,  ~name,
      "4724", "Retail of tobacco and beverages",
      "4729", "Retail of other food products"
    )
  ),
  E = list(
    name     = "Mom and Pop Stores",
    group    = "Mom_pop_stores",
    sectores = tribble(
      ~code,  ~name,
      "4711", "Retail: non-specialised food stores",
      "4724", "Retail of non-alcoholic beverages",
      "4729", "Retail of other food products",
      "4755", "Retail of household equipment"
    )
  )
)

ind_data <- descriptiva_ind_long %>%
  dplyr::select(variable, starts_with("mean_")) %>%
  pivot_longer(
    cols      = starts_with("mean_"),
    names_to  = "group_period",
    values_to = "value"
  ) %>%
  dplyr::mutate(
    group = case_when(
      str_detect(group_period, "Non-alcoholic beverage") ~ "Non_alcohol_beverage",
      str_detect(group_period, "Other food")             ~ "Other_food",
      str_detect(group_period, "Wholesale trade")        ~ "Wholesale_trade",
      str_detect(group_period, "Retail commerce")        ~ "Retail_commerce",
      str_detect(group_period, "Mom and pop stores")     ~ "Mom_pop_stores",
      TRUE ~ NA_character_
    ),
    period   = if_else(str_detect(group_period, "_Post$"), "Post", "Pre"),
    variable = factor(variable, levels = var_order)
  ) %>%
  dplyr::select(variable, group, period, value) %>%
  arrange(variable, group, period)

# sector_data general (paneles A-D)
sector_data <- todo_wider %>%
  dplyr::select(rama4d_r4, sum_empleo_Pre, sum_empleo_Post,
                mean_ing_Pre, mean_ing_Post) %>%
  dplyr::filter(!rama4d_r4 %in% c("Non_alcohol_beverage", "Other_food",
                                  "Wholesale_trade", "Retail_commerce",
                                  "Mom_pop_stores"))

# sector_data exclusivo tenderos (Panel E) — conteos reales ya filtrados
sector_data_tenderos <- base_tenderos %>%
  pivot_wider(
    names_from  = periodo,
    values_from = c(sum_empleo, mean_ing),
    values_fn   = list(sum_empleo = sum, mean_ing = mean)
  )

generate_row <- function(var_name, pre_val, post_val,
                         sector_name = NULL, sector_code = NULL,
                         count_pre = NULL, count_post = NULL,
                         mean_pre = NULL, mean_post = NULL) {
  
  if (is.na(var_name) || var_name == "") {
    var_label <- ""; pre_formatted <- ""; post_formatted <- ""
  } else {
    var_label <- var_labels[var_name]
    decimals  <- if (var_name == "Labor_income") 0 else 1
    pre_formatted  <- format_number(pre_val,  decimals)
    post_formatted <- format_number(post_val, decimals)
  }
  
  if (!is.null(sector_name)) {
    sector_cols <- glue(
      "{sector_name} & {sector_code} & {format_number(count_pre, 0)} & {format_number(count_post, 0)} & {format_number(mean_pre, 0)} & {format_number(mean_post, 0)}"
    )
  } else {
    sector_cols <- " & - & - & - & - & -"
  }
  
  as.character(glue("{var_label} & {pre_formatted} & {post_formatted} & {sector_cols} \\\\"))
}

generate_panel <- function(panel_info, panel_letter, sect_data = sector_data) {
  
  group_name <- panel_info$group
  
  ind_subset <- ind_data %>%
    dplyr::filter(group == group_name) %>%
    tidyr::pivot_wider(names_from = period, values_from = value,
                       names_prefix = "period_") %>%
    dplyr::rename(Pre = period_Pre, Post = period_Post)
  
  sector_codes  <- panel_info$sectores$code
  sector_subset <- sect_data %>%
    dplyr::filter(rama4d_r4 %in% sector_codes) %>%
    dplyr::left_join(panel_info$sectores, by = c("rama4d_r4" = "code")) %>%
    dplyr::arrange(match(rama4d_r4, sector_codes))
  
  rows <- c(
    "\\midrule",
    glue("\\multicolumn{{9}}{{c}}{{\\textbf{{Panel {panel_letter}: {panel_info$name}}}}} \\\\"),
    "\\midrule"
  )
  
  n_vars    <- nrow(ind_subset)
  n_sectors <- nrow(sector_subset)
  
  for (i in seq_len(max(n_vars, n_sectors))) {
    if (i <= n_vars) {
      var_row  <- ind_subset[i, ]
      var_name <- as.character(var_row$variable)
      pre_val  <- var_row$Pre
      post_val <- var_row$Post
    } else {
      var_name <- ""; pre_val <- NA; post_val <- NA
    }
    
    if (i <= n_sectors) {
      sr          <- sector_subset[i, ]
      sector_name <- sr$name
      sector_code <- sr$rama4d_r4
      count_pre   <- sr$sum_empleo_Pre
      count_post  <- sr$sum_empleo_Post
      mean_pre    <- sr$mean_ing_Pre
      mean_post   <- sr$mean_ing_Post
    } else {
      sector_name <- NULL; sector_code <- NULL
      count_pre   <- NULL; count_post  <- NULL
      mean_pre    <- NULL; mean_post   <- NULL
    }
    
    rows <- c(rows, generate_row(var_name, pre_val, post_val,
                                 sector_name, sector_code,
                                 count_pre, count_post, mean_pre, mean_post))
  }
  
  # Total desde todo_wider (grupos agregados)
  total_group <- todo_wider %>% dplyr::filter(rama4d_r4 == group_name)
  
  if (nrow(total_group) > 0) {
    total_pre  <- total_group$sum_empleo_Pre
    total_post <- total_group$sum_empleo_Post
  } else {
    total_pre  <- sum(sector_subset$sum_empleo_Pre,  na.rm = TRUE)
    total_post <- sum(sector_subset$sum_empleo_Post, na.rm = TRUE)
  }
  
  rows <- c(rows, "\\midrule",
            glue("\\textit{{Total (N)}} & {format_number(total_pre, 0)} & {format_number(total_post, 0)} & \\textit{{Total (sector)}} & - & {format_number(total_pre, 0)} & {format_number(total_post, 0)} & - & - \\\\"))
  
  if (panel_letter != "E") rows <- c(rows, "\\addlinespace")
  
  return(rows)
}

header <- c(
  "\\begin{table}[H]",
  "\\caption{Descriptive Statistics by Individual and Sector Characteristics} \\label{tab:desc_stats}",
  "\\centering",
  "\\begin{adjustbox}{max width=\\textwidth}",
  "\\begin{tabular}{l r r | l r rr rr}",
  "\\toprule",
  "\\multicolumn{3}{c}{\\textbf{Individual Level}} & \\multicolumn{6}{c}{\\textbf{Sector Level}} \\\\",
  "\\cmidrule(lr){1-3}\\cmidrule(lr){4-9}",
  "\\textbf{Variable}",
  "  & \\makecell{\\textbf{Mean Pre}\\\\\\textbf{(1)}}",
  "  & \\makecell{\\textbf{Mean Post}\\\\\\textbf{(2)}}",
  "  & \\textbf{Sector}",
  "  & \\textbf{Code}",
  "  & \\makecell{\\textbf{Count Pre}\\\\\\textbf{(3)}}",
  "  & \\makecell{\\textbf{Count Post}\\\\\\textbf{(4)}}",
  "  & \\makecell{\\textbf{Mean Pre}\\\\\\textbf{(5)}}",
  "  & \\makecell{\\textbf{Mean Post}\\\\\\textbf{(6)}} \\\\"
)

panel_a <- generate_panel(sectores_panel$A, "A")
panel_b <- generate_panel(sectores_panel$B, "B")
panel_c <- generate_panel(sectores_panel$C, "C")
panel_d <- generate_panel(sectores_panel$D, "D")
panel_e <- generate_panel(sectores_panel$E, "E",
                          sect_data = sector_data_tenderos)  # conteos reales

footer <- c(
  "\\bottomrule",
  "\\end{tabular}",
  "\\end{adjustbox}",
  "\\begin{flushleft}",
  "\\footnotesize \\textit{Notes: } Individual-level statistics (columns 1--2) report pre- and post-reform means for labor outcomes and worker characteristics. Sector-level statistics (columns 3--6) report total employment and average income at the ISIC 4-digit level. All statistics are calculated using sampling weights divided by 36 to obtain monthly averages, as the dataset pools 36 months of nationally representative survey data (2022--2024). Mom and pop stores (Panel E) are defined as workers in retail food sectors (ISIC 4711, 4724, 4729, 4755) in establishments with 4 or fewer employees and self-employed or family labor. \\newline",
  "*** $p<0.01$, ** $p<0.05$, * $p<0.1$. \\newline \\textit{Source: } Authors' calculations based on GEIH 2022--2024.",
  "\\end{flushleft}",
  "\\end{table}"
)

full_table <- c(header, panel_a, panel_b, panel_c, panel_d, panel_e, footer)

writeLines(full_table,
           glue("{datos}/Segundo documento/Salidas/txt/descriptive_table_tenderos.tex"))

cat(full_table, sep = "\n")