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

## Cargar los datos de sintético y sdid ----

nombres <- list.files(path = glue("{datos}/Segundo documento/Salidas/xlsx"), pattern = "pesos_sectores*")

ruta_archivos <- glue("{datos}/Segundo documento/Salidas/xlsx")

pesos_sectores <- map_dfr(nombres, function(archivo) {
  read_excel(file.path(ruta_archivos, archivo)) %>%
    mutate(
      metodo = ifelse(str_detect(archivo, "synthdid"), "SDiD", "SC"),
      tratamiento = case_when(
        str_detect(archivo, "nba") ~ "Non alcoholic beverage",
        str_detect(archivo, "_of\\.") ~ "Other food",
        str_detect(archivo, "c_mayor") ~ "Wholesale trade",
        str_detect(archivo, "c_menor") ~ "Retail sector"
      ),
      variable = ifelse(str_detect(archivo, "ing"), "Income", "Employment")
    )
})

pesos_sectores_filtrado <- bind_rows(
  pesos_sectores %>% filter(metodo == "SC"),
  pesos_sectores %>% 
    filter(metodo == "SDiD") %>%
    group_by(tratamiento, variable) %>%
    slice_max(order_by = peso, n = 10) %>%
    ungroup()
  )

sector_names_en <- c(
  "1103" = "Malt beverage production",
  "1104" = "Non-alcoholic beverage production",
  "8292" = "Packaging, bottling",
  "1011" = "Meat processing",
  "1012" = "Fish processing",
  "1040" = "Dairy production",
  "1071" = "Sugar refining",
  "1089" = "Other food manufacturing",
  "4632" = "Wholesale beverages, tobacco",
  "4631" = "Wholesale food",
  "4724" = "Retail beverages, tobacco",
  "4729" = "Retail other food",
  "8412" = "Public admin executive",
  "4111" = "Residential construction",
  "8530" = "Combined education",
  "2394" = "Cement, lime, plaster",
  "5912" = "Film, video post-production",
  "8211" = "Office admin services",
  "9003" = "Theatrical creation",
  "3822" = "Hazardous waste treatment",
  "2813" = "Pump, compressor manufacturing",
  "6612" = "Brokerage activities",
  "5920" = "Sound recording, music",
  "3700" = "Wastewater treatment",
  "2732" = "Wiring devices",
  "6494" = "Fund distribution",
  "0520" = "Lignite mining",
  "6521" = "Social health insurance",
  "0990" = "Mining support",
  "4921" = "Passenger transport",
  "2816" = "Lifting equipment",
  "1620" = "Wood veneer",
  "6615" = "Foreign exchange",
  "9006" = "Theatrical activities",
  "0729" = "Other metal ore mining",
  "0114" = "Tobacco growing",
  "8421" = "Justice, judicial",
  "2651" = "Measuring instruments",
  "1200" = "Tobacco products",
  "0119" = "Other annual crops",
  "0164" = "Seed processing",
  "2432" = "Steel tube manufacturing",
  "0130" = "Fruit, vegetable cultivation",
  "9004" = "Arts facilities",
  "1921" = "Refined petroleum",
  "5820" = "Software publishing",
  "1922" = "Fuel blending",
  "2630" = "Communications equipment",
  "6613" = "Currency exchange",
  "2212" = "Tire retreading",
  "2620" = "Computers, electronics",
  "5121" = "Film, video distribution",
  "4753" = "Retail textiles",
  "2610" = "Electronic components",
  "6312" = "Web portals",
  "7912" = "Tour operators",
  "2030" = "Chemical products",
  "2814" = "Industrial taps, valves",
  "1399" = "Other textiles",
  "6493" = "Factoring",
  "8522" = "Technical, vocational education",
  "1052" = "Starch products",
  "6399" = "Other information services",
  "8110" = "Facilities support",
  "4662" = "Wholesale machine tools",
  "3320" = "Machinery installation",
  "0163" = "Post-harvest",
  "2640" = "Consumer electronics",
  "6431" = "Trusts, funds",
  "0820" = "Forestry support",
  "2720" = "Batteries, accumulators",
  "9008" = "Independent artists",
  "8560" = "Educational support",
  "2021" = "Pesticides",
  "1083" = "Macaroni, noodles",
  "5310" = "Postal services",
  "5819" = "Other publishing",
  "4311" = "Demolition",
  "8523" = "Cultural education",
  "7721" = "Recreational equipment rental",
  "0321" = "Marine aquaculture",
  "3012" = "Recreational watercraft",
  "1630" = "Wood processing",
  "0000" = "Unspecified",
  "6512" = "Non-life insurance",
  "2391" = "Abrasive products",
  "3092" = "Bicycle manufacturing",
  "1420" = "Leather goods",
  "2399" = "Other non-metallic products",
  "2824" = "Mining, construction machinery",
  "1511" = "Leather tanning",
  "7830" = "Temporary employment",
  "5122" = "Film, video projection",
  "3011" = "Ship building",
  "2670" = "Optical instruments",
  "9102" = "Museums, historical sites",
  "0170" = "Hunting, trapping",
  "1640" = "Wood products",
  "3230" = "Sports goods",
  "6411" = "Central banking",
  "9412" = "Business associations",
  "5512" = "Other accommodation",
  "2822" = "Metal forming machinery",
  "6614" = "Insurance brokerage",
  "4742" = "Retail telecom equipment",
  "6421" = "Commercial banking",
  "1910" = "Coke oven products",
  "4669" = "Wholesale other machinery",
  "4610" = "Commission wholesale",
  "2731" = "Fiber optic cables",
  "4312" = "Site preparation",
  "2431" = "Cold drawing steel",
  "2211" = "Rubber tires, tubes",
  "2825" = "Non-domestic cooling",
  "2013" = "Plastics, rubber",
  "8790" = "Residential care",
  "7220" = "R,D social sciences",
  "2740" = "Electric lighting",
  "5914" = "Motion picture projection",
  "2029" = "Other chemical products"
)

# Preparar datos
pesos_unique <- pesos_sectores_filtrado %>%
  group_by(metodo, tratamiento, variable, sector) %>%
  summarise(peso = mean(peso, na.rm = TRUE), .groups = "drop")

pesos_wider <- pesos_unique %>%
  mutate(
    var_corta = case_when(
      variable %in% c("Income", "Ingreso") ~ "Inc.",
      variable %in% c("Employment", "Empleo") ~ "Emp.",
      TRUE ~ variable
    ),
    sector = as.character(sector)
  ) %>%
  unite("trat_var", tratamiento, var_corta, sep = "_") %>%
  dplyr::select(sector, peso, metodo, trat_var) %>%
  pivot_wider(
    names_from = trat_var,
    values_from = peso,
    values_fill = NA
  )

format_peso <- function(x) {
  if (is.na(x)) return("--")
  sprintf("%.3f", x)
}

# TABLA 1: Non-Alcoholic Beverages y Other Food (filtrada correctamente)
generate_table1 <- function(data_sc, data_sdid) {
  
  # Filtrar: MANTENER solo si AL MENOS UNA columna tiene valor (no todas son NA)
  data_sc_filtered <- data_sc %>%
    filter(!(is.na(`Non alcoholic beverage_Inc.`) & 
               is.na(`Non alcoholic beverage_Emp.`) & 
               is.na(`Other food_Inc.`) & 
               is.na(`Other food_Emp.`)))
  
  data_sdid_filtered <- data_sdid %>%
    filter(!(is.na(`Non alcoholic beverage_Inc.`) & 
               is.na(`Non alcoholic beverage_Emp.`) & 
               is.na(`Other food_Inc.`) & 
               is.na(`Other food_Emp.`)))
  
  cat("\\begin{longtable}{@{}p{0.6cm}p{5.5cm}cccc@{}}\n")
  cat("\\caption{Sector Weights in Synthetic Control Groups (Production sector)} \\label{tab:synthetic_weights_prod} \\\\\n")
  cat("\\toprule\n")
  cat("\\multicolumn{2}{c}{\\textbf{Sector}} & ")
  cat("\\multicolumn{2}{c}{\\textbf{Non-Alcoholic Bev.}} & ")
  cat("\\multicolumn{2}{c}{\\textbf{Other Food}} \\\\\n")
  cat("\\cmidrule(lr){3-4} \\cmidrule(lr){5-6}\n")
  cat("\\textbf{Code} & \\textbf{Description} & Inc. & Emp. & Inc. & Emp. \\\\\n")
  cat("\\midrule\n")
  cat("\\endfirsthead\n")
  
  # Encabezado para páginas siguientes
  cat("\\multicolumn{6}{c}{\\tablename\\ \\thetable\\ -- Continued from previous page} \\\\\n")
  cat("\\toprule\n")
  cat("\\multicolumn{2}{c}{\\textbf{Sector}} & ")
  cat("\\multicolumn{2}{c}{\\textbf{Non-Alcoholic Bev.}} & ")
  cat("\\multicolumn{2}{c}{\\textbf{Other Food}} \\\\\n")
  cat("\\cmidrule(lr){3-4} \\cmidrule(lr){5-6}\n")
  cat("\\textbf{Code} & \\textbf{Description} & Inc. & Emp. & Inc. & Emp. \\\\\n")
  cat("\\midrule\n")
  cat("\\endhead\n")
  
  # Pie de página para páginas intermedias
  cat("\\midrule\n")
  cat("\\multicolumn{6}{r}{Continued on next page} \\\\\n")
  cat("\\endfoot\n")
  
  # Pie de página final
  cat("\\bottomrule\n")
  cat("\\multicolumn{6}{l}{\\scriptsize \\textbf{Notes:} \\textsuperscript{a}For SDiD, only top 10 weighted sectors shown.} \\\\\n")
  cat("\\multicolumn{6}{l}{\\scriptsize Inc. = Income; Emp. = Employment. ``--'' = sector not selected.} \\\\\n")
  cat("\\multicolumn{6}{l}{\\scriptsize \\textbf{Source:} GEIH 2022-2024. CIIU Rev. 4 A.C. 2022.} \\\\\n")
  cat("\\endlastfoot\n")
  
  # Panel A: SC
  if (nrow(data_sc_filtered) > 0) {
    cat("\\multicolumn{6}{l}{\\textit{Panel A: Synthetic Control}} \\\\\n")
    cat("\\midrule\n")
    
    for (i in 1:nrow(data_sc_filtered)) {
      row <- data_sc_filtered[i, ]
      sector_name <- sector_names_en[row$sector]
      if (is.na(sector_name)) sector_name <- row$sector
      
      cat(sprintf("%s & %s & %s & %s & %s & %s \\\\\n",
                  row$sector, sector_name,
                  format_peso(row$`Non alcoholic beverage_Inc.`),
                  format_peso(row$`Non alcoholic beverage_Emp.`),
                  format_peso(row$`Other food_Inc.`),
                  format_peso(row$`Other food_Emp.`)))
    }
    cat("\\midrule\n")
  }
  
  # Panel B: SDiD
  if (nrow(data_sdid_filtered) > 0) {
    cat("\\multicolumn{6}{l}{\\textit{Panel B: Synthetic Difference-in-Differences}\\textsuperscript{a}} \\\\\n")
    cat("\\midrule\n")
    
    for (i in 1:nrow(data_sdid_filtered)) {
      row <- data_sdid_filtered[i, ]
      sector_name <- sector_names_en[row$sector]
      if (is.na(sector_name)) sector_name <- row$sector
      
      cat(sprintf("%s & %s & %s & %s & %s & %s \\\\\n",
                  row$sector, sector_name,
                  format_peso(row$`Non alcoholic beverage_Inc.`),
                  format_peso(row$`Non alcoholic beverage_Emp.`),
                  format_peso(row$`Other food_Inc.`),
                  format_peso(row$`Other food_Emp.`)))
    }
  }
  
  cat("\\end{longtable}\n")
}

# TABLA 2: Wholesale Trade y Retail Sector (filtrada correctamente)
generate_table2 <- function(data_sc, data_sdid) {
  
  # Filtrar: MANTENER solo si AL MENOS UNA columna tiene valor (no todas son NA)
  data_sc_filtered <- data_sc %>%
    filter(!(is.na(`Wholesale trade_Inc.`) & 
               is.na(`Wholesale trade_Emp.`) & 
               is.na(`Retail sector_Inc.`) & 
               is.na(`Retail sector_Emp.`)))
  
  data_sdid_filtered <- data_sdid %>%
    filter(!(is.na(`Wholesale trade_Inc.`) & 
               is.na(`Wholesale trade_Emp.`) & 
               is.na(`Retail sector_Inc.`) & 
               is.na(`Retail sector_Emp.`)))
  
  cat("\\begin{longtable}{@{}p{0.6cm}p{5.5cm}cccc@{}}\n")
  cat("\\caption{Sector Weights in Synthetic Control Groups (Commerce sector)} \\label{tab:synthetic_weights_commer} \\\\\n")
  cat("\\toprule\n")
  cat("\\multicolumn{2}{c}{\\textbf{Sector}} & ")
  cat("\\multicolumn{2}{c}{\\textbf{Wholesale Trade}} & ")
  cat("\\multicolumn{2}{c}{\\textbf{Retail Sector}} \\\\\n")
  cat("\\cmidrule(lr){3-4} \\cmidrule(lr){5-6}\n")
  cat("\\textbf{Code} & \\textbf{Description} & Inc. & Emp. & Inc. & Emp. \\\\\n")
  cat("\\midrule\n")
  cat("\\endfirsthead\n")
  
  # Encabezado para páginas siguientes
  cat("\\multicolumn{6}{c}{\\tablename\\ \\thetable\\ -- Continued from previous page} \\\\\n")
  cat("\\toprule\n")
  cat("\\multicolumn{2}{c}{\\textbf{Sector}} & ")
  cat("\\multicolumn{2}{c}{\\textbf{Wholesale Trade}} & ")
  cat("\\multicolumn{2}{c}{\\textbf{Retail Sector}} \\\\\n")
  cat("\\cmidrule(lr){3-4} \\cmidrule(lr){5-6}\n")
  cat("\\textbf{Code} & \\textbf{Description} & Inc. & Emp. & Inc. & Emp. \\\\\n")
  cat("\\midrule\n")
  cat("\\endhead\n")
  
  # Pie de página para páginas intermedias
  cat("\\midrule\n")
  cat("\\multicolumn{6}{r}{Continued on next page} \\\\\n")
  cat("\\endfoot\n")
  
  # Pie de página final
  cat("\\bottomrule\n")
  cat("\\multicolumn{6}{l}{\\scriptsize \\textbf{Notes:} \\textsuperscript{a}For SDiD, only top 10 weighted sectors shown.} \\\\\n")
  cat("\\multicolumn{6}{l}{\\scriptsize Inc. = Income; Emp. = Employment. ``--'' = sector not selected.} \\\\\n")
  cat("\\multicolumn{6}{l}{\\scriptsize \\textbf{Source:} GEIH 2022-2024. CIIU Rev. 4 A.C. 2022.} \\\\\n")
  cat("\\endlastfoot\n")
  
  # Panel A: SC
  if (nrow(data_sc_filtered) > 0) {
    cat("\\multicolumn{6}{l}{\\textit{Panel A: Synthetic Control}} \\\\\n")
    cat("\\midrule\n")
    
    for (i in 1:nrow(data_sc_filtered)) {
      row <- data_sc_filtered[i, ]
      sector_name <- sector_names_en[row$sector]
      if (is.na(sector_name)) sector_name <- row$sector
      
      cat(sprintf("%s & %s & %s & %s & %s & %s \\\\\n",
                  row$sector, sector_name,
                  format_peso(row$`Wholesale trade_Inc.`),
                  format_peso(row$`Wholesale trade_Emp.`),
                  format_peso(row$`Retail sector_Inc.`),
                  format_peso(row$`Retail sector_Emp.`)))
    }
    cat("\\midrule\n")
  }
  
  # Panel B: SDiD
  if (nrow(data_sdid_filtered) > 0) {
    cat("\\multicolumn{6}{l}{\\textit{Panel B: Synthetic Difference-in-Differences}\\textsuperscript{a}} \\\\\n")
    cat("\\midrule\n")
    
    for (i in 1:nrow(data_sdid_filtered)) {
      row <- data_sdid_filtered[i, ]
      sector_name <- sector_names_en[row$sector]
      if (is.na(sector_name)) sector_name <- row$sector
      
      cat(sprintf("%s & %s & %s & %s & %s & %s \\\\\n",
                  row$sector, sector_name,
                  format_peso(row$`Wholesale trade_Inc.`),
                  format_peso(row$`Wholesale trade_Emp.`),
                  format_peso(row$`Retail sector_Inc.`),
                  format_peso(row$`Retail sector_Emp.`)))
    }
  }
  
  cat("\\end{longtable}\n")
}

# Separar datos
pesos_sc <- pesos_wider %>% filter(metodo == "SC")
pesos_sdid <- pesos_wider %>% filter(metodo == "SDiD")

# Generar ambas tablas
sink(file.path(datos, "Segundo documento", "Salidas", "txt", "weights_table_production.tex"))
generate_table1(pesos_sc, pesos_sdid)
sink()

sink(file.path(datos, "Segundo documento", "Salidas", "txt", "weights_table_commerce.tex"))
generate_table2(pesos_sc, pesos_sdid)
sink()