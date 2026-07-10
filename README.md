# Labour Market Effects of Food Taxes and Front-of-Package Labelling in Colombia

This repository contains the R code for the empirical analysis in:

> Rodríguez-Lesmes, P.A., Sáenz Amaguaya, M.A., Gómez, L.F., Mora Plazas, M., Maldonado, N., **Rico Avendaño, J.N.**, & Taillie, L.S. (2026). *Wages and Employment Changes Associated with the Introduction of Food Taxes and Front-of-Package Labelling in Colombia*. Universidad del Rosario. https://doi.org/10.48713/10336_47071

## Overview

Colombia's Law 2120 of 2021 introduced front-of-package warning labels and excise taxes on ultra-processed foods and sugar-sweetened beverages, taking effect in 2023. This paper evaluates the causal effect of these policies on wages and employment in the affected food manufacturing sectors, using a combination of synthetic difference-in-differences (Synthetic DiD), classical difference-in-differences (DiD), and event study designs.

The analysis draws on two main data sources:
- **GEIH** (*Gran Encuesta Integrada de Hogares*): Colombia's national household survey, used to estimate effects on individual wages, hours worked, and labour informality
- **EAM** (*Encuesta Anual Manufacturera*): Annual manufacturing survey, used to estimate effects on firm-level employment and revenues in the food industry

---

## Identification Strategy

The key identification challenge is that the policy applied nationally, leaving no clean geographic control group. We address this using:

- **Synthetic DiD** (`synthdid` package): Constructs a data-driven synthetic control group by weighting untreated economic sectors to match pre-treatment trends in treated sectors. This is the paper's main specification.
- **Event studies**: Test pre-trend parallel assumptions and trace the dynamic path of treatment effects quarter by quarter.
- **Heterogeneous effects**: Estimates are disaggregated by economic sector, gender, informality status, and hours worked to assess distributional consequences of the policy.

Treatment is defined at the economic sector level (CIIU classification), comparing food and beverage manufacturing sectors directly affected by the tax against non-food manufacturing sectors as the control group.

---

## Repository Structure

```
/
├── 0_Tabla_descriptiva_datos.R              # Descriptive statistics — full sample
├── 0_1__Tabla_descriptiva_con_tenderos.R    # Descriptive statistics — including small retailers
│
├── 1__Sintético_general.R                   # Main Synthetic DiD — all outcomes
├── 1_1_Sintetico_nab.R                      # Synthetic DiD — non-alcoholic beverages
├── 1_2_Sintetico_of.R                       # Synthetic DiD — other foods
├── 1_3_Sintetico_c_mayor.R                  # Synthetic DiD — large retail
├── 1_4_Sintetico_c_menor.R                  # Synthetic DiD — small retail
├── 1_5_Notas_tablas_synth.R                 # Output tables for synthetic results
├── 1_6__Sintético_tenderos.R                # Synthetic DiD — small retailers (tenderos)
├── 1_6_1__Sintético_tenderos_solo_sintético_gráfico.R  # Visualisation — tenderos synthetic path
├── 1_7__Sintético_solo_sinth_DiD.R          # Synthetic DiD only (no classical DiD)
├── 1_8_Synth_todas_los_datos_todas_categorías_generales.R  # Synthetic DiD — all categories
├── 1_9__Modelo_sintético_por_grupo_económicos.R            # Synthetic DiD — by economic group
│
├── 2__Gráficas_efectos_heterogéneos.R       # Visualisations — heterogeneous effects
├── 3__Anexo_peso_sintético.R                # Appendix — synthetic control weights
├── 4__Gráficas_event_study.R                # Visualisations — event study plots
│
├── 5__Efectos_heterogeneos_synthdid.R       # Heterogeneous effects — Synthetic DiD
├── 5_1__Efectos_heterogeneos_horas_trabajadas.R   # Heterogeneous effects — hours worked
├── 5_1__Efectos_heterogeneos_informalidad.R       # Heterogeneous effects — informality
│
├── 6__Gráfica_event_study_SynthDiD.R        # Event study plot — Synthetic DiD
├── 7__Tabla_de_mecanismos_de_ajustes_SDiD.R # Adjustment mechanisms table
│
├── A__DiD_EAM.R                             # Classical DiD — manufacturing survey (EAM)
├── A__cambio_precios_Euromonitos.R          # Price changes — Euromonitor data
├── A__Insumos_recaudo.R                     # Tax revenue inputs
├── synthdid_armar_graficas_normales.R       # Helper — Synthetic DiD standard plots
│
└── 8__Correr_scripts.R                      # Master script — sequential execution
```

---

## Key Packages

| Package | Purpose |
|---|---|
| `synthdid` | Synthetic difference-in-differences estimation |
| `fixest` | High-dimensional fixed effects and event study regressions |
| `tidyverse` | Data wrangling and visualisation |
| `haven` | Reading Stata (.dta) files |
| `survey` | Survey-weighted estimation using GEIH expansion factors |
| `BMisc` | Auxiliary functions for DiD and synthetic control |

Full package list is loaded at the top of each script.

---

## Replication Notes

- Scripts are numbered sequentially and designed to be run in order. The master script `8__Correr_scripts.R` runs the two most computationally intensive modules sequentially with execution time logging.
- All scripts use a common `path` variable at the top pointing to the local data directory. Update this to your own path before running.
- The seed is set to `12345` (or `123456` in EAM scripts) at the top of each script for reproducibility.
- Input data (GEIH, EAM) are not included in this repository due to their size and licensing. GEIH microdata is publicly available via [DANE](https://www.dane.gov.co/index.php/estadisticas-por-tema/mercado-laboral/empleo-y-desempleo/geih-historicos); EAM is available via [DANE's manufacturing statistics](https://www.dane.gov.co/index.php/estadisticas-por-tema/industria/encuesta-anual-manufacturera-enam).

---

## Author Contribution

The analytical pipeline — data processing, model estimation, and visualisations — was developed by **Juan Nicolás Rico Avendaño** as part of the research team at Universidad del Rosario.
