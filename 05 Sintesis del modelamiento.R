###############################################################
# PROYECTO:
# Actividad física, sedentarismo y condiciones socioeconómicas
#
# SCRIPT 05:
# Jerarquía final de modelos e integración de resultados
#
# Objetivo:
# 1. Definir el modelo principal inferencial.
# 2. Ordenar los modelos comparativos y de sensibilidad.
# 3. Extraer el coeficiente central de actividad física.
# 4. Generar tabla final de jerarquía para el informe.
###############################################################


###############################################################
# 5.1 Paquetes requeridos
###############################################################

paquetes <- c(
  "dplyr",
  "tibble",
  "readr",
  "broom",
  "lmtest",
  "sandwich",
  "survey",
  "modelsummary",
  "purrr"
)

instalar <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]

if(length(instalar) > 0){
  install.packages(instalar)
}

library(dplyr)
library(tibble)
library(readr)
library(broom)
library(lmtest)
library(sandwich)
library(survey)
library(modelsummary)
library(purrr)


###############################################################
# 5.2 Crear carpetas de salida
###############################################################

dir.create("outputs/jerarquia_modelos", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/tablas_finales", showWarnings = FALSE, recursive = TRUE)


###############################################################
# 5.3 Cargar modelos desde objetos RDS
###############################################################

modelo_3_svy_w99_pond <- readRDS(
  "models/modelo_3_svy_w99_pond_principal_vari_2025.rds"
)

modelo_3_mco <- readRDS(
  "models/modelo_3_mco_principal_vari_2025.rds"
)

modelo_4_sensibilidad_edad_c <- readRDS(
  "models/modelo_4_sensibilidad_edad_c_vari_2025.rds"
)

modelo_3_svy_raw <- readRDS(
  "models/modelo_3_svy_raw_sensibilidad_vari_2025.rds"
)

modelo_3_svy_w99_np <- readRDS(
  "models/modelo_3_svy_w99_np_trazabilidad_vari_2025.rds"
)


###############################################################
# 5.4 Tabla normativa de jerarquía
###############################################################

jerarquia_modelos <- tibble::tibble(
  nivel = c(
    "Principal",
    "Comparativo",
    "Sensibilidad 1",
    "Sensibilidad 2",
    "Sensibilidad 3"
  ),
  objeto_modelo = c(
    "modelo_3_svy_w99_pond",
    "modelo_3_mco",
    "modelo_4_sensibilidad_edad_c",
    "modelo_3_svy_raw",
    "modelo_3_svy_w99_np"
  ),
  estimador = c(
    "survey::svyglm",
    "lm con errores robustos HC3",
    "lm con errores robustos HC3",
    "survey::svyglm",
    "survey::svyglm"
  ),
  variable_dependiente = c(
    "sedentarismo_min_w99_pond",
    "sedentarismo_min_w99",
    "sedentarismo_min_w99",
    "sedentarismo_min",
    "sedentarismo_min_w99_np"
  ),
  funcion_en_informe = c(
    "Resultado inferencial final",
    "Robustez ante heterocedasticidad",
    "Sensibilidad ante restricción temporal por horas_trabajo",
    "Robustez ante tratamiento de cola superior",
    "Trazabilidad histórica de la winsorización no ponderada"
  ),
  decision_interpretativa = c(
    "Es el modelo que manda en la interpretación sustantiva final",
    "No reemplaza al principal; evalúa estabilidad del resultado bajo MCO-HC3",
    "No reemplaza al principal; evalúa si el coeficiente central persiste al añadir horas_trabajo",
    "No reemplaza al principal; evalúa si los valores extremos alteran la conclusión",
    "No reemplaza al principal; documenta continuidad con la versión anterior del pipeline"
  )
)

print(jerarquia_modelos)

readr::write_csv(
  jerarquia_modelos,
  "outputs/jerarquia_modelos/01_jerarquia_final_modelos.csv"
)


###############################################################
# 5.5 Funciones para extraer coeficiente central
###############################################################

extraer_coef_svy <- function(modelo, nombre_modelo){
  
  broom::tidy(modelo) %>%
    dplyr::filter(term == "log_af_total_min_sem") %>%
    dplyr::mutate(
      modelo = nombre_modelo,
      tipo_error = "Diseño muestral complejo"
    ) %>%
    dplyr::select(
      modelo,
      tipo_error,
      term,
      estimate,
      std.error,
      statistic,
      p.value
    )
}

extraer_coef_lm_hc3 <- function(modelo, nombre_modelo){
  
  matriz_vcov <- sandwich::vcovHC(modelo, type = "HC3")
  
  prueba <- lmtest::coeftest(
    modelo,
    vcov. = matriz_vcov
  )
  
  broom::tidy(prueba) %>%
    dplyr::filter(term == "log_af_total_min_sem") %>%
    dplyr::mutate(
      modelo = nombre_modelo,
      tipo_error = "HC3"
    ) %>%
    dplyr::select(
      modelo,
      tipo_error,
      term,
      estimate,
      std.error,
      statistic,
      p.value
    )
}


###############################################################
# 5.6 Comparación del coeficiente central
###############################################################

coeficiente_central_jerarquia <- dplyr::bind_rows(
  extraer_coef_svy(
    modelo_3_svy_w99_pond,
    "Principal: svyglm w99 ponderado"
  ),
  extraer_coef_lm_hc3(
    modelo_3_mco,
    "Comparativo: MCO-HC3"
  ),
  extraer_coef_lm_hc3(
    modelo_4_sensibilidad_edad_c,
    "Sensibilidad 1: MCO-HC3 con horas_trabajo"
  ),
  extraer_coef_svy(
    modelo_3_svy_raw,
    "Sensibilidad 2: svyglm sedentarismo original"
  ),
  extraer_coef_svy(
    modelo_3_svy_w99_np,
    "Sensibilidad 3: svyglm w99 no ponderado"
  )
) %>%
  dplyr::mutate(
    efecto_duplicacion_af = estimate * log(2),
    estimate = round(estimate, 4),
    std.error = round(std.error, 4),
    statistic = round(statistic, 4),
    p.value = signif(p.value, 4),
    efecto_duplicacion_af = round(efecto_duplicacion_af, 4)
  )

print(coeficiente_central_jerarquia)

readr::write_csv(
  coeficiente_central_jerarquia,
  "outputs/jerarquia_modelos/02_coeficiente_central_jerarquia_modelos.csv"
)


###############################################################
# 5.7 Indicadores globales de tamaño muestral y ajuste
#     Versión final robusta para lm y svyglm
###############################################################

extraer_n_modelo <- function(modelo){
  
  n_fitted_slot <- tryCatch(
    length(modelo$fitted.values),
    error = function(e) NA_integer_
  )
  
  if(length(n_fitted_slot) == 1 && !is.na(n_fitted_slot) && n_fitted_slot > 0){
    return(as.integer(n_fitted_slot))
  }
  
  n_fitted_fun <- tryCatch(
    length(stats::fitted(modelo)),
    error = function(e) NA_integer_
  )
  
  if(length(n_fitted_fun) == 1 && !is.na(n_fitted_fun) && n_fitted_fun > 0){
    return(as.integer(n_fitted_fun))
  }
  
  n_resid_slot <- tryCatch(
    length(modelo$residuals),
    error = function(e) NA_integer_
  )
  
  if(length(n_resid_slot) == 1 && !is.na(n_resid_slot) && n_resid_slot > 0){
    return(as.integer(n_resid_slot))
  }
  
  n_resid_fun <- tryCatch(
    length(stats::residuals(modelo)),
    error = function(e) NA_integer_
  )
  
  if(length(n_resid_fun) == 1 && !is.na(n_resid_fun) && n_resid_fun > 0){
    return(as.integer(n_resid_fun))
  }
  
  n_df <- tryCatch(
    stats::df.residual(modelo) + length(stats::coef(modelo)),
    error = function(e) NA_integer_
  )
  
  if(length(n_df) == 1 && !is.na(n_df) && n_df > 0){
    return(as.integer(n_df))
  }
  
  return(NA_integer_)
}


extraer_gof_lm <- function(modelo, nombre_modelo){
  
  salida <- broom::glance(modelo) %>%
    dplyr::mutate(
      modelo = nombre_modelo,
      n = extraer_n_modelo(modelo),
      estimador = "lm"
    )
  
  variables_requeridas <- c(
    "r.squared",
    "adj.r.squared",
    "AIC",
    "BIC"
  )
  
  for(v in variables_requeridas){
    if(!v %in% names(salida)){
      salida[[v]] <- NA_real_
    }
  }
  
  salida %>%
    dplyr::select(
      modelo,
      estimador,
      n,
      r.squared,
      adj.r.squared,
      AIC,
      BIC
    )
}


extraer_gof_svy <- function(modelo, nombre_modelo){
  
  tibble::tibble(
    modelo = nombre_modelo,
    estimador = "svyglm",
    n = extraer_n_modelo(modelo),
    r.squared = NA_real_,
    adj.r.squared = NA_real_,
    
    # No se reporta AIC/BIC para svyglm como criterio comparativo,
    # porque svyglm no se estima por máxima verosimilitud clásica.
    AIC = NA_real_,
    BIC = NA_real_
  )
}


indicadores_globales_jerarquia <- dplyr::bind_rows(
  extraer_gof_svy(
    modelo_3_svy_w99_pond,
    "Principal: svyglm w99 ponderado"
  ),
  extraer_gof_lm(
    modelo_3_mco,
    "Comparativo: MCO-HC3"
  ),
  extraer_gof_lm(
    modelo_4_sensibilidad_edad_c,
    "Sensibilidad 1: MCO-HC3 con horas_trabajo"
  ),
  extraer_gof_svy(
    modelo_3_svy_raw,
    "Sensibilidad 2: svyglm sedentarismo original"
  ),
  extraer_gof_svy(
    modelo_3_svy_w99_np,
    "Sensibilidad 3: svyglm w99 no ponderado"
  )
) %>%
  dplyr::mutate(
    nivel = c(
      "Principal",
      "Comparativo",
      "Sensibilidad 1",
      "Sensibilidad 2",
      "Sensibilidad 3"
    )
  )

print(indicadores_globales_jerarquia)

readr::write_csv(
  indicadores_globales_jerarquia,
  "outputs/jerarquia_modelos/03_indicadores_globales_jerarquia.csv"
)


###############################################################
# 5.8 Tabla final integrada para informe
###############################################################

coeficiente_central_jerarquia <- coeficiente_central_jerarquia %>%
  dplyr::mutate(
    nivel = c(
      "Principal",
      "Comparativo",
      "Sensibilidad 1",
      "Sensibilidad 2",
      "Sensibilidad 3"
    )
  )

tabla_final_jerarquia <- jerarquia_modelos %>%
  dplyr::left_join(
    coeficiente_central_jerarquia %>%
      dplyr::select(
        nivel,
        beta_log_af = estimate,
        error_estandar = std.error,
        estadistico = statistic,
        p_valor = p.value,
        efecto_duplicacion_af_min = efecto_duplicacion_af
      ),
    by = "nivel"
  ) %>%
  dplyr::left_join(
    indicadores_globales_jerarquia %>%
      dplyr::select(
        nivel,
        n,
        r.squared,
        adj.r.squared,
        AIC,
        BIC
      ),
    by = "nivel"
  )

print(tabla_final_jerarquia, n = 100)

readr::write_csv(
  tabla_final_jerarquia,
  "outputs/tablas_finales/01_tabla_final_jerarquia_modelos.csv"
)


###############################################################
# 5.9 Tabla HTML comparativa de modelos
###############################################################

modelsummary::modelsummary(
  list(
    "Principal: svyglm w99 ponderado" = modelo_3_svy_w99_pond,
    "Comparativo: MCO" = modelo_3_mco,
    "Sensibilidad 1: MCO + horas_trabajo" = modelo_4_sensibilidad_edad_c,
    "Sensibilidad 2: svyglm original" = modelo_3_svy_raw,
    "Sensibilidad 3: svyglm w99 no ponderado" = modelo_3_svy_w99_np
  ),
  vcov = list(
    NULL,
    sandwich::vcovHC(modelo_3_mco, type = "HC3"),
    sandwich::vcovHC(modelo_4_sensibilidad_edad_c, type = "HC3"),
    NULL,
    NULL
  ),
  output = "outputs/tablas_finales/02_tabla_comparativa_jerarquia_modelos.html",
  statistic = "std.error",
  stars = TRUE,
  gof_map = c("nobs")
)


###############################################################
# 5.10 Redacción técnica automática para informe
###############################################################

redaccion_jerarquia <- tibble::tibble(
  seccion = c(
    "Modelo principal",
    "Modelos comparativos",
    "Criterio interpretativo",
    "Interpretación del coeficiente logarítmico"
  ),
  texto = c(
    "El modelo principal del estudio corresponde al modelo lineal estimado mediante survey::svyglm, usando como variable dependiente sedentarismo_min_w99_pond. Este modelo incorpora el factor de expansión, los estratos y las unidades primarias de muestreo, por lo que constituye la especificación inferencial final.",
    "Los modelos MCO con errores robustos HC3 se mantienen como especificaciones comparativas y de sensibilidad. No sustituyen al modelo principal, sino que permiten evaluar la estabilidad de los resultados frente a heterocedasticidad y frente a la incorporación de horas_trabajo como proxy de restricción temporal.",
    "La interpretación sustantiva final debe basarse en el modelo svyglm con sedentarismo winsorizado al percentil 99 ponderado. Los demás modelos se reportan como evidencia de robustez, sensibilidad o trazabilidad metodológica.",
    "El coeficiente de log_af_total_min_sem representa el cambio esperado en minutos diarios de sedentarismo asociado con un aumento de una unidad en log(AF + 1). Para interpretar una duplicación aproximada de la actividad física semanal, el coeficiente debe multiplicarse por ln(2)."
  )
)

print(redaccion_jerarquia)

readr::write_csv(
  redaccion_jerarquia,
  "outputs/tablas_finales/03_redaccion_jerarquia_modelos.csv"
)


cat("\n============================================================\n")
cat("JERARQUÍA FINAL DE MODELOS CONSTRUIDA\n")
cat("Modelo que manda en la interpretación: modelo_3_svy_w99_pond\n")
cat("Tabla principal: outputs/tablas_finales/01_tabla_final_jerarquia_modelos.csv\n")
cat("============================================================\n")



###############################################################
# PROYECTO:
# Actividad física, sedentarismo y condiciones socioeconómicas
#
# SCRIPT 06:
# Cierre de nomenclatura, trazabilidad y matriz auditada
#
# Objetivo:
# 1. Estandarizar nombres finales de modelos, bases y variables.
# 2. Crear copias RDS con nombres inequívocos.
# 3. Generar inventario final de archivos.
# 4. Actualizar matriz de variables auditadas después de las correcciones.
###############################################################


###############################################################
# 6.1 Paquetes requeridos
###############################################################

paquetes <- c(
  "dplyr",
  "tibble",
  "readr",
  "stringr"
)

instalar <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]

if(length(instalar) > 0){
  install.packages(instalar)
}

library(dplyr)
library(tibble)
library(readr)
library(stringr)


###############################################################
# 6.2 Crear carpetas de salida
###############################################################

dir.create("outputs/cierre_metodologico", showWarnings = FALSE, recursive = TRUE)
dir.create("models/finales", showWarnings = FALSE, recursive = TRUE)
dir.create("data/processed/finales", showWarnings = FALSE, recursive = TRUE)


###############################################################
# 6.3 Cargar objetos finales ya generados por scripts previos
###############################################################

modelo_3_svy_w99_pond <- readRDS(
  "models/modelo_3_svy_w99_pond_principal_vari_2025.rds"
)

modelo_3_mco <- readRDS(
  "models/modelo_3_mco_principal_vari_2025.rds"
)

modelo_4_sensibilidad_edad_c <- readRDS(
  "models/modelo_4_sensibilidad_edad_c_vari_2025.rds"
)

modelo_3_svy_raw <- readRDS(
  "models/modelo_3_svy_raw_sensibilidad_vari_2025.rds"
)

modelo_3_svy_w99_np <- readRDS(
  "models/modelo_3_svy_w99_np_trazabilidad_vari_2025.rds"
)

base_encuesta_modelo_w99_pond <- readRDS(
  "data/processed/05_base_encuesta_modelo_w99_ponderado_vari_2025.rds"
)


###############################################################
# 6.4 Crear alias finales inequívocos
#
# Nota:
# No se modifican los objetos originales. Se crean alias finales
# para facilitar redacción, tablas y anexos.
###############################################################

modelo_principal_encuesta <- modelo_3_svy_w99_pond

modelo_3_mco_hc3 <- modelo_3_mco

modelo_sensibilidad_horas <- modelo_4_sensibilidad_edad_c

modelo_sensibilidad_dependiente_original <- modelo_3_svy_raw

modelo_trazabilidad_w99_no_ponderado <- modelo_3_svy_w99_np

base_modelo_final_encuesta <- base_encuesta_modelo_w99_pond


###############################################################
# 6.5 Guardar modelos con nomenclatura final estandarizada
###############################################################

saveRDS(
  modelo_principal_encuesta,
  "models/finales/modelo_principal_encuesta_svyglm_w99_pond.rds"
)

saveRDS(
  modelo_3_mco_hc3,
  "models/finales/modelo_comparativo_mco_hc3.rds"
)

saveRDS(
  modelo_sensibilidad_horas,
  "models/finales/modelo_sensibilidad_horas_trabajo_mco_hc3_edad_c.rds"
)

saveRDS(
  modelo_sensibilidad_dependiente_original,
  "models/finales/modelo_sensibilidad_svyglm_sedentarismo_original.rds"
)

saveRDS(
  modelo_trazabilidad_w99_no_ponderado,
  "models/finales/modelo_trazabilidad_svyglm_w99_no_ponderado.rds"
)

saveRDS(
  base_modelo_final_encuesta,
  "data/processed/finales/base_encuesta_modelo_w99_pond.rds"
)

readr::write_csv(
  base_modelo_final_encuesta,
  "data/processed/finales/base_encuesta_modelo_w99_pond.csv"
)


###############################################################
# 6.6 Inventario final de objetos y archivos
###############################################################

inventario_objetos_finales <- tibble::tibble(
  tipo = c(
    "Modelo",
    "Modelo",
    "Modelo",
    "Modelo",
    "Modelo",
    "Base",
    "Variable dependiente"
  ),
  objeto_final = c(
    "modelo_principal_encuesta",
    "modelo_3_mco_hc3",
    "modelo_sensibilidad_horas",
    "modelo_sensibilidad_dependiente_original",
    "modelo_trazabilidad_w99_no_ponderado",
    "base_modelo_final_encuesta",
    "sedentarismo_min_w99_pond"
  ),
  objeto_origen = c(
    "modelo_3_svy_w99_pond",
    "modelo_3_mco",
    "modelo_4_sensibilidad_edad_c",
    "modelo_3_svy_raw",
    "modelo_3_svy_w99_np",
    "base_encuesta_modelo_w99_pond",
    "Variable creada en script 04 mediante p99 ponderado"
  ),
  archivo_final = c(
    "models/finales/modelo_principal_encuesta_svyglm_w99_pond.rds",
    "models/finales/modelo_comparativo_mco_hc3.rds",
    "models/finales/modelo_sensibilidad_horas_trabajo_mco_hc3_edad_c.rds",
    "models/finales/modelo_sensibilidad_svyglm_sedentarismo_original.rds",
    "models/finales/modelo_trazabilidad_svyglm_w99_no_ponderado.rds",
    "data/processed/finales/base_encuesta_modelo_w99_pond.rds",
    "Incluida en data/processed/finales/base_encuesta_modelo_w99_pond.rds"
  ),
  uso_en_informe = c(
    "Resultado inferencial principal",
    "Comparación MCO con errores robustos HC3",
    "Sensibilidad por restricción temporal",
    "Sensibilidad por tratamiento de cola superior",
    "Trazabilidad histórica de la winsorización no ponderada",
    "Base final de modelamiento con diseño muestral",
    "Variable dependiente principal del modelo final"
  ),
  estado = c(
    "Final",
    "Final comparativo",
    "Final sensibilidad",
    "Final sensibilidad",
    "Final trazabilidad",
    "Final",
    "Final"
  )
)

print(inventario_objetos_finales, n = 100)

readr::write_csv(
  inventario_objetos_finales,
  "outputs/cierre_metodologico/01_inventario_objetos_y_archivos_finales.csv"
)


###############################################################
# 6.7 Matriz actualizada de variables auditadas
###############################################################

matriz_variables_auditadas <- tibble::tibble(
  variable = c(
    "sedentarismo_min",
    "sedentarismo_min_w99",
    "sedentarismo_min_w99_np",
    "sedentarismo_min_w99_pond",
    "log_af_total_min_sem",
    "edad",
    "edad2",
    "edad_c",
    "edad_c2",
    "sexo",
    "area_res",
    "educacion",
    "log_ingreso_pc",
    "pobreza_bin",
    "condact_grupo",
    "horas_trabajo",
    "peso_encuesta",
    "estrato",
    "upm"
  ),
  rol_modelo = c(
    "Variable dependiente original",
    "Variable dependiente previa",
    "Variable de trazabilidad",
    "Variable dependiente principal corregida",
    "Variable explicativa central",
    "Control de ciclo de vida",
    "Término cuadrático previo",
    "Control de ciclo de vida centrado",
    "Término cuadrático centrado",
    "Control sociodemográfico",
    "Control territorial",
    "Control de capital humano",
    "Control socioeconómico",
    "Control de vulnerabilidad socioeconómica",
    "Control laboral / asignación del tiempo",
    "Control de sensibilidad por restricción temporal",
    "Factor de expansión",
    "Estratificación muestral",
    "Unidad primaria de muestreo"
  ),
  estado_antes = c(
    "Variable base construida en minutos diarios",
    "Winsorización no ponderada usada como dependiente principal",
    "No diferenciada explícitamente de sedentarismo_min_w99",
    "No existía",
    "Variable central transformada como log(AF + 1)",
    "Usada en modelos iniciales",
    "Usada inicialmente junto con edad",
    "No siempre documentada como variable principal",
    "No siempre documentada como variable principal",
    "Control incluido",
    "Control incluido",
    "Control incluido",
    "Control incluido",
    "Control incluido",
    "Control incluido",
    "Modelo de sensibilidad con riesgo de sobrescritura",
    "Presente en base, no siempre integrado al modelamiento inicial",
    "Presente en base, no siempre integrado al modelamiento inicial",
    "Presente en base, no siempre integrado al modelamiento inicial"
  ),
  estado_corregido = c(
    "Se conserva como dependiente original para sensibilidad",
    "Pasa a ser referencia histórica de winsorización no ponderada",
    "Se define explícitamente como copia de trazabilidad de sedentarismo_min_w99",
    "Nueva dependiente principal, winsorizada al p99 ponderado",
    "Se mantiene como explicativa central",
    "Se conserva solo como variable base para centrar",
    "Se reemplaza por edad_c2 en la especificación final",
    "Se usa como control lineal de edad en modelos finales",
    "Se usa como término no lineal final para edad",
    "Se mantiene como control",
    "Se mantiene como control",
    "Se mantiene como control",
    "Se mantiene como control",
    "Se mantiene como control complementario a ingreso",
    "Se mantiene como control laboral",
    "Se estima solo como sensibilidad oficial con edad_c y edad_c2",
    "Se incorpora en svydesign como weights",
    "Se incorpora en svydesign como strata",
    "Se incorpora en svydesign como ids"
  ),
  decision_final = c(
    "Mantener para robustez con dependiente no winsorizada",
    "No usar como dependiente principal final",
    "Usar solo para trazabilidad histórica",
    "Usar como dependiente principal del modelo inferencial final",
    "Mantener; interpretar coeficiente como semilogarítmico",
    "No usar directamente junto con edad2 en especificación final",
    "Excluir de modelos finales",
    "Usar en Modelo 2, Modelo 3 y sensibilidades",
    "Usar en Modelo 2, Modelo 3 y sensibilidades",
    "Mantener",
    "Mantener",
    "Mantener",
    "Mantener",
    "Mantener con cautela por posible solapamiento con ingreso",
    "Mantener",
    "Mantener únicamente en Modelo 4 de sensibilidad",
    "Obligatoria para inferencia poblacional",
    "Obligatoria para inferencia poblacional",
    "Obligatoria para inferencia poblacional"
  ),
  prioridad = c(
    "Alta",
    "Media",
    "Media",
    "Alta",
    "Alta",
    "Media",
    "Media-alta",
    "Alta",
    "Alta",
    "Media",
    "Media",
    "Media",
    "Media",
    "Media",
    "Media",
    "Media-alta",
    "Alta",
    "Alta",
    "Alta"
  ),
  observacion_tecnica = c(
    "Permite evaluar sensibilidad frente a valores extremos",
    "No debe confundirse con la winsorización ponderada",
    "Facilita continuidad con resultados anteriores",
    "Corrige coherencia entre construcción de variable dependiente y diseño muestral",
    "Una duplicación aproximada de AF se interpreta como beta * ln(2)",
    "Variable necesaria para construir edad_c",
    "Puede inducir colinealidad mecánica si se usa con edad sin centrar",
    "Reduce colinealidad mecánica con edad_c2",
    "Permite capturar no linealidad del ciclo de vida sin colinealidad artificial",
    "Control necesario por diferencias sociodemográficas",
    "Control necesario por heterogeneidad territorial",
    "Proxy de capital humano y estratificación social",
    "Transformación logarítmica adecuada por asimetría",
    "Revisar robustez por posible redundancia parcial con ingreso",
    "Controla condición laboral y asignación del tiempo",
    "No usar como modelo principal por pérdida de observaciones",
    "Debe ser positivo y válido",
    "Debe estar validado con documentación de la encuesta",
    "Debe estar validado con documentación de la encuesta"
  )
)

print(matriz_variables_auditadas, n = 200)

readr::write_csv(
  matriz_variables_auditadas,
  "outputs/cierre_metodologico/02_matriz_variables_auditadas_actualizada.csv"
)


###############################################################
# 6.8 Tabla breve de correcciones críticas aplicadas
###############################################################

correcciones_criticas_aplicadas <- tibble::tibble(
  correccion = c(
    "Winsorización ponderada",
    "Interpretación de variable dependiente winsorizada",
    "Modelo 4 de sensibilidad",
    "Jerarquía final de modelos",
    "Nomenclatura final",
    "Matriz de variables auditadas"
  ),
  problema_detectado = c(
    "La winsorización previa fue no ponderada",
    "El modelo podía interpretarse erróneamente como sedentarismo bruto",
    "Existía sobrescritura entre versión con edad + edad2 y edad_c + edad_c2",
    "Los modelos podían leerse como equivalentes",
    "Había objetos y archivos con nombres parcialmente ambiguos",
    "La matriz previa no reflejaba las correcciones aplicadas"
  ),
  solucion_aplicada = c(
    "Se creó sedentarismo_min_w99_pond con percentil 99 ponderado",
    "Se definió explícitamente sedentarismo_min_w99_pond como dependiente principal",
    "Se dejó una versión oficial modelo_4_sensibilidad_edad_c",
    "Se definió modelo_3_svy_w99_pond como principal y el resto como robustez/sensibilidad",
    "Se crearon alias y archivos finales en carpeta models/finales",
    "Se generó matriz_variables_auditadas con estado antes, estado corregido y decisión final"
  ),
  estado = c(
    "Resuelta",
    "Resuelta",
    "Resuelta",
    "Resuelta",
    "Resuelta",
    "Resuelta"
  )
)

print(correcciones_criticas_aplicadas)

readr::write_csv(
  correcciones_criticas_aplicadas,
  "outputs/cierre_metodologico/03_correcciones_criticas_aplicadas.csv"
)


###############################################################
# 6.9 Redacción metodológica para informe
###############################################################

redaccion_cierre_metodologico <- tibble::tibble(
  seccion = c(
    "Nomenclatura final",
    "Variable dependiente principal",
    "Variable de trazabilidad",
    "Edad centrada",
    "Modelo de sensibilidad con horas de trabajo",
    "Criterio de interpretación final"
  ),
  texto = c(
    "Para evitar ambigüedad en la etapa de reporte, se estableció una nomenclatura final de objetos y archivos. El modelo principal de encuesta se denomina modelo_principal_encuesta y corresponde al objeto modelo_3_svy_w99_pond.",
    "La variable dependiente principal del análisis inferencial es sedentarismo_min_w99_pond, construida mediante winsorización superior al percentil 99 ponderado por el diseño muestral.",
    "La variable sedentarismo_min_w99 se conserva como referencia histórica de la winsorización no ponderada. Su copia explícita, sedentarismo_min_w99_np, se usa solo con fines de trazabilidad y sensibilidad.",
    "La edad se incorpora en los modelos finales mediante edad_c y edad_c2. Esta decisión reemplaza el uso inicial de edad y edad2, reduciendo la colinealidad mecánica entre el término lineal y el término cuadrático.",
    "El modelo con horas_trabajo se conserva exclusivamente como sensibilidad. Su versión oficial es modelo_4_sensibilidad_edad_c, estimada con edad centrada y sin sobrescritura de objetos.",
    "La interpretación sustantiva final debe basarse en el modelo svyglm con sedentarismo_min_w99_pond. Los modelos MCO-HC3 y las demás especificaciones cumplen funciones de comparación, sensibilidad o trazabilidad."
  )
)

print(redaccion_cierre_metodologico)

readr::write_csv(
  redaccion_cierre_metodologico,
  "outputs/cierre_metodologico/04_redaccion_cierre_metodologico.csv"
)


###############################################################
# 6.10 Validaciones mínimas de cierre
###############################################################

validaciones_cierre <- tibble::tibble(
  validacion = c(
    "Existe dependiente principal en base final",
    "Existe variable de trazabilidad w99 no ponderada",
    "Existe edad centrada",
    "Existe edad cuadrática centrada",
    "Modelo principal guardado",
    "Modelo MCO-HC3 guardado",
    "Modelo sensibilidad horas guardado",
    "Matriz de variables exportada"
  ),
  resultado = c(
    "sedentarismo_min_w99_pond" %in% names(base_modelo_final_encuesta),
    "sedentarismo_min_w99_np" %in% names(base_modelo_final_encuesta),
    "edad_c" %in% names(base_modelo_final_encuesta),
    "edad_c2" %in% names(base_modelo_final_encuesta),
    file.exists("models/finales/modelo_principal_encuesta_svyglm_w99_pond.rds"),
    file.exists("models/finales/modelo_comparativo_mco_hc3.rds"),
    file.exists("models/finales/modelo_sensibilidad_horas_trabajo_mco_hc3_edad_c.rds"),
    file.exists("outputs/cierre_metodologico/02_matriz_variables_auditadas_actualizada.csv")
  )
)

print(validaciones_cierre)

readr::write_csv(
  validaciones_cierre,
  "outputs/cierre_metodologico/05_validaciones_cierre.csv"
)

if(any(validaciones_cierre$resultado == FALSE)){
  warning("Existen validaciones de cierre no cumplidas. Revisar 05_validaciones_cierre.csv.")
} else {
  cat("\nTodas las validaciones de cierre fueron cumplidas.\n")
}


cat("\n============================================================\n")
cat("CIERRE DE NOMENCLATURA Y MATRIZ DE VARIABLES FINALIZADO\n")
cat("Inventario: outputs/cierre_metodologico/01_inventario_objetos_y_archivos_finales.csv\n")
cat("Matriz: outputs/cierre_metodologico/02_matriz_variables_auditadas_actualizada.csv\n")
cat("Modelos finales: models/finales/\n")
cat("============================================================\n")


###############################################################
# NOTA METODOLÓGICA SOBRE EDUCACIÓN E INGRESO
###############################################################
# Se evaluó la sensibilidad del modelo ponderado ante la inclusión
# simultánea de educación e ingreso per cápita.
#
# Resultados del diagnóstico en consola:
# - Educación superior sin controlar por ingreso:
#   beta = 56.4, p < 0.001.
# - Educación superior controlando por ingreso:
#   beta = 46.0, p = 0.004.
# - Log ingreso per cápita sin controlar por educación:
#   beta = 26.6, p < 0.001.
# - Log ingreso per cápita controlando por educación:
#   beta = 17.5, p < 0.001.
#
# Interpretación:
# La reducción de ambos coeficientes al incluirlos conjuntamente
# indica solapamiento sustantivo entre educación e ingreso, dado que
# ambas variables capturan dimensiones relacionadas de posición
# socioeconómica, capital humano e inserción ocupacional.
#
# Decisión de modelamiento:
# No se modifica el Modelo 3 ponderado, porque educación superior
# e ingreso per cápita mantienen asociación positiva y significancia
# estadística al incluirse simultáneamente. Sin embargo, sus coeficientes
# no deben interpretarse como efectos causales puros e independientes,
# sino como asociaciones condicionales dentro del bloque socioeconómico.
###############################################################



###############################################################
# NOTA METODOLÓGICA SOBRE CONTROLES SENSIBLES
###############################################################
# Se realizaron evaluaciones adicionales en consola para revisar
# posibles sensibilidades en los controles sexo, edad cuadrática
# y pobreza.
#
# 1. Sexo y horas de trabajo
# Se observó que las horas de trabajo difieren significativamente
# por sexo. En la muestra con horas de trabajo disponibles, los
# hombres reportan en promedio 37.90 horas, mientras que las mujeres
# reportan 33.34 horas. La diferencia es estadísticamente significativa
# según prueba t de Welch.
#
# Implicación:
# El coeficiente de sexo en el modelo principal debe interpretarse con
# cautela, dado que puede reflejar diferencias en inserción laboral
# o carga horaria remunerada. No se interpreta como diferencia conductual
# intrínseca.
#
# 2. Edad cuadrática y submuestra laboral
# La disponibilidad de horas_trabajo define una submuestra distinta:
# quienes reportan horas tienen menor edad media y menor sedentarismo
# promedio que quienes no reportan horas. Por tanto, cualquier modelo
# que incorpore horas_trabajo debe interpretarse como análisis de
# submuestra laboral, no como extensión directamente comparable del
# modelo principal.
#
# Implicación:
# La relación no lineal de edad observada en el modelo principal se
# reporta con cautela, dado que puede depender de la composición de la
# muestra adulta completa.
#
# 3. Pobreza
# La variable pobreza_bin mostró inestabilidad entre especificaciones
# del bloque socioeconómico. En el modelo ponderado principal presentó
# signo positivo no significativo; al retirar ingreso, cambió a signo
# negativo significativo; y al retirar educación volvió a ser positiva
# pero no significativa.
#
# Implicación:
# pobreza_bin se mantiene como control teórico, pero no se interpreta
# como predictor robusto del sedentarismo. Para la discusión sustantiva,
# log_ingreso_pc se considera un indicador socioeconómico más estable.
#
# Decisión general:
# No se modifica el Modelo 3 ponderado. Las evaluaciones realizadas
# no afectan el hallazgo central sobre actividad física y sedentarismo,
# pero sí delimitan la interpretación de los controles.
###############################################################


###############################################################
# NOTA METODOLÓGICA SOBRE MODELO CON HORAS DE TRABAJO
###############################################################
# Se estimó en consola un modelo ponderado adicional incorporando
# horas_trabajo como control de restricción temporal e inserción laboral.
# Esta especificación no se adopta como modelo principal porque utiliza
# una submuestra más restringida de personas con información laboral.
#
# Resultados comparativos principales:
# - log_af_total_min_sem se mantiene estable:
#   Modelo principal: beta = -20.5, p < 0.001.
#   Modelo con horas: beta = -20.3, p < 0.001.
#
# - sexo Mujer pierde magnitud y significancia:
#   Modelo principal: beta = -5.51, p = 0.0497.
#   Modelo con horas: beta = -0.554, p = 0.895.
#
# - edad_c2 pierde significancia:
#   Modelo principal: beta = 0.0236, p = 0.011.
#   Modelo con horas: beta = 0.0158, p = 0.149.
#
# - pobreza_binPOBRE permanece no significativa:
#   Modelo principal: beta = 5.63, p = 0.375.
#   Modelo con horas: beta = 10.4, p = 0.189.
#
# - horas_trabajo presenta asociación positiva:
#   beta = 0.431, p = 0.0175.
#
# Decisión:
# No se modifica el Modelo 3 ponderado principal. El modelo con horas_trabajo
# se interpreta como análisis de sensibilidad en submuestra laboral.
#
# Implicación:
# La asociación entre actividad física y sedentarismo es robusta.
# En cambio, los coeficientes de sexo y edad cuadrática deben interpretarse
# con cautela, porque son sensibles al control por horas_trabajo y a la
# restricción de la muestra laboral. pobreza_bin no se interpreta como
# predictor robusto.
###############################################################