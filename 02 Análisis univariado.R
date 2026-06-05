###############################################################
# PROYECTO:
# Réplica adaptada de Vári et al. (2025)
# Actividad física, sedentarismo y factores sociodemográficos
#
# SCRIPT:
# 09_analisis_descriptivo_univariado_y_regresiones_simples.R
#
# PASO 9:
# Construcción de base de modelamiento, análisis univariado,
# normalidad y regresiones simples preliminares
###############################################################


###############################################################
# 9.1 Paquetes requeridos
###############################################################

paquetes <- c(
  "dplyr",
  "readr",
  "tibble",
  "tidyr",
  "purrr",
  "stringr",
  "broom",
  "ggplot2",
  "moments",
  "nortest",
  "car"
)

instalar <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]

if(length(instalar) > 0){
  install.packages(instalar)
}

library(dplyr)
library(readr)
library(tibble)
library(tidyr)
library(purrr)
library(stringr)
library(broom)
library(ggplot2)
library(moments)
library(nortest)
library(car)


###############################################################
# 9.2 Cargar base analítica restringida a mayores de edad
###############################################################

datos_analiticos_mayores <- readRDS(
  "data/processed/03_datos_analiticos_mayores_vari_2025.rds"
)

dim(datos_analiticos_mayores)
names(datos_analiticos_mayores)


###############################################################
# 9.3 Definir variables para modelamiento
###############################################################

variable_dependiente <- "sedentarismo_min_w99"

variables_explicativas <- c(
  "log_af_total_min_sem",
  "edad",
  "edad2",
  "sexo",
  "area_res",
  "educacion",
  "log_ingreso_pc",
  "pobreza_bin",
  "condact_cat",
  "horas_trabajo"
)

variables_modelo <- c(
  variable_dependiente,
  variables_explicativas
)


###############################################################
# 9.4 Construir base inicial de modelamiento
#
# Nota metodológica:
# En esta etapa se conserva una base con las variables principales.
# Para regresiones simples se usará eliminación por pares.
# Para los modelos múltiples posteriores se usará una base de casos
# completos común.
###############################################################

base_modelamiento_inicial <- datos_analiticos_mayores %>%
  dplyr::select(
    dplyr::all_of(variables_modelo)
  )

dim(base_modelamiento_inicial)

readr::write_csv(
  base_modelamiento_inicial,
  "outputs/diagnostico/19_base_modelamiento_inicial.csv"
)


###############################################################
# 9.5 Crear base de casos completos para modelos múltiples
###############################################################

base_modelo_completo <- base_modelamiento_inicial %>%
  tidyr::drop_na(
    sedentarismo_min_w99,
    log_af_total_min_sem,
    edad,
    edad2,
    sexo,
    area_res,
    educacion,
    log_ingreso_pc,
    pobreza_bin,
    condact_cat
  ) %>%
  dplyr::mutate(
    sexo = droplevels(sexo),
    area_res = droplevels(area_res),
    educacion = droplevels(educacion),
    pobreza_bin = droplevels(pobreza_bin),
    condact_cat = droplevels(condact_cat)
  )

dim(base_modelo_completo)

resumen_muestra_modelo <- tibble::tibble(
  indicador = c(
    "Base mayores de edad",
    "Base inicial con variables seleccionadas",
    "Base completa para modelos múltiples"
  ),
  n = c(
    nrow(datos_analiticos_mayores),
    nrow(base_modelamiento_inicial),
    nrow(base_modelo_completo)
  )
)

print(resumen_muestra_modelo)

readr::write_csv(
  resumen_muestra_modelo,
  "outputs/diagnostico/20_resumen_muestra_modelamiento.csv"
)

saveRDS(
  base_modelo_completo,
  "data/processed/04_base_modelo_completo_vari_2025.rds"
)

readr::write_csv(
  base_modelo_completo,
  "data/processed/04_base_modelo_completo_vari_2025.csv"
)


###############################################################
# 9.6 Análisis univariado de variables numéricas
#
# Incluye:
# - n válido;
# - perdidos;
# - media;
# - mediana;
# - moda aproximada;
# - desviación estándar;
# - varianza;
# - mínimo;
# - máximo;
# - rango;
# - cuartiles;
# - rango intercuartílico;
# - coeficiente de variación;
# - asimetría;
# - curtosis.
###############################################################

moda_aproximada <- function(x){
  x <- x[!is.na(x)]
  
  if(length(x) == 0){
    return(NA_real_)
  }
  
  tabla <- table(x)
  as.numeric(names(tabla)[which.max(tabla)])
}

resumen_univariado_numericas <- function(base, variable){
  
  x <- base[[variable]]
  x <- as.numeric(x)
  x_no_na <- x[!is.na(x)]
  
  tibble::tibble(
    variable = variable,
    n_total = length(x),
    n_validos = sum(!is.na(x)),
    n_perdidos = sum(is.na(x)),
    pct_perdidos = round(mean(is.na(x)) * 100, 2),
    media = mean(x, na.rm = TRUE),
    mediana = median(x, na.rm = TRUE),
    moda_aproximada = moda_aproximada(x),
    desviacion_estandar = sd(x, na.rm = TRUE),
    varianza = var(x, na.rm = TRUE),
    minimo = min(x, na.rm = TRUE),
    p25 = quantile(x, 0.25, na.rm = TRUE),
    p50 = quantile(x, 0.50, na.rm = TRUE),
    p75 = quantile(x, 0.75, na.rm = TRUE),
    maximo = max(x, na.rm = TRUE),
    rango = max(x, na.rm = TRUE) - min(x, na.rm = TRUE),
    rango_intercuartilico = IQR(x, na.rm = TRUE),
    coef_variacion = ifelse(
      mean(x, na.rm = TRUE) == 0,
      NA_real_,
      sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE)
    ),
    asimetria = moments::skewness(x_no_na),
    curtosis = moments::kurtosis(x_no_na)
  )
}

variables_numericas_analisis <- base_modelamiento_inicial %>%
  dplyr::select(where(is.numeric)) %>%
  names()

analisis_univariado_numericas <- purrr::map_dfr(
  variables_numericas_analisis,
  ~ resumen_univariado_numericas(
    base = base_modelamiento_inicial,
    variable = .x
  )
)

print(analisis_univariado_numericas, n = 100)

readr::write_csv(
  analisis_univariado_numericas,
  "outputs/diagnostico/21_analisis_univariado_variables_numericas.csv"
)


###############################################################
# 9.7 Pruebas de normalidad para variables numéricas
#
# Nota:
# Shapiro-Wilk no es recomendable con muestras muy grandes.
# R permite shapiro.test hasta 5000 observaciones.
# Por ello se toma una submuestra aleatoria reproducible de máximo
# 5000 casos válidos por variable.
#
# También se reporta Anderson-Darling, útil como contraste adicional.
###############################################################

set.seed(123)

normalidad_variable <- function(base, variable){
  
  x <- as.numeric(base[[variable]])
  x <- x[!is.na(x)]
  
  if(length(x) < 8){
    return(
      tibble::tibble(
        variable = variable,
        n_validos = length(x),
        shapiro_w = NA_real_,
        shapiro_p = NA_real_,
        anderson_darling_a = NA_real_,
        anderson_darling_p = NA_real_,
        decision_5pct = "Muestra insuficiente"
      )
    )
  }
  
  x_shapiro <- if(length(x) > 5000){
    sample(x, 5000)
  } else {
    x
  }
  
  prueba_shapiro <- shapiro.test(x_shapiro)
  prueba_ad <- nortest::ad.test(x)
  
  tibble::tibble(
    variable = variable,
    n_validos = length(x),
    shapiro_w = as.numeric(prueba_shapiro$statistic),
    shapiro_p = as.numeric(prueba_shapiro$p.value),
    anderson_darling_a = as.numeric(prueba_ad$statistic),
    anderson_darling_p = as.numeric(prueba_ad$p.value),
    decision_5pct = dplyr::case_when(
      shapiro_p < 0.05 ~ "Se rechaza normalidad",
      shapiro_p >= 0.05 ~ "No se rechaza normalidad",
      TRUE ~ "No evaluable"
    )
  )
}

analisis_normalidad <- purrr::map_dfr(
  variables_numericas_analisis,
  ~ normalidad_variable(
    base = base_modelamiento_inicial,
    variable = .x
  )
)

print(analisis_normalidad, n = 100)

readr::write_csv(
  analisis_normalidad,
  "outputs/diagnostico/22_pruebas_normalidad_variables_numericas.csv"
)


###############################################################
# 9.8 Tablas de frecuencia para variables categóricas
###############################################################

frecuencia_variable <- function(base, variable){
  
  base %>%
    dplyr::count(.data[[variable]], name = "n") %>%
    dplyr::mutate(
      variable = variable,
      porcentaje = round(n / sum(n) * 100, 2)
    ) %>%
    dplyr::rename(categoria = .data[[variable]]) %>%
    dplyr::select(variable, categoria, n, porcentaje)
}

variables_categoricas_analisis <- base_modelamiento_inicial %>%
  dplyr::select(where(~ is.factor(.x) | is.character(.x))) %>%
  names()

analisis_univariado_categoricas <- purrr::map_dfr(
  variables_categoricas_analisis,
  ~ frecuencia_variable(
    base = base_modelamiento_inicial,
    variable = .x
  )
)

print(analisis_univariado_categoricas, n = 200)

readr::write_csv(
  analisis_univariado_categoricas,
  "outputs/diagnostico/23_analisis_univariado_variables_categoricas.csv"
)


###############################################################
# 9.9 Gráficos univariados de variables numéricas
###############################################################

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)

for(v in variables_numericas_analisis){
  
  grafico_hist <- ggplot(
    base_modelamiento_inicial,
    aes(x = .data[[v]])
  ) +
    geom_histogram(bins = 30, na.rm = TRUE) +
    labs(
      title = paste("Histograma de", v),
      x = v,
      y = "Frecuencia"
    ) +
    theme_minimal()
  
  ggsave(
    filename = paste0("outputs/figures/histograma_", v, ".png"),
    plot = grafico_hist,
    width = 8,
    height = 5,
    dpi = 300
  )
  
  grafico_box <- ggplot(
    base_modelamiento_inicial,
    aes(y = .data[[v]])
  ) +
    geom_boxplot(na.rm = TRUE) +
    labs(
      title = paste("Diagrama de caja de", v),
      y = v
    ) +
    theme_minimal()
  
  ggsave(
    filename = paste0("outputs/figures/boxplot_", v, ".png"),
    plot = grafico_box,
    width = 6,
    height = 5,
    dpi = 300
  )
}


###############################################################
# 9.10 Correlaciones preliminares entre variables numéricas
###############################################################

matriz_correlaciones <- base_modelamiento_inicial %>%
  dplyr::select(where(is.numeric)) %>%
  stats::cor(
    use = "pairwise.complete.obs",
    method = "pearson"
  )

print(round(matriz_correlaciones, 3))

readr::write_csv(
  as.data.frame(matriz_correlaciones) %>%
    tibble::rownames_to_column("variable"),
  "outputs/diagnostico/24_matriz_correlaciones_pearson.csv"
)


###############################################################
# 9.11 Regresiones simples entre cada variable explicativa
#      y la variable dependiente principal
#
# Variable dependiente:
# sedentarismo_min_w99
#
# Estimación:
# lm(Y ~ X)
#
# Nota:
# Para variables categóricas, R genera automáticamente variables
# indicadoras respecto a una categoría de referencia.
###############################################################

estimar_regresion_simple <- function(base, y, x){
  
  formula_modelo <- as.formula(
    paste(y, "~", x)
  )
  
  base_tmp <- base %>%
    dplyr::select(
      dplyr::all_of(c(y, x))
    ) %>%
    tidyr::drop_na()
  
  if(nrow(base_tmp) < 30){
    return(
      tibble::tibble(
        variable_explicativa = x,
        n = nrow(base_tmp),
        termino = NA_character_,
        estimacion = NA_real_,
        error_estandar = NA_real_,
        estadistico_t = NA_real_,
        p_valor = NA_real_,
        r_cuadrado = NA_real_,
        r_cuadrado_ajustado = NA_real_,
        f_estadistico = NA_real_,
        f_p_valor = NA_real_,
        observacion = "Muestra insuficiente"
      )
    )
  }
  
  modelo <- lm(
    formula_modelo,
    data = base_tmp
  )
  
  resumen_modelo <- summary(modelo)
  glance_modelo <- broom::glance(modelo)
  tidy_modelo <- broom::tidy(modelo)
  
  f_est <- ifelse(
    is.null(resumen_modelo$fstatistic),
    NA_real_,
    as.numeric(resumen_modelo$fstatistic[1])
  )
  
  f_p <- ifelse(
    is.null(resumen_modelo$fstatistic),
    NA_real_,
    pf(
      resumen_modelo$fstatistic[1],
      resumen_modelo$fstatistic[2],
      resumen_modelo$fstatistic[3],
      lower.tail = FALSE
    )
  )
  
  tidy_modelo %>%
    dplyr::mutate(
      variable_explicativa = x,
      n = nrow(base_tmp),
      r_cuadrado = glance_modelo$r.squared,
      r_cuadrado_ajustado = glance_modelo$adj.r.squared,
      f_estadistico = f_est,
      f_p_valor = f_p,
      observacion = "Modelo estimado"
    ) %>%
    dplyr::rename(
      termino = term,
      estimacion = estimate,
      error_estandar = std.error,
      estadistico_t = statistic,
      p_valor = p.value
    ) %>%
    dplyr::select(
      variable_explicativa,
      n,
      termino,
      estimacion,
      error_estandar,
      estadistico_t,
      p_valor,
      r_cuadrado,
      r_cuadrado_ajustado,
      f_estadistico,
      f_p_valor,
      observacion
    )
}

regresiones_simples <- purrr::map_dfr(
  variables_explicativas,
  ~ estimar_regresion_simple(
    base = base_modelamiento_inicial,
    y = variable_dependiente,
    x = .x
  )
)

print(regresiones_simples, n = 300)

readr::write_csv(
  regresiones_simples,
  "outputs/diagnostico/25_regresiones_simples_y_vs_x.csv"
)


###############################################################
# 9.12 Resumen sintético de regresiones simples por variable
###############################################################

resumen_regresiones_simples <- regresiones_simples %>%
  dplyr::filter(termino != "(Intercept)") %>%
  dplyr::group_by(variable_explicativa) %>%
  dplyr::summarise(
    n = dplyr::first(n),
    r_cuadrado = dplyr::first(r_cuadrado),
    r_cuadrado_ajustado = dplyr::first(r_cuadrado_ajustado),
    f_estadistico = dplyr::first(f_estadistico),
    f_p_valor = dplyr::first(f_p_valor),
    n_coeficientes_no_intercepto = dplyr::n(),
    n_coeficientes_significativos_5pct = sum(p_valor < 0.05, na.rm = TRUE),
    menor_p_valor = min(p_valor, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::arrange(f_p_valor)

print(resumen_regresiones_simples, n = 100)

readr::write_csv(
  resumen_regresiones_simples,
  "outputs/diagnostico/26_resumen_regresiones_simples.csv"
)



###############################################################
# 9.12B Diagnóstico formal de valores perdidos y atípicos
###############################################################

diagnostico_perdidos_atipicos <- function(base, variable){
  
  x <- as.numeric(base[[variable]])
  x_no_na <- x[!is.na(x)]
  
  if(length(x_no_na) < 10){
    return(
      tibble::tibble(
        variable = variable,
        n_total = length(x),
        n_validos = sum(!is.na(x)),
        n_perdidos = sum(is.na(x)),
        pct_perdidos = round(mean(is.na(x)) * 100, 2),
        q1 = NA_real_,
        q3 = NA_real_,
        iqr = NA_real_,
        limite_inferior_iqr = NA_real_,
        limite_superior_iqr = NA_real_,
        n_atipicos_iqr = NA_integer_,
        pct_atipicos_iqr = NA_real_,
        n_extremos_p1_p99 = NA_integer_,
        pct_extremos_p1_p99 = NA_real_,
        minimo = NA_real_,
        maximo = NA_real_,
        decision_preliminar = "Muestra insuficiente"
      )
    )
  }
  
  q1 <- quantile(x_no_na, 0.25, na.rm = TRUE)
  q3 <- quantile(x_no_na, 0.75, na.rm = TRUE)
  iqr <- IQR(x_no_na, na.rm = TRUE)
  
  lim_inf <- q1 - 1.5 * iqr
  lim_sup <- q3 + 1.5 * iqr
  
  p01 <- quantile(x_no_na, 0.01, na.rm = TRUE)
  p99 <- quantile(x_no_na, 0.99, na.rm = TRUE)
  
  n_atipicos <- sum(x_no_na < lim_inf | x_no_na > lim_sup)
  n_extremos <- sum(x_no_na < p01 | x_no_na > p99)
  
  pct_perdidos <- round(mean(is.na(x)) * 100, 2)
  pct_atipicos <- round(n_atipicos / length(x_no_na) * 100, 2)
  pct_extremos <- round(n_extremos / length(x_no_na) * 100, 2)
  
  decision <- dplyr::case_when(
    variable == "sedentarismo_min_w99" ~
      "Mantener como Y principal; ya fue winsorizada al p99.",
    
    variable == "log_af_total_min_sem" ~
      "Mantener; transformación logarítmica reduce asimetría.",
    
    variable == "log_ingreso_pc" ~
      "Mantener; transformación logarítmica reduce asimetría del ingreso.",
    
    variable == "horas_trabajo" & pct_perdidos > 30 ~
      "No incluir en modelo principal; usar en sensibilidad por pérdida muestral.",
    
    pct_perdidos > 40 ~
      "Usar con cautela por alta proporción de valores perdidos.",
    
    pct_atipicos > 10 ~
      "Revisar posible transformación o análisis de sensibilidad.",
    
    TRUE ~
      "Mantener para análisis principal o controles."
  )
  
  tibble::tibble(
    variable = variable,
    n_total = length(x),
    n_validos = sum(!is.na(x)),
    n_perdidos = sum(is.na(x)),
    pct_perdidos = pct_perdidos,
    q1 = as.numeric(q1),
    q3 = as.numeric(q3),
    iqr = as.numeric(iqr),
    limite_inferior_iqr = as.numeric(lim_inf),
    limite_superior_iqr = as.numeric(lim_sup),
    n_atipicos_iqr = n_atipicos,
    pct_atipicos_iqr = pct_atipicos,
    p01 = as.numeric(p01),
    p99 = as.numeric(p99),
    n_extremos_p1_p99 = n_extremos,
    pct_extremos_p1_p99 = pct_extremos,
    minimo = min(x_no_na, na.rm = TRUE),
    maximo = max(x_no_na, na.rm = TRUE),
    decision_preliminar = decision
  )
}

diagnostico_valores_numericos <- purrr::map_dfr(
  variables_numericas_analisis,
  ~ diagnostico_perdidos_atipicos(
    base = base_modelamiento_inicial,
    variable = .x
  )
)

print(diagnostico_valores_numericos, n = 100)

readr::write_csv(
  diagnostico_valores_numericos,
  "outputs/diagnostico/26B_diagnostico_perdidos_atipicos_numericas.csv"
)

###############################################################
# 9.12C Diagnóstico de valores perdidos y categorías poco frecuentes
###############################################################

diagnostico_categoricas <- function(base, variable){
  
  tabla <- base %>%
    dplyr::count(.data[[variable]], name = "n") %>%
    dplyr::mutate(
      variable = variable,
      porcentaje = round(n / sum(n) * 100, 2),
      es_na = is.na(.data[[variable]])
    )
  
  n_total <- nrow(base)
  n_perdidos <- sum(is.na(base[[variable]]))
  pct_perdidos <- round(n_perdidos / n_total * 100, 2)
  n_categorias <- dplyr::n_distinct(base[[variable]], na.rm = TRUE)
  max_porcentaje <- max(tabla$porcentaje, na.rm = TRUE)
  n_categorias_menores_1pct <- sum(tabla$porcentaje < 1, na.rm = TRUE)
  
  decision <- dplyr::case_when(
    pct_perdidos > 30 ~
      "Usar con cautela por alta proporción de valores perdidos.",
    n_categorias_menores_1pct > 0 ~
      "Revisar categorías poco frecuentes; podrían agruparse si afectan estimación.",
    max_porcentaje > 90 ~
      "Baja variabilidad; revisar utilidad como regresor.",
    TRUE ~
      "Mantener como variable categórica de control."
  )
  
  tibble::tibble(
    variable = variable,
    n_total = n_total,
    n_perdidos = n_perdidos,
    pct_perdidos = pct_perdidos,
    n_categorias = n_categorias,
    categoria_mas_frecuente_pct = max_porcentaje,
    n_categorias_menores_1pct = n_categorias_menores_1pct,
    decision_preliminar = decision
  )
}

diagnostico_valores_categoricos <- purrr::map_dfr(
  variables_categoricas_analisis,
  ~ diagnostico_categoricas(
    base = base_modelamiento_inicial,
    variable = .x
  )
)

print(diagnostico_valores_categoricos, n = 100)

readr::write_csv(
  diagnostico_valores_categoricos,
  "outputs/diagnostico/26C_diagnostico_perdidos_categoricas.csv"
)


###############################################################
# 9.12D Agrupación de condición de actividad para modelamiento
###############################################################

base_modelamiento_inicial <- base_modelamiento_inicial %>%
  dplyr::mutate(
    condact_grupo = dplyr::case_when(
      stringr::str_detect(as.character(condact_cat), "Empleo Adecuado") ~
        "Empleo adecuado",
      
      stringr::str_detect(as.character(condact_cat), "Subempleo") |
        stringr::str_detect(as.character(condact_cat), "Otro empleo") |
        stringr::str_detect(as.character(condact_cat), "Empleo no remunerado") |
        stringr::str_detect(as.character(condact_cat), "Empleo no clasificado") ~
        "Empleo no pleno",
      
      stringr::str_detect(as.character(condact_cat), "Desempleo") ~
        "Desempleo",
      
      stringr::str_detect(as.character(condact_cat), "Población Económicamente Inactiva") ~
        "Inactividad económica",
      
      TRUE ~ NA_character_
    ),
    
    condact_grupo = factor(
      condact_grupo,
      levels = c(
        "Empleo adecuado",
        "Empleo no pleno",
        "Desempleo",
        "Inactividad económica"
      )
    )
  )

tabla_condact_grupo <- base_modelamiento_inicial %>%
  dplyr::count(condact_grupo, name = "n") %>%
  dplyr::mutate(
    porcentaje = round(n / sum(n) * 100, 2)
  )

print(tabla_condact_grupo)

readr::write_csv(
  tabla_condact_grupo,
  "outputs/diagnostico/26D_frecuencia_condact_grupo.csv"
)

###############################################################
# 9.12E Actualizar base de casos completos para modelos
#       con condición de actividad agrupada
###############################################################

variables_explicativas_modelo_principal <- c(
  "log_af_total_min_sem",
  "edad",
  "edad2",
  "sexo",
  "area_res",
  "educacion",
  "log_ingreso_pc",
  "pobreza_bin",
  "condact_grupo"
)

variables_modelo_principal <- c(
  variable_dependiente,
  variables_explicativas_modelo_principal
)

base_modelo_completo <- base_modelamiento_inicial %>%
  dplyr::select(
    dplyr::all_of(variables_modelo_principal)
  ) %>%
  tidyr::drop_na() %>%
  dplyr::mutate(
    sexo = droplevels(sexo),
    area_res = droplevels(area_res),
    educacion = droplevels(educacion),
    pobreza_bin = droplevels(pobreza_bin),
    condact_grupo = droplevels(condact_grupo)
  )

dim(base_modelo_completo)

resumen_muestra_modelo_actualizada <- tibble::tibble(
  indicador = c(
    "Base mayores de edad",
    "Base inicial de modelamiento",
    "Base completa con condact_grupo"
  ),
  n = c(
    nrow(datos_analiticos_mayores),
    nrow(base_modelamiento_inicial),
    nrow(base_modelo_completo)
  )
)

print(resumen_muestra_modelo_actualizada)

readr::write_csv(
  resumen_muestra_modelo_actualizada,
  "outputs/diagnostico/26E_resumen_muestra_modelo_actualizada.csv"
)

saveRDS(
  base_modelo_completo,
  "data/processed/04_base_modelo_completo_vari_2025.rds"
)

readr::write_csv(
  base_modelo_completo,
  "data/processed/04_base_modelo_completo_vari_2025.csv"
)


###############################################################
# 9.13 Preparación de tres modelos anidados para el Paso 10
###############################################################

especificaciones_modelos <- tibble::tibble(
  modelo = c(
    "Modelo 1",
    "Modelo 2",
    "Modelo 3",
    "Modelo 4 sensibilidad"
  ),
  
  tipo = c(
    "Regresión lineal simple",
    "Regresión lineal múltiple básica",
    "Regresión lineal múltiple ampliada",
    "Regresión lineal múltiple con restricción laboral"
  ),
  
  formula = c(
    "sedentarismo_min_w99 ~ log_af_total_min_sem",
    
    "sedentarismo_min_w99 ~ log_af_total_min_sem + edad + edad2 + sexo + area_res",
    
    "sedentarismo_min_w99 ~ log_af_total_min_sem + edad + edad2 + sexo + area_res + educacion + log_ingreso_pc + pobreza_bin + condact_grupo",
    
    "sedentarismo_min_w99 ~ log_af_total_min_sem + edad + edad2 + sexo + area_res + educacion + log_ingreso_pc + pobreza_bin + condact_grupo + horas_trabajo"
  ),
  
  justificacion = c(
    "Evalúa la asociación bivariada entre actividad física total semanal y sedentarismo diario winsorizado.",
    
    "Añade controles de ciclo de vida, género y territorio, consistentes con diferencias sociodemográficas en patrones de sedentarismo.",
    
    "Añade capital humano, condición socioeconómica y condición de actividad agrupada, en línea con economía de la salud, asignación del tiempo y restricciones socioeconómicas.",
    
    "Evalúa sensibilidad al incorporar horas de trabajo como proxy directa de restricción temporal, reconociendo que esta variable reduce el tamaño muestral."
  ),
  
  decision_modelamiento = c(
    "Modelo base.",
    "Modelo intermedio.",
    "Modelo principal.",
    "Modelo de sensibilidad; no principal por pérdida de datos en horas_trabajo."
  )
)

print(especificaciones_modelos)

readr::write_csv(
  especificaciones_modelos,
  "outputs/diagnostico/27_especificaciones_modelos_anidados.csv"
)

###############################################################
# 9.14 Mensaje final
###############################################################

cat("\n============================================================\n")
cat("PASO 9 FINALIZADO\n")
cat("Se construyó la base inicial de modelamiento.\n")
cat("Se ejecutó análisis univariado de variables numéricas y categóricas.\n")
cat("Se calcularon tendencia central, dispersión, asimetría y curtosis.\n")
cat("Se aplicaron pruebas de normalidad para variables numéricas.\n")
cat("Se evaluaron valores perdidos, atípicos y categorías poco frecuentes.\n")
cat("Se estimaron regresiones simples entre cada explicativa y sedentarismo_min_w99.\n")
cat("Se construyó condact_grupo como control laboral agregado.\n")
cat("Se documentaron las especificaciones para el Paso 10.\n")
cat("============================================================\n")
