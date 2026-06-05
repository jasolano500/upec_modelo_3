###############################################################
# PROYECTO:
# Réplica adaptada de Vári et al. (2025)
# Actividad física, sedentarismo y factores sociodemográficos
#
# SCRIPT:
# 10_modelos_lineales_anidados_diagnostico.R
#
# PASO 10:
# Estimación de modelos lineales anidados y diagnóstico
# econométrico
###############################################################


###############################################################
# 10.1 Paquetes requeridos
###############################################################

paquetes <- c(
  "dplyr",
  "readr",
  "tibble",
  "tidyr",
  "purrr",
  "stringr",
  "broom",
  "modelsummary",
  "car",
  "lmtest",
  "sandwich",
  "ggplot2",
  "performance",
  "see"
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
library(modelsummary)
library(car)
library(lmtest)
library(sandwich)
library(ggplot2)
library(performance)
library(see)


###############################################################
# 10.2 Crear carpetas de salida
###############################################################

dir.create("outputs/modelos", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/diagnostico_modelos", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/figures/modelos", showWarnings = FALSE, recursive = TRUE)
dir.create("models", showWarnings = FALSE, recursive = TRUE)


###############################################################
# 10.3 Cargar base principal de modelamiento
###############################################################

base_modelo_completo <- readRDS(
  "data/processed/04_base_modelo_completo_vari_2025.rds"
)

dim(base_modelo_completo)
str(base_modelo_completo)


###############################################################
# 10.4 Verificar variables requeridas para modelos principales
###############################################################

variables_requeridas_modelo <- c(
  "sedentarismo_min_w99",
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

variables_faltantes <- setdiff(
  variables_requeridas_modelo,
  names(base_modelo_completo)
)

if(length(variables_faltantes) > 0){
  stop(
    paste(
      "Faltan variables en base_modelo_completo:",
      paste(variables_faltantes, collapse = ", ")
    )
  )
}

base_modelo_completo <- base_modelo_completo %>%
  dplyr::mutate(
    sexo = droplevels(sexo),
    area_res = droplevels(area_res),
    educacion = droplevels(educacion),
    pobreza_bin = droplevels(pobreza_bin),
    condact_grupo = droplevels(condact_grupo)
  )

summary(base_modelo_completo)

###############################################################
# 10.4B Centrado de edad para término cuadrático
###############################################################

media_edad_modelo <- mean(
  base_modelo_completo$edad,
  na.rm = TRUE
)

base_modelo_completo <- base_modelo_completo %>%
  dplyr::mutate(
    edad_c = edad - media_edad_modelo,
    edad_c2 = edad_c^2
  )

summary(
  base_modelo_completo %>%
    dplyr::select(edad, edad_c, edad_c2)
)

readr::write_csv(
  tibble::tibble(
    indicador = c("Media de edad usada para centrar", "N modelo principal"),
    valor = c(media_edad_modelo, nrow(base_modelo_completo))
  ),
  "outputs/diagnostico_modelos/00_centrado_edad_modelo.csv"
)


###############################################################
# 10.5 Estimación de modelos lineales anidados
#      con edad centrada y término cuadrático centrado
###############################################################

modelo_1 <- lm(
  sedentarismo_min_w99 ~ log_af_total_min_sem,
  data = base_modelo_completo
)

modelo_2 <- lm(
  sedentarismo_min_w99 ~ log_af_total_min_sem +
    edad_c + edad_c2 + sexo + area_res,
  data = base_modelo_completo
)

modelo_3 <- lm(
  sedentarismo_min_w99 ~ log_af_total_min_sem +
    edad_c + edad_c2 + sexo + area_res +
    educacion + log_ingreso_pc + pobreza_bin +
    condact_grupo,
  data = base_modelo_completo
)

summary(modelo_1)
summary(modelo_2)
summary(modelo_3)


###############################################################
# 10.6 Comparación de modelos anidados mediante prueba F
###############################################################

comparacion_anova_modelos <- anova(
  modelo_1,
  modelo_2,
  modelo_3
)

print(comparacion_anova_modelos)

comparacion_anova_modelos_df <- broom::tidy(comparacion_anova_modelos)

readr::write_csv(
  comparacion_anova_modelos_df,
  "outputs/modelos/01_comparacion_anova_modelos_anidados.csv"
)


###############################################################
# 10.7 Indicadores globales de ajuste
###############################################################

ajuste_modelos <- bind_rows(
  broom::glance(modelo_1) %>% mutate(modelo = "Modelo 1"),
  broom::glance(modelo_2) %>% mutate(modelo = "Modelo 2"),
  broom::glance(modelo_3) %>% mutate(modelo = "Modelo 3")
) %>%
  dplyr::select(
    modelo,
    nobs,
    r.squared,
    adj.r.squared,
    sigma,
    statistic,
    p.value,
    AIC,
    BIC,
    df,
    df.residual
  )

print(ajuste_modelos)

readr::write_csv(
  ajuste_modelos,
  "outputs/modelos/02_indicadores_ajuste_modelos.csv"
)


###############################################################
# 10.8 Coeficientes clásicos de los modelos
###############################################################

coeficientes_clasicos <- bind_rows(
  broom::tidy(modelo_1, conf.int = TRUE) %>% mutate(modelo = "Modelo 1"),
  broom::tidy(modelo_2, conf.int = TRUE) %>% mutate(modelo = "Modelo 2"),
  broom::tidy(modelo_3, conf.int = TRUE) %>% mutate(modelo = "Modelo 3")
) %>%
  dplyr::select(
    modelo,
    term,
    estimate,
    std.error,
    statistic,
    p.value,
    conf.low,
    conf.high
  )

print(coeficientes_clasicos, n = 200)

readr::write_csv(
  coeficientes_clasicos,
  "outputs/modelos/03_coeficientes_clasicos_modelos.csv"
)


###############################################################
# 10.9 Errores estándar robustos a heterocedasticidad
#      HC1 y HC3
###############################################################

extraer_coef_robustos <- function(modelo, nombre_modelo, tipo = "HC3"){
  
  matriz_vcov <- sandwich::vcovHC(modelo, type = tipo)
  
  prueba <- lmtest::coeftest(
    modelo,
    vcov. = matriz_vcov
  )
  
  broom::tidy(prueba) %>%
    dplyr::mutate(
      modelo = nombre_modelo,
      vcov = tipo
    ) %>%
    dplyr::select(
      modelo,
      vcov,
      term,
      estimate,
      std.error,
      statistic,
      p.value
    )
}

coeficientes_robustos <- bind_rows(
  extraer_coef_robustos(modelo_1, "Modelo 1", "HC1"),
  extraer_coef_robustos(modelo_2, "Modelo 2", "HC1"),
  extraer_coef_robustos(modelo_3, "Modelo 3", "HC1"),
  extraer_coef_robustos(modelo_1, "Modelo 1", "HC3"),
  extraer_coef_robustos(modelo_2, "Modelo 2", "HC3"),
  extraer_coef_robustos(modelo_3, "Modelo 3", "HC3")
)

print(coeficientes_robustos, n = 300)

readr::write_csv(
  coeficientes_robustos,
  "outputs/modelos/04_coeficientes_robustos_HC1_HC3.csv"
)


###############################################################
# 10.10 Tabla comparativa de modelos
###############################################################

modelsummary::modelsummary(
  list(
    "Modelo 1" = modelo_1,
    "Modelo 2" = modelo_2,
    "Modelo 3" = modelo_3
  ),
  output = "outputs/modelos/05_tabla_modelos_clasicos.html",
  statistic = "std.error",
  stars = TRUE,
  gof_map = c("nobs", "r.squared", "adj.r.squared", "AIC", "BIC")
)

modelsummary::modelsummary(
  list(
    "Modelo 1" = modelo_1,
    "Modelo 2" = modelo_2,
    "Modelo 3" = modelo_3
  ),
  vcov = list(
    sandwich::vcovHC(modelo_1, type = "HC3"),
    sandwich::vcovHC(modelo_2, type = "HC3"),
    sandwich::vcovHC(modelo_3, type = "HC3")
  ),
  output = "outputs/modelos/06_tabla_modelos_robustos_HC3.html",
  statistic = "std.error",
  stars = TRUE,
  gof_map = c("nobs", "r.squared", "adj.r.squared", "AIC", "BIC")
)


###############################################################
# 10.11 Diagnóstico de multicolinealidad
###############################################################

vif_modelo_2 <- car::vif(modelo_2)
vif_modelo_3 <- car::vif(modelo_3)

print(vif_modelo_2)
print(vif_modelo_3)

guardar_vif <- function(vif_obj, nombre_modelo){
  
  if(is.matrix(vif_obj)){
    salida <- as.data.frame(vif_obj) %>%
      tibble::rownames_to_column("variable") %>%
      dplyr::mutate(
        modelo = nombre_modelo,
        gvif_ajustado = GVIF^(1 / (2 * Df))
      )
  } else {
    salida <- tibble::tibble(
      variable = names(vif_obj),
      GVIF = as.numeric(vif_obj),
      Df = 1,
      modelo = nombre_modelo,
      gvif_ajustado = as.numeric(vif_obj)
    )
  }
  
  salida %>%
    dplyr::select(
      modelo,
      variable,
      dplyr::everything()
    )
}

tabla_vif <- bind_rows(
  guardar_vif(vif_modelo_2, "Modelo 2"),
  guardar_vif(vif_modelo_3, "Modelo 3")
)

print(tabla_vif)

readr::write_csv(
  tabla_vif,
  "outputs/diagnostico_modelos/07_vif_modelos.csv"
)


###############################################################
# 10.12 Pruebas de heterocedasticidad
###############################################################

pruebas_heterocedasticidad <- tibble::tibble(
  modelo = c("Modelo 1", "Modelo 2", "Modelo 3"),
  bp_statistic = c(
    lmtest::bptest(modelo_1)$statistic,
    lmtest::bptest(modelo_2)$statistic,
    lmtest::bptest(modelo_3)$statistic
  ),
  bp_p_value = c(
    lmtest::bptest(modelo_1)$p.value,
    lmtest::bptest(modelo_2)$p.value,
    lmtest::bptest(modelo_3)$p.value
  )
) %>%
  dplyr::mutate(
    decision_5pct = dplyr::case_when(
      bp_p_value < 0.05 ~ "Se rechaza homocedasticidad",
      bp_p_value >= 0.05 ~ "No se rechaza homocedasticidad",
      TRUE ~ "No evaluable"
    )
  )

print(pruebas_heterocedasticidad)

readr::write_csv(
  pruebas_heterocedasticidad,
  "outputs/diagnostico_modelos/08_pruebas_heterocedasticidad_bp.csv"
)


###############################################################
# 10.13 Diagnóstico de residuos del modelo principal
###############################################################

residuos_modelo_3 <- tibble::tibble(
  fitted = fitted(modelo_3),
  resid = resid(modelo_3),
  resid_estandarizados = rstandard(modelo_3),
  resid_studentizados = rstudent(modelo_3),
  leverage = hatvalues(modelo_3),
  cooks_distance = cooks.distance(modelo_3)
)

resumen_residuos_modelo_3 <- residuos_modelo_3 %>%
  dplyr::summarise(
    n = n(),
    media_resid = mean(resid, na.rm = TRUE),
    sd_resid = sd(resid, na.rm = TRUE),
    min_resid = min(resid, na.rm = TRUE),
    p25_resid = quantile(resid, 0.25, na.rm = TRUE),
    mediana_resid = median(resid, na.rm = TRUE),
    p75_resid = quantile(resid, 0.75, na.rm = TRUE),
    max_resid = max(resid, na.rm = TRUE),
    media_resid_est = mean(resid_estandarizados, na.rm = TRUE),
    sd_resid_est = sd(resid_estandarizados, na.rm = TRUE),
    min_resid_est = min(resid_estandarizados, na.rm = TRUE),
    max_resid_est = max(resid_estandarizados, na.rm = TRUE)
  )

print(resumen_residuos_modelo_3)

readr::write_csv(
  resumen_residuos_modelo_3,
  "outputs/diagnostico_modelos/09_resumen_residuos_modelo_3.csv"
)

readr::write_csv(
  residuos_modelo_3,
  "outputs/diagnostico_modelos/10_residuos_influencia_modelo_3.csv"
)


###############################################################
# 10.14 Normalidad de residuos del modelo principal
###############################################################

set.seed(123)

resid_m3 <- resid(modelo_3)

resid_m3_shapiro <- if(length(resid_m3) > 5000){
  sample(resid_m3, 5000)
} else {
  resid_m3
}

prueba_normalidad_residuos <- tibble::tibble(
  modelo = "Modelo 3",
  n_residuos = length(resid_m3),
  shapiro_w = as.numeric(shapiro.test(resid_m3_shapiro)$statistic),
  shapiro_p = as.numeric(shapiro.test(resid_m3_shapiro)$p.value),
  decision_shapiro_5pct = dplyr::case_when(
    shapiro_p < 0.05 ~ "Se rechaza normalidad",
    shapiro_p >= 0.05 ~ "No se rechaza normalidad",
    TRUE ~ "No evaluable"
  )
)

print(prueba_normalidad_residuos)

readr::write_csv(
  prueba_normalidad_residuos,
  "outputs/diagnostico_modelos/11_normalidad_residuos_modelo_3.csv"
)


###############################################################
# 10.15 Observaciones influyentes del modelo principal
###############################################################

n_m3 <- nobs(modelo_3)
k_m3 <- length(coef(modelo_3))

umbral_cook <- 4 / n_m3
umbral_leverage <- 2 * k_m3 / n_m3

diagnostico_influencia <- residuos_modelo_3 %>%
  dplyr::mutate(
    id_modelo = dplyr::row_number(),
    influyente_cook = cooks_distance > umbral_cook,
    leverage_alto = leverage > umbral_leverage,
    residuo_extremo = abs(resid_studentizados) > 3
  )

resumen_influencia <- diagnostico_influencia %>%
  dplyr::summarise(
    n = n(),
    umbral_cook = umbral_cook,
    umbral_leverage = umbral_leverage,
    n_cook_alto = sum(influyente_cook, na.rm = TRUE),
    pct_cook_alto = round(n_cook_alto / n * 100, 2),
    n_leverage_alto = sum(leverage_alto, na.rm = TRUE),
    pct_leverage_alto = round(n_leverage_alto / n * 100, 2),
    n_residuo_extremo = sum(residuo_extremo, na.rm = TRUE),
    pct_residuo_extremo = round(n_residuo_extremo / n * 100, 2)
  )

print(resumen_influencia)

readr::write_csv(
  resumen_influencia,
  "outputs/diagnostico_modelos/12_resumen_influencia_modelo_3.csv"
)

observaciones_influyentes <- diagnostico_influencia %>%
  dplyr::filter(
    influyente_cook | leverage_alto | residuo_extremo
  ) %>%
  dplyr::arrange(
    dplyr::desc(cooks_distance)
  )

print(observaciones_influyentes, n = 50)

readr::write_csv(
  observaciones_influyentes,
  "outputs/diagnostico_modelos/13_observaciones_influyentes_modelo_3.csv"
)

###############################################################
# 10.15A Prueba Bonferroni para observaciones atípicas
###############################################################

prueba_outliers_bonferroni <- car::outlierTest(
  modelo_3,
  cutoff = Inf,
  n.max = 50
)

print(prueba_outliers_bonferroni)

capture.output(
  prueba_outliers_bonferroni,
  file = "outputs/diagnostico_modelos/12A_outlier_test_bonferroni_modelo_3.txt"
)

###############################################################
# 10.15B Tabla operativa de residuos studentizados con Bonferroni
###############################################################

residuos_bonferroni <- tibble::tibble(
  id_modelo = seq_along(rstudent(modelo_3)),
  resid_studentizado = rstudent(modelo_3),
  p_no_ajustado = 2 * stats::pt(
    abs(rstudent(modelo_3)),
    df = df.residual(modelo_3),
    lower.tail = FALSE
  ),
  p_bonferroni = p.adjust(
    p_no_ajustado,
    method = "bonferroni"
  ),
  outlier_bonferroni_5pct = p_bonferroni < 0.05
) %>%
  dplyr::arrange(p_bonferroni)

print(residuos_bonferroni, n = 50)

readr::write_csv(
  residuos_bonferroni,
  "outputs/diagnostico_modelos/12B_residuos_bonferroni_modelo_3.csv"
)

###############################################################
# 10.15C Diagnóstico integrado de influencia del modelo principal
###############################################################

n_m3 <- nobs(modelo_3)
k_m3 <- length(coef(modelo_3))

umbral_cook <- 4 / n_m3
umbral_leverage <- 2 * k_m3 / n_m3

diagnostico_influencia <- residuos_modelo_3 %>%
  dplyr::mutate(
    id_modelo = dplyr::row_number(),
    influyente_cook = cooks_distance > umbral_cook,
    leverage_alto = leverage > umbral_leverage,
    residuo_extremo = abs(resid_studentizados) > 3
  ) %>%
  dplyr::left_join(
    residuos_bonferroni %>%
      dplyr::select(
        id_modelo,
        p_bonferroni,
        outlier_bonferroni_5pct
      ),
    by = "id_modelo"
  )

resumen_influencia <- diagnostico_influencia %>%
  dplyr::summarise(
    n = n(),
    umbral_cook = umbral_cook,
    umbral_leverage = umbral_leverage,
    n_cook_alto = sum(influyente_cook, na.rm = TRUE),
    pct_cook_alto = round(n_cook_alto / n * 100, 2),
    n_leverage_alto = sum(leverage_alto, na.rm = TRUE),
    pct_leverage_alto = round(n_leverage_alto / n * 100, 2),
    n_residuo_extremo = sum(residuo_extremo, na.rm = TRUE),
    pct_residuo_extremo = round(n_residuo_extremo / n * 100, 2),
    n_outlier_bonferroni = sum(outlier_bonferroni_5pct, na.rm = TRUE),
    pct_outlier_bonferroni = round(n_outlier_bonferroni / n * 100, 2)
  )

print(resumen_influencia)

readr::write_csv(
  resumen_influencia,
  "outputs/diagnostico_modelos/12C_resumen_influencia_modelo_3.csv"
)

observaciones_influyentes <- diagnostico_influencia %>%
  dplyr::filter(
    influyente_cook |
      leverage_alto |
      residuo_extremo |
      outlier_bonferroni_5pct
  ) %>%
  dplyr::arrange(
    dplyr::desc(cooks_distance)
  )

print(observaciones_influyentes, n = 50)

readr::write_csv(
  observaciones_influyentes,
  "outputs/diagnostico_modelos/13_observaciones_influyentes_modelo_3.csv"
)

###############################################################
# 10.15D Prueba RESET de Ramsey para especificación funcional
###############################################################

reset_modelo_1 <- lmtest::resettest(
  modelo_1,
  power = 2:3,
  type = "fitted"
)

reset_modelo_2 <- lmtest::resettest(
  modelo_2,
  power = 2:3,
  type = "fitted"
)

reset_modelo_3 <- lmtest::resettest(
  modelo_3,
  power = 2:3,
  type = "fitted"
)

print(reset_modelo_1)
print(reset_modelo_2)
print(reset_modelo_3)

tabla_reset <- tibble::tibble(
  modelo = c("Modelo 1", "Modelo 2", "Modelo 3"),
  statistic = c(
    as.numeric(reset_modelo_1$statistic),
    as.numeric(reset_modelo_2$statistic),
    as.numeric(reset_modelo_3$statistic)
  ),
  p_value = c(
    as.numeric(reset_modelo_1$p.value),
    as.numeric(reset_modelo_2$p.value),
    as.numeric(reset_modelo_3$p.value)
  ),
  decision_5pct = dplyr::case_when(
    p_value < 0.05 ~ "Evidencia de posible mala especificación funcional",
    p_value >= 0.05 ~ "No se detecta mala especificación funcional",
    TRUE ~ "No evaluable"
  )
)

print(tabla_reset)

readr::write_csv(
  tabla_reset,
  "outputs/diagnostico_modelos/14_reset_ramsey_modelos.csv"
)

###############################################################
# 10.15E Pruebas conjuntas robustas por bloques en Modelo 3
###############################################################

vcov_m3_hc3 <- sandwich::vcovHC(
  modelo_3,
  type = "HC3"
)

# Bloque sociodemográfico básico
wald_bloque_sociodemografico <- car::linearHypothesis(
  modelo_3,
  c(
    "edad_c = 0",
    "edad_c2 = 0",
    "sexo Mujer = 0",
    "area_res Rural = 0"
  ),
  vcov. = vcov_m3_hc3,
  test = "F"
)

# Bloque educativo
wald_bloque_educacion <- car::linearHypothesis(
  modelo_3,
  c(
    "educacionCentro de Alfabetización = 0",
    "educacionEducación Básica = 0",
    "educacionEducación Media/Bachillerato = 0",
    "educacionSuperior = 0"
  ),
  vcov. = vcov_m3_hc3,
  test = "F"
)

# Bloque socioeconómico
wald_bloque_socioeconomico <- car::linearHypothesis(
  modelo_3,
  c(
    "log_ingreso_pc = 0",
    "pobreza_binPOBRE = 0"
  ),
  vcov. = vcov_m3_hc3,
  test = "F"
)

# Bloque condición de actividad
wald_bloque_condact <- car::linearHypothesis(
  modelo_3,
  c(
    "condact_grupoEmpleo no pleno = 0",
    "condact_grupoDesempleo = 0",
    "condact_grupoInactividad económica = 0"
  ),
  vcov. = vcov_m3_hc3,
  test = "F"
)

print(wald_bloque_sociodemografico)
print(wald_bloque_educacion)
print(wald_bloque_socioeconomico)
print(wald_bloque_condact)

extraer_wald <- function(objeto, bloque){
  
  tibble::tibble(
    bloque = bloque,
    f_statistic = as.numeric(objeto$F[2]),
    p_value = as.numeric(objeto$`Pr(>F)`[2]),
    decision_5pct = dplyr::case_when(
      p_value < 0.05 ~ "Bloque significativo con errores robustos HC3",
      p_value >= 0.05 ~ "Bloque no significativo con errores robustos HC3",
      TRUE ~ "No evaluable"
    )
  )
}

tabla_wald_bloques <- dplyr::bind_rows(
  extraer_wald(wald_bloque_sociodemografico, "Sociodemográfico"),
  extraer_wald(wald_bloque_educacion, "Educación"),
  extraer_wald(wald_bloque_socioeconomico, "Socioeconómico"),
  extraer_wald(wald_bloque_condact, "Condición de actividad")
)

print(tabla_wald_bloques)

readr::write_csv(
  tabla_wald_bloques,
  "outputs/diagnostico_modelos/15_wald_robusto_bloques_modelo_3.csv"
)

###############################################################
# 10.15F Validación predictiva simple del Modelo 3
#        K-fold cross-validation manual
###############################################################

set.seed(123)

k_folds <- 5

base_cv <- base_modelo_completo %>%
  dplyr::mutate(
    fold = sample(
      rep(1:k_folds, length.out = dplyr::n())
    )
  )

resultados_cv <- purrr::map_dfr(
  1:k_folds,
  function(k){
    
    train <- base_cv %>%
      dplyr::filter(fold != k)
    
    test <- base_cv %>%
      dplyr::filter(fold == k)
    
    modelo_cv <- lm(
      sedentarismo_min_w99 ~ log_af_total_min_sem +
        edad_c + edad_c2 + sexo + area_res +
        educacion + log_ingreso_pc + pobreza_bin +
        condact_grupo,
      data = train
    )
    
    pred <- predict(
      modelo_cv,
      newdata = test
    )
    
    observado <- test$sedentarismo_min_w99
    
    tibble::tibble(
      fold = k,
      n_test = nrow(test),
      rmse = sqrt(mean((observado - pred)^2, na.rm = TRUE)),
      mae = mean(abs(observado - pred), na.rm = TRUE),
      r2_pred = 1 - sum((observado - pred)^2, na.rm = TRUE) /
        sum((observado - mean(observado, na.rm = TRUE))^2, na.rm = TRUE)
    )
  }
)

print(resultados_cv)

resumen_cv <- resultados_cv %>%
  dplyr::summarise(
    k_folds = dplyr::n(),
    rmse_medio = mean(rmse, na.rm = TRUE),
    rmse_sd = sd(rmse, na.rm = TRUE),
    mae_medio = mean(mae, na.rm = TRUE),
    mae_sd = sd(mae, na.rm = TRUE),
    r2_pred_medio = mean(r2_pred, na.rm = TRUE),
    r2_pred_sd = sd(r2_pred, na.rm = TRUE)
  )

print(resumen_cv)

readr::write_csv(
  resultados_cv,
  "outputs/diagnostico_modelos/16_validacion_cruzada_modelo_3_folds.csv"
)

readr::write_csv(
  resumen_cv,
  "outputs/diagnostico_modelos/17_validacion_cruzada_modelo_3_resumen.csv"
)

###############################################################
# 10.15G Modelo alternativo de especificación funcional
#        Respuesta diagnóstica al RESET de Ramsey
###############################################################

base_modelo_completo <- base_modelo_completo %>%
  dplyr::mutate(
    log_af_total_min_sem_2 = log_af_total_min_sem^2,
    log_ingreso_pc_2 = log_ingreso_pc^2
  )

modelo_3b_funcional <- lm(
  sedentarismo_min_w99 ~ log_af_total_min_sem +
    log_af_total_min_sem_2 +
    edad_c + edad_c2 + sexo + area_res +
    educacion + log_ingreso_pc + log_ingreso_pc_2 +
    pobreza_bin + condact_grupo,
  data = base_modelo_completo
)

summary(modelo_3b_funcional)

reset_modelo_3b <- lmtest::resettest(
  modelo_3b_funcional,
  power = 2:3,
  type = "fitted"
)

print(reset_modelo_3b)

coeficientes_modelo_3b_hc3 <- extraer_coef_robustos(
  modelo_3b_funcional,
  "Modelo 3B funcional",
  "HC3"
)

ajuste_modelo_3b <- broom::glance(modelo_3b_funcional) %>%
  dplyr::mutate(modelo = "Modelo 3B funcional") %>%
  dplyr::select(
    modelo,
    nobs,
    r.squared,
    adj.r.squared,
    sigma,
    statistic,
    p.value,
    AIC,
    BIC,
    df,
    df.residual
  )

comparacion_modelo_3_3b <- dplyr::bind_rows(
  broom::glance(modelo_3) %>%
    dplyr::mutate(modelo = "Modelo 3 principal"),
  broom::glance(modelo_3b_funcional) %>%
    dplyr::mutate(modelo = "Modelo 3B funcional")
) %>%
  dplyr::select(
    modelo,
    nobs,
    r.squared,
    adj.r.squared,
    sigma,
    AIC,
    BIC,
    df.residual
  )

print(ajuste_modelo_3b)
print(comparacion_modelo_3_3b)
print(coeficientes_modelo_3b_hc3, n = 100)

readr::write_csv(
  ajuste_modelo_3b,
  "outputs/modelos/19_ajuste_modelo_3b_funcional.csv"
)

readr::write_csv(
  coeficientes_modelo_3b_hc3,
  "outputs/modelos/20_coeficientes_modelo_3b_funcional_HC3.csv"
)

readr::write_csv(
  comparacion_modelo_3_3b,
  "outputs/modelos/21_comparacion_modelo_3_vs_3b.csv"
)

capture.output(
  reset_modelo_3b,
  file = "outputs/diagnostico_modelos/18_reset_modelo_3b_funcional.txt"
)

###############################################################
# 10.16 Gráficos diagnósticos del modelo principal
###############################################################

grafico_residuos_ajustados <- ggplot(
  residuos_modelo_3,
  aes(x = fitted, y = resid)
) +
  geom_point(alpha = 0.25) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Modelo 3: residuos vs valores ajustados",
    x = "Valores ajustados",
    y = "Residuos"
  ) +
  theme_minimal()

ggsave(
  "outputs/figures/modelos/01_residuos_vs_ajustados_modelo_3.png",
  grafico_residuos_ajustados,
  width = 8,
  height = 5,
  dpi = 300
)

grafico_qq_residuos <- ggplot(
  residuos_modelo_3,
  aes(sample = resid_estandarizados)
) +
  stat_qq(alpha = 0.25) +
  stat_qq_line() +
  labs(
    title = "Modelo 3: gráfico Q-Q de residuos estandarizados",
    x = "Cuantiles teóricos",
    y = "Cuantiles muestrales"
  ) +
  theme_minimal()

ggsave(
  "outputs/figures/modelos/02_qq_residuos_modelo_3.png",
  grafico_qq_residuos,
  width = 8,
  height = 5,
  dpi = 300
)

grafico_cook <- ggplot(
  diagnostico_influencia,
  aes(x = id_modelo, y = cooks_distance)
) +
  geom_point(alpha = 0.3) +
  geom_hline(yintercept = umbral_cook, linetype = "dashed") +
  labs(
    title = "Modelo 3: distancia de Cook",
    x = "Observación",
    y = "Distancia de Cook"
  ) +
  theme_minimal()

ggsave(
  "outputs/figures/modelos/03_cooks_distance_modelo_3.png",
  grafico_cook,
  width = 8,
  height = 5,
  dpi = 300
)


###############################################################
# 10.17 Modelo de sensibilidad con horas de trabajo
#       Versión corregida con edad centrada
#
# Objetivo:
# Evaluar si la asociación entre actividad física total semanal
# y sedentarismo diario se mantiene al controlar horas_trabajo,
# proxy directa de restricción temporal.
#
# Corrección de trazabilidad:
# Se elimina la estimación previa con edad + edad2.
# Solo se estima una versión oficial con edad_c + edad_c2.
###############################################################

###############################################################
# 10.17.1 Construcción de base de sensibilidad
###############################################################

base_modelo_sensibilidad <- datos_analiticos_mayores %>%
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
  ) %>%
  dplyr::select(
    sedentarismo_min_w99,
    log_af_total_min_sem,
    edad,
    sexo,
    area_res,
    educacion,
    log_ingreso_pc,
    pobreza_bin,
    condact_grupo,
    horas_trabajo
  ) %>%
  tidyr::drop_na() %>%
  dplyr::mutate(
    sexo = droplevels(sexo),
    area_res = droplevels(area_res),
    educacion = droplevels(educacion),
    pobreza_bin = droplevels(pobreza_bin),
    condact_grupo = droplevels(condact_grupo)
  )

dim(base_modelo_sensibilidad)


###############################################################
# 10.17.2 Centrado de edad en la submuestra de sensibilidad
###############################################################

media_edad_sensibilidad <- mean(
  base_modelo_sensibilidad$edad,
  na.rm = TRUE
)

base_modelo_sensibilidad <- base_modelo_sensibilidad %>%
  dplyr::mutate(
    edad_c = edad - media_edad_sensibilidad,
    edad_c2 = edad_c^2
  )

resumen_muestra_sensibilidad <- tibble::tibble(
  indicador = c(
    "N modelo principal",
    "N modelo sensibilidad con horas_trabajo",
    "Pérdida absoluta de observaciones",
    "Pérdida porcentual respecto al modelo principal",
    "Media de edad usada para centrar en sensibilidad"
  ),
  valor = c(
    nobs(modelo_3),
    nrow(base_modelo_sensibilidad),
    nobs(modelo_3) - nrow(base_modelo_sensibilidad),
    round((nobs(modelo_3) - nrow(base_modelo_sensibilidad)) / nobs(modelo_3) * 100, 2),
    media_edad_sensibilidad
  )
)

print(resumen_muestra_sensibilidad)

readr::write_csv(
  resumen_muestra_sensibilidad,
  "outputs/modelos/14A_resumen_muestra_modelo_4_sensibilidad_edad_c.csv"
)


###############################################################
# 10.17.3 Estimación del Modelo 4 corregido
###############################################################

modelo_4_sensibilidad_edad_c <- lm(
  sedentarismo_min_w99 ~ log_af_total_min_sem +
    edad_c + edad_c2 + sexo + area_res +
    educacion + log_ingreso_pc + pobreza_bin +
    condact_grupo + horas_trabajo,
  data = base_modelo_sensibilidad
)

summary(modelo_4_sensibilidad_edad_c)


###############################################################
# 10.17.4 Indicadores de ajuste
###############################################################

ajuste_sensibilidad_edad_c <- broom::glance(
  modelo_4_sensibilidad_edad_c
) %>%
  dplyr::mutate(
    modelo = "Modelo 4 sensibilidad edad centrada"
  ) %>%
  dplyr::select(
    modelo,
    nobs,
    r.squared,
    adj.r.squared,
    sigma,
    statistic,
    p.value,
    AIC,
    BIC,
    df,
    df.residual
  )

print(ajuste_sensibilidad_edad_c)

readr::write_csv(
  ajuste_sensibilidad_edad_c,
  "outputs/modelos/14_ajuste_modelo_4_sensibilidad_edad_c.csv"
)


###############################################################
# 10.17.5 Coeficientes clásicos
###############################################################

coeficientes_sensibilidad_edad_c <- broom::tidy(
  modelo_4_sensibilidad_edad_c,
  conf.int = TRUE
) %>%
  dplyr::mutate(
    modelo = "Modelo 4 sensibilidad edad centrada"
  ) %>%
  dplyr::select(
    modelo,
    term,
    estimate,
    std.error,
    statistic,
    p.value,
    conf.low,
    conf.high
  )

print(coeficientes_sensibilidad_edad_c, n = 200)

readr::write_csv(
  coeficientes_sensibilidad_edad_c,
  "outputs/modelos/15_coeficientes_modelo_4_sensibilidad_edad_c.csv"
)


###############################################################
# 10.17.6 Coeficientes robustos HC3
###############################################################

coeficientes_sensibilidad_robustos_edad_c <- extraer_coef_robustos(
  modelo_4_sensibilidad_edad_c,
  "Modelo 4 sensibilidad edad centrada",
  "HC3"
)

print(coeficientes_sensibilidad_robustos_edad_c, n = 200)

readr::write_csv(
  coeficientes_sensibilidad_robustos_edad_c,
  "outputs/modelos/16_coeficientes_modelo_4_sensibilidad_edad_c_HC3.csv"
)


###############################################################
# 10.17.7 Comparación Modelo 3 principal vs Modelo 4 sensibilidad
###############################################################

modelsummary::modelsummary(
  list(
    "Modelo 3 principal" = modelo_3,
    "Modelo 4 sensibilidad edad centrada" = modelo_4_sensibilidad_edad_c
  ),
  vcov = list(
    sandwich::vcovHC(modelo_3, type = "HC3"),
    sandwich::vcovHC(modelo_4_sensibilidad_edad_c, type = "HC3")
  ),
  output = "outputs/modelos/17_comparacion_modelo_3_modelo_4_sensibilidad_edad_c_HC3.html",
  statistic = "std.error",
  stars = TRUE,
  gof_map = c("nobs", "r.squared", "adj.r.squared", "AIC", "BIC")
)


###############################################################
# 10.17.8 Tabla focal de estabilidad del coeficiente principal
###############################################################

comparacion_coeficiente_af_modelo_3_4 <- dplyr::bind_rows(
  extraer_coef_robustos(
    modelo_3,
    "Modelo 3 principal HC3",
    "HC3"
  ),
  extraer_coef_robustos(
    modelo_4_sensibilidad_edad_c,
    "Modelo 4 sensibilidad edad centrada HC3",
    "HC3"
  )
) %>%
  dplyr::filter(term == "log_af_total_min_sem") %>%
  dplyr::select(
    modelo,
    vcov,
    term,
    estimate,
    std.error,
    statistic,
    p.value
  )

print(comparacion_coeficiente_af_modelo_3_4)

readr::write_csv(
  comparacion_coeficiente_af_modelo_3_4,
  "outputs/modelos/18_comparacion_coeficiente_af_modelo_3_4_sensibilidad.csv"
)


###############################################################
# 10.17.9 Guardar objetos corregidos
###############################################################

saveRDS(
  modelo_4_sensibilidad_edad_c,
  "models/modelo_4_sensibilidad_edad_c_vari_2025.rds"
)

saveRDS(
  base_modelo_sensibilidad,
  "data/processed/04B_base_modelo_sensibilidad_horas_trabajo_edad_c_vari_2025.rds"
)

readr::write_csv(
  base_modelo_sensibilidad,
  "data/processed/04B_base_modelo_sensibilidad_horas_trabajo_edad_c_vari_2025.csv"
)


###############################################################
# 10.17.10 Síntesis técnica del Modelo 4 corregido
###############################################################

sintesis_modelo_4_corregido <- tibble::tibble(
  elemento = c(
    "Rol del modelo",
    "Variable añadida",
    "Razón de no usarlo como modelo principal",
    "Tratamiento de edad",
    "Objeto oficial del modelo",
    "Archivo de ajuste",
    "Archivo de coeficientes clásicos",
    "Archivo de coeficientes HC3",
    "Archivo de comparación con Modelo 3"
  ),
  decision = c(
    "Modelo de sensibilidad",
    "horas_trabajo",
    "Reduce el tamaño muestral por casos completos en horas_trabajo",
    "Edad centrada: edad_c y edad_c2",
    "modelo_4_sensibilidad_edad_c",
    "14_ajuste_modelo_4_sensibilidad_edad_c.csv",
    "15_coeficientes_modelo_4_sensibilidad_edad_c.csv",
    "16_coeficientes_modelo_4_sensibilidad_edad_c_HC3.csv",
    "18_comparacion_coeficiente_af_modelo_3_4_sensibilidad.csv"
  )
)

print(sintesis_modelo_4_corregido)

readr::write_csv(
  sintesis_modelo_4_corregido,
  "outputs/modelos/19_sintesis_modelo_4_sensibilidad_corregido.csv"
)

cat("\n============================================================\n")
cat("MODELO 4 DE SENSIBILIDAD CORREGIDO\n")
cat("Se eliminó la estimación duplicada con edad + edad2.\n")
cat("La versión oficial usa edad_c + edad_c2.\n")
cat("Objeto oficial: modelo_4_sensibilidad_edad_c.\n")
cat("============================================================\n")

###############################################################
# 10.17B Corrección del modelo de sensibilidad con edad centrada
###############################################################

media_edad_sensibilidad <- mean(
  base_modelo_sensibilidad$edad,
  na.rm = TRUE
)

base_modelo_sensibilidad <- base_modelo_sensibilidad %>%
  dplyr::mutate(
    edad_c = edad - media_edad_sensibilidad,
    edad_c2 = edad_c^2
  )

modelo_4_sensibilidad <- lm(
  sedentarismo_min_w99 ~ log_af_total_min_sem +
    edad_c + edad_c2 + sexo + area_res +
    educacion + log_ingreso_pc + pobreza_bin +
    condact_grupo + horas_trabajo,
  data = base_modelo_sensibilidad
)

summary(modelo_4_sensibilidad)

ajuste_sensibilidad <- broom::glance(modelo_4_sensibilidad) %>%
  dplyr::mutate(modelo = "Modelo 4 sensibilidad") %>%
  dplyr::select(
    modelo,
    nobs,
    r.squared,
    adj.r.squared,
    sigma,
    statistic,
    p.value,
    AIC,
    BIC,
    df,
    df.residual
  )

coeficientes_sensibilidad <- broom::tidy(
  modelo_4_sensibilidad,
  conf.int = TRUE
) %>%
  dplyr::mutate(modelo = "Modelo 4 sensibilidad") %>%
  dplyr::select(
    modelo,
    term,
    estimate,
    std.error,
    statistic,
    p.value,
    conf.low,
    conf.high
  )

coeficientes_sensibilidad_robustos <- extraer_coef_robustos(
  modelo_4_sensibilidad,
  "Modelo 4 sensibilidad",
  "HC3"
)

readr::write_csv(
  ajuste_sensibilidad,
  "outputs/modelos/14_ajuste_modelo_4_sensibilidad.csv"
)

readr::write_csv(
  coeficientes_sensibilidad,
  "outputs/modelos/15_coeficientes_modelo_4_sensibilidad.csv"
)

readr::write_csv(
  coeficientes_sensibilidad_robustos,
  "outputs/modelos/16_coeficientes_modelo_4_sensibilidad_HC3.csv"
)

modelsummary::modelsummary(
  list(
    "Modelo 3 principal" = modelo_3,
    "Modelo 4 sensibilidad" = modelo_4_sensibilidad
  ),
  vcov = list(
    sandwich::vcovHC(modelo_3, type = "HC3"),
    sandwich::vcovHC(modelo_4_sensibilidad, type = "HC3")
  ),
  output = "outputs/modelos/17_comparacion_modelo_principal_sensibilidad_HC3.html",
  statistic = "std.error",
  stars = TRUE,
  gof_map = c("nobs", "r.squared", "adj.r.squared", "AIC", "BIC")
)

###############################################################
# 10.17B Corrección del modelo de sensibilidad con edad centrada
###############################################################

media_edad_sensibilidad <- mean(
  base_modelo_sensibilidad$edad,
  na.rm = TRUE
)

base_modelo_sensibilidad <- base_modelo_sensibilidad %>%
  dplyr::mutate(
    edad_c = edad - media_edad_sensibilidad,
    edad_c2 = edad_c^2
  )

modelo_4_sensibilidad <- lm(
  sedentarismo_min_w99 ~ log_af_total_min_sem +
    edad_c + edad_c2 + sexo + area_res +
    educacion + log_ingreso_pc + pobreza_bin +
    condact_grupo + horas_trabajo,
  data = base_modelo_sensibilidad
)

summary(modelo_4_sensibilidad)

ajuste_sensibilidad <- broom::glance(modelo_4_sensibilidad) %>%
  dplyr::mutate(modelo = "Modelo 4 sensibilidad") %>%
  dplyr::select(
    modelo,
    nobs,
    r.squared,
    adj.r.squared,
    sigma,
    statistic,
    p.value,
    AIC,
    BIC,
    df,
    df.residual
  )

coeficientes_sensibilidad <- broom::tidy(
  modelo_4_sensibilidad,
  conf.int = TRUE
) %>%
  dplyr::mutate(modelo = "Modelo 4 sensibilidad") %>%
  dplyr::select(
    modelo,
    term,
    estimate,
    std.error,
    statistic,
    p.value,
    conf.low,
    conf.high
  )

coeficientes_sensibilidad_robustos <- extraer_coef_robustos(
  modelo_4_sensibilidad,
  "Modelo 4 sensibilidad",
  "HC3"
)

readr::write_csv(
  ajuste_sensibilidad,
  "outputs/modelos/14_ajuste_modelo_4_sensibilidad.csv"
)

readr::write_csv(
  coeficientes_sensibilidad,
  "outputs/modelos/15_coeficientes_modelo_4_sensibilidad.csv"
)

readr::write_csv(
  coeficientes_sensibilidad_robustos,
  "outputs/modelos/16_coeficientes_modelo_4_sensibilidad_HC3.csv"
)

modelsummary::modelsummary(
  list(
    "Modelo 3 principal" = modelo_3,
    "Modelo 4 sensibilidad" = modelo_4_sensibilidad
  ),
  vcov = list(
    sandwich::vcovHC(modelo_3, type = "HC3"),
    sandwich::vcovHC(modelo_4_sensibilidad, type = "HC3")
  ),
  output = "outputs/modelos/17_comparacion_modelo_principal_sensibilidad_HC3.html",
  statistic = "std.error",
  stars = TRUE,
  gof_map = c("nobs", "r.squared", "adj.r.squared", "AIC", "BIC")
)

###############################################################
# 10.18 Guardar modelos estimados
###############################################################

saveRDS(
  modelo_1,
  "models/modelo_1_simple_vari_2025.rds"
)

saveRDS(
  modelo_2,
  "models/modelo_2_basico_vari_2025.rds"
)

saveRDS(
  modelo_3,
  "models/modelo_3_mco_principal_vari_2025.rds"
)

saveRDS(
  modelo_4_sensibilidad_edad_c,
  "models/modelo_4_sensibilidad_edad_c_vari_2025.rds"
)


###############################################################
# 10.19 Síntesis técnica del Paso 10
###############################################################

sintesis_paso_10 <- tibble::tibble(
  elemento = c(
    "Variable dependiente principal",
    "Variable explicativa central",
    "Modelo principal",
    "Base del modelo principal",
    "Modelo de sensibilidad",
    "Criterio de errores estándar",
    "Prueba de modelos anidados",
    "Diagnósticos realizados"
  ),
  decision = c(
    "sedentarismo_min_w99",
    "log_af_total_min_sem",
    "Modelo 3",
    paste0("n = ", nobs(modelo_3)),
    paste0("Modelo 4 con horas_trabajo; n = ", nobs(modelo_4_sensibilidad)),
    "Reportar errores estándar robustos HC3 como referencia principal",
    "ANOVA entre Modelo 1, Modelo 2 y Modelo 3",
    "VIF, Breusch-Pagan, residuos, normalidad de residuos, distancia de Cook y leverage"
  )
)

print(sintesis_paso_10)

readr::write_csv(
  sintesis_paso_10,
  "outputs/modelos/18_sintesis_paso_10.csv"
)

###############################################################
# 10.19B Síntesis técnica actualizada del Paso 10
###############################################################

sintesis_paso_10 <- tibble::tibble(
  elemento = c(
    "Variable dependiente principal",
    "Variable explicativa central",
    "Modelo principal",
    "Base del modelo principal",
    "Modelo de sensibilidad",
    "Modelo funcional alternativo",
    "Criterio de errores estándar",
    "Prueba de modelos anidados",
    "Diagnósticos realizados",
    "Decisión metodológica final"
  ),
  decision = c(
    "sedentarismo_min_w99",
    "log_af_total_min_sem",
    "Modelo 3 con edad centrada y término cuadrático centrado",
    paste0("n = ", nobs(modelo_3)),
    paste0("Modelo 4 con horas_trabajo; n = ", nobs(modelo_4_sensibilidad)),
    "Modelo 3B estimado como robustez ante RESET significativo",
    "Reportar errores estándar robustos HC3 como referencia principal",
    "ANOVA entre Modelo 1, Modelo 2 y Modelo 3",
    "VIF, Breusch-Pagan, residuos, normalidad residual, Cook, leverage, Bonferroni, RESET, Wald robusto por bloques, validación cruzada y gráficos diagnósticos",
    "Mantener Modelo 3 como principal por parsimonia e interpretabilidad; reportar Modelo 4 y Modelo 3B como sensibilidad"
  )
)

print(sintesis_paso_10)

readr::write_csv(
  sintesis_paso_10,
  "outputs/modelos/18_sintesis_paso_10.csv"
)


###############################################################
# 10.20 Mensaje final
###############################################################

cat("\n============================================================\n")
cat("PASO 10 FINALIZADO\n")
cat("Se estimaron los modelos lineales anidados.\n")
cat("Se compararon los modelos mediante prueba F/ANOVA.\n")
cat("Se calcularon coeficientes clásicos y robustos HC1/HC3.\n")
cat("Se evaluó multicolinealidad mediante VIF.\n")
cat("Se evaluó heterocedasticidad mediante Breusch-Pagan.\n")
cat("Se analizaron residuos, normalidad residual e influencia.\n")
cat("Se estimó el modelo de sensibilidad con horas_trabajo.\n")
cat("El modelo principal es Modelo 3.\n")
cat("============================================================\n")