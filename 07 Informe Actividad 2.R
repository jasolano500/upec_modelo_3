###############################################################
# PROYECTO:
# Actividad física, sedentarismo y factores sociodemográficos
# Réplica adaptada con base ENSANUT
#
# SCRIPT:
# 06_preparacion_reporte_rmarkdown_apa7.R
#
# PASO 12:
# Preparación de insumos para informe final en R Markdown/PDF
# con tablas y figuras orientadas a normas APA 7
###############################################################


###############################################################
# 12.1 Paquetes requeridos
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
  "lmtest",
  "sandwich",
  "car",
  "performance",
  "modelsummary",
  "knitr"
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
library(lmtest)
library(sandwich)
library(car)
library(performance)
library(modelsummary)
library(knitr)


###############################################################
# 12.2 Carpetas de salida
###############################################################

dir.create("outputs/reporte_final", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/reporte_final/tablas", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/reporte_final/figuras", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/reporte_final/objetos", showWarnings = FALSE, recursive = TRUE)


###############################################################
# 12.3 Cargar base de modelamiento
###############################################################

base_modelo_completo <- readRDS(
  "data/processed/04_base_modelo_completo_vari_2025.rds"
)

cat("\nDimensión de la base de modelamiento:\n")
print(dim(base_modelo_completo))

cat("\nEstructura de variables principales:\n")
str(base_modelo_completo)


###############################################################
# 12.4 Verificación de variables requeridas
###############################################################

variables_requeridas <- c(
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
  variables_requeridas,
  names(base_modelo_completo)
)

if(length(variables_faltantes) > 0){
  stop(
    paste(
      "Faltan variables requeridas:",
      paste(variables_faltantes, collapse = ", ")
    )
  )
}

base_modelo_completo <- base_modelo_completo %>%
  dplyr::select(dplyr::all_of(variables_requeridas)) %>%
  tidyr::drop_na() %>%
  dplyr::mutate(
    sexo = droplevels(sexo),
    area_res = droplevels(area_res),
    educacion = droplevels(educacion),
    pobreza_bin = droplevels(pobreza_bin),
    condact_grupo = droplevels(condact_grupo)
  )

cat("\nBase final para modelos MCO del informe:\n")
print(dim(base_modelo_completo))


###############################################################
# 12.5 Especificación de modelos solicitados
###############################################################

# Regresión lineal simple:
# Y = sedentarismo_min_w99
# X = log_af_total_min_sem

modelo_simple <- lm(
  sedentarismo_min_w99 ~ log_af_total_min_sem,
  data = base_modelo_completo
)

# Regresión lineal múltiple básica

modelo_multiple_basico <- lm(
  sedentarismo_min_w99 ~ log_af_total_min_sem +
    edad + edad2 + sexo + area_res,
  data = base_modelo_completo
)

# Regresión lineal múltiple ampliada / modelo principal MCO

modelo_multiple <- lm(
  sedentarismo_min_w99 ~ log_af_total_min_sem +
    edad + edad2 + sexo + area_res +
    educacion + log_ingreso_pc + pobreza_bin +
    condact_grupo,
  data = base_modelo_completo
)


###############################################################
# 12.6 Resumen global de ajuste:
#      R2, R2 ajustado, significancia global
###############################################################

tabla_ajuste_modelos <- dplyr::bind_rows(
  broom::glance(modelo_simple) %>%
    dplyr::mutate(modelo = "Regresión lineal simple"),
  
  broom::glance(modelo_multiple_basico) %>%
    dplyr::mutate(modelo = "Regresión múltiple básica"),
  
  broom::glance(modelo_multiple) %>%
    dplyr::mutate(modelo = "Regresión múltiple ampliada")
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
  ) %>%
  dplyr::mutate(
    r.squared = round(r.squared, 4),
    adj.r.squared = round(adj.r.squared, 4),
    sigma = round(sigma, 3),
    statistic = round(statistic, 3),
    p.value = signif(p.value, 4),
    AIC = round(AIC, 2),
    BIC = round(BIC, 2)
  )

cat("\nTabla 1. Indicadores globales de ajuste de modelos\n")
print(tabla_ajuste_modelos, n = 50)

saveRDS(
  tabla_ajuste_modelos,
  "outputs/reporte_final/objetos/tabla_01_ajuste_modelos.rds"
)


###############################################################
# 12.7 Coeficientes clásicos:
#      significancia, ceteris paribus e intervalos de confianza
###############################################################

extraer_coeficientes <- function(modelo, nombre_modelo){
  
  broom::tidy(
    modelo,
    conf.int = TRUE,
    conf.level = 0.95
  ) %>%
    dplyr::mutate(
      modelo = nombre_modelo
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
}

tabla_coeficientes_clasicos <- dplyr::bind_rows(
  extraer_coeficientes(modelo_simple, "Regresión lineal simple"),
  extraer_coeficientes(modelo_multiple_basico, "Regresión múltiple básica"),
  extraer_coeficientes(modelo_multiple, "Regresión múltiple ampliada")
) %>%
  dplyr::mutate(
    estimate = round(estimate, 3),
    std.error = round(std.error, 3),
    statistic = round(statistic, 3),
    p.value = signif(p.value, 4),
    conf.low = round(conf.low, 3),
    conf.high = round(conf.high, 3)
  )

cat("\nTabla 2. Coeficientes, significancia e intervalos de confianza\n")
print(tabla_coeficientes_clasicos, n = 200)

saveRDS(
  tabla_coeficientes_clasicos,
  "outputs/reporte_final/objetos/tabla_02_coeficientes_clasicos.rds"
)


###############################################################
# 12.8 Errores estándar robustos HC3
###############################################################

extraer_coef_robustos_hc3 <- function(modelo, nombre_modelo){
  
  matriz_vcov <- sandwich::vcovHC(modelo, type = "HC3")
  
  prueba <- lmtest::coeftest(
    modelo,
    vcov. = matriz_vcov
  )
  
  broom::tidy(prueba) %>%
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

tabla_coeficientes_hc3 <- dplyr::bind_rows(
  extraer_coef_robustos_hc3(modelo_simple, "Regresión lineal simple"),
  extraer_coef_robustos_hc3(modelo_multiple_basico, "Regresión múltiple básica"),
  extraer_coef_robustos_hc3(modelo_multiple, "Regresión múltiple ampliada")
) %>%
  dplyr::mutate(
    estimate = round(estimate, 3),
    std.error = round(std.error, 3),
    statistic = round(statistic, 3),
    p.value = signif(p.value, 4)
  )

cat("\nTabla 3. Coeficientes con errores estándar robustos HC3\n")
print(tabla_coeficientes_hc3, n = 200)

saveRDS(
  tabla_coeficientes_hc3,
  "outputs/reporte_final/objetos/tabla_03_coeficientes_hc3.rds"
)


###############################################################
# 12.9 Intervalos Bonferroni para regresión múltiple
###############################################################

coef_multiple <- broom::tidy(modelo_multiple)

k_parametros <- nrow(coef_multiple)

alpha <- 0.05
alpha_bonf <- alpha / k_parametros

t_bonf <- qt(
  1 - alpha_bonf / 2,
  df = df.residual(modelo_multiple)
)

tabla_bonferroni <- coef_multiple %>%
  dplyr::mutate(
    conf.low.bonf = estimate - t_bonf * std.error,
    conf.high.bonf = estimate + t_bonf * std.error,
    alpha_global = alpha,
    alpha_bonferroni = alpha_bonf,
    k_parametros = k_parametros
  ) %>%
  dplyr::select(
    term,
    estimate,
    std.error,
    statistic,
    p.value,
    conf.low.bonf,
    conf.high.bonf,
    alpha_global,
    alpha_bonferroni,
    k_parametros
  ) %>%
  dplyr::mutate(
    estimate = round(estimate, 3),
    std.error = round(std.error, 3),
    statistic = round(statistic, 3),
    p.value = signif(p.value, 4),
    conf.low.bonf = round(conf.low.bonf, 3),
    conf.high.bonf = round(conf.high.bonf, 3),
    alpha_bonferroni = signif(alpha_bonferroni, 4)
  )

cat("\nTabla 4. Intervalos de confianza Bonferroni para el modelo múltiple\n")
print(tabla_bonferroni, n = 100)

saveRDS(
  tabla_bonferroni,
  "outputs/reporte_final/objetos/tabla_04_intervalos_bonferroni.rds"
)

###############################################################
# 12.9B Intervalos Bonferroni sin intercepto
###############################################################

coef_multiple_sin_intercepto <- broom::tidy(modelo_multiple) %>%
  dplyr::filter(term != "(Intercept)")

k_parametros_sustantivos <- nrow(coef_multiple_sin_intercepto)

alpha <- 0.05
alpha_bonf_sust <- alpha / k_parametros_sustantivos

t_bonf_sust <- qt(
  1 - alpha_bonf_sust / 2,
  df = df.residual(modelo_multiple)
)

tabla_bonferroni_sin_intercepto <- coef_multiple_sin_intercepto %>%
  dplyr::mutate(
    conf.low.bonf = estimate - t_bonf_sust * std.error,
    conf.high.bonf = estimate + t_bonf_sust * std.error,
    alpha_global = alpha,
    alpha_bonferroni = alpha_bonf_sust,
    k_parametros = k_parametros_sustantivos
  ) %>%
  dplyr::mutate(
    estimate = round(estimate, 3),
    std.error = round(std.error, 3),
    statistic = round(statistic, 3),
    p.value = signif(p.value, 4),
    conf.low.bonf = round(conf.low.bonf, 3),
    conf.high.bonf = round(conf.high.bonf, 3),
    alpha_bonferroni = signif(alpha_bonferroni, 4)
  )

cat("\nTabla 4B. Intervalos Bonferroni sin intercepto\n")
print(tabla_bonferroni_sin_intercepto, n = 100)

saveRDS(
  tabla_bonferroni_sin_intercepto,
  "outputs/reporte_final/objetos/tabla_04B_intervalos_bonferroni_sin_intercepto.rds"
)

###############################################################
# 12.10 Prueba F de modelos anidados
###############################################################

tabla_anova_anidados <- anova(
  modelo_simple,
  modelo_multiple_basico,
  modelo_multiple
)

tabla_anova_anidados_df <- broom::tidy(tabla_anova_anidados) %>%
  dplyr::mutate(
    modelo = c(
      "Regresión lineal simple",
      "Regresión múltiple básica",
      "Regresión múltiple ampliada"
    )
  ) %>%
  dplyr::select(
    modelo,
    dplyr::everything()
  )

cat("\nTabla 5. Prueba F de modelos anidados\n")
print(tabla_anova_anidados_df, n = 50)

saveRDS(
  tabla_anova_anidados_df,
  "outputs/reporte_final/objetos/tabla_05_prueba_f_modelos_anidados.rds"
)


###############################################################
# 12.11 Restricciones lineales:
#       H0: L beta = d
###############################################################

# Bloque sociodemográfico:
# edad, edad2, sexo y área no aportan conjuntamente

restriccion_sociodemografica <- car::linearHypothesis(
  modelo_multiple,
  c(
    "edad = 0",
    "edad2 = 0",
    "sexo Mujer = 0",
    "area_res Rural = 0"
  )
)

# Bloque socioeconómico:
# educación, ingreso y pobreza no aportan conjuntamente

restriccion_socioeconomica <- car::linearHypothesis(
  modelo_multiple,
  c(
    "educacionCentro de Alfabetización = 0",
    "educacionEducación Básica = 0",
    "educacionEducación Media/Bachillerato = 0",
    "educacionSuperior = 0",
    "log_ingreso_pc = 0",
    "pobreza_binPOBRE = 0"
  )
)

# Bloque condición de actividad:
# condact_grupo no aporta conjuntamente

restriccion_condact <- car::linearHypothesis(
  modelo_multiple,
  c(
    "condact_grupoEmpleo no pleno = 0",
    "condact_grupoDesempleo = 0",
    "condact_grupoInactividad económica = 0"
  )
)

cat("\nTabla 6A. Restricción lineal bloque sociodemográfico\n")
print(restriccion_sociodemografica)

cat("\nTabla 6B. Restricción lineal bloque socioeconómico\n")
print(restriccion_socioeconomica)

cat("\nTabla 6C. Restricción lineal bloque condición de actividad\n")
print(restriccion_condact)

saveRDS(
  list(
    sociodemografica = restriccion_sociodemografica,
    socioeconomica = restriccion_socioeconomica,
    condicion_actividad = restriccion_condact
  ),
  "outputs/reporte_final/objetos/tabla_06_restricciones_lineales.rds"
)


###############################################################
# 12.12 Supuestos de validación:
#       normalidad, heterocedasticidad, especificación,
#       multicolinealidad
###############################################################

set.seed(123)

resid_simple <- residuals(modelo_simple)
resid_multiple <- residuals(modelo_multiple)

resid_simple_shapiro <- if(length(resid_simple) > 5000){
  sample(resid_simple, 5000)
} else {
  resid_simple
}

resid_multiple_shapiro <- if(length(resid_multiple) > 5000){
  sample(resid_multiple, 5000)
} else {
  resid_multiple
}

tabla_supuestos <- tibble::tibble(
  modelo = c(
    "Regresión lineal simple",
    "Regresión múltiple ampliada"
  ),
  
  shapiro_w = c(
    as.numeric(shapiro.test(resid_simple_shapiro)$statistic),
    as.numeric(shapiro.test(resid_multiple_shapiro)$statistic)
  ),
  
  shapiro_p = c(
    as.numeric(shapiro.test(resid_simple_shapiro)$p.value),
    as.numeric(shapiro.test(resid_multiple_shapiro)$p.value)
  ),
  
  bp_statistic = c(
    as.numeric(lmtest::bptest(modelo_simple)$statistic),
    as.numeric(lmtest::bptest(modelo_multiple)$statistic)
  ),
  
  bp_p = c(
    as.numeric(lmtest::bptest(modelo_simple)$p.value),
    as.numeric(lmtest::bptest(modelo_multiple)$p.value)
  ),
  
  reset_statistic = c(
    as.numeric(lmtest::resettest(modelo_simple)$statistic),
    as.numeric(lmtest::resettest(modelo_multiple)$statistic)
  ),
  
  reset_p = c(
    as.numeric(lmtest::resettest(modelo_simple)$p.value),
    as.numeric(lmtest::resettest(modelo_multiple)$p.value)
  )
) %>%
  dplyr::mutate(
    shapiro_w = round(shapiro_w, 4),
    shapiro_p = signif(shapiro_p, 4),
    bp_statistic = round(bp_statistic, 3),
    bp_p = signif(bp_p, 4),
    reset_statistic = round(reset_statistic, 3),
    reset_p = signif(reset_p, 4)
  )

cat("\nTabla 7. Pruebas de supuestos de validación\n")
print(tabla_supuestos, n = 50)

saveRDS(
  tabla_supuestos,
  "outputs/reporte_final/objetos/tabla_07_supuestos_validacion.rds"
)


###############################################################
# 12.13 Multicolinealidad: VIF / GVIF
###############################################################

vif_multiple <- car::vif(modelo_multiple)

if(is.matrix(vif_multiple)){
  
  tabla_vif <- as.data.frame(vif_multiple) %>%
    tibble::rownames_to_column("variable") %>%
    tibble::as_tibble() %>%
    dplyr::mutate(
      gvif_ajustado = GVIF^(1 / (2 * Df))
    )
  
} else {
  
  tabla_vif <- tibble::tibble(
    variable = names(vif_multiple),
    GVIF = as.numeric(vif_multiple),
    Df = 1,
    gvif_ajustado = as.numeric(vif_multiple)
  )
}

tabla_vif <- tabla_vif %>%
  dplyr::mutate(
    GVIF = round(GVIF, 3),
    gvif_ajustado = round(gvif_ajustado, 3)
  )

cat("\nTabla 8. Diagnóstico de multicolinealidad\n")
print(tabla_vif, n = 100)

saveRDS(
  tabla_vif,
  "outputs/reporte_final/objetos/tabla_08_vif_modelo_multiple.rds"
)


###############################################################
# 12.14 Predicción puntual dentro del rango:
#       IC de la media e intervalo de predicción
###############################################################

rango_log_af <- range(
  base_modelo_completo$log_af_total_min_sem,
  na.rm = TRUE
)

punto_dentro_rango <- median(
  base_modelo_completo$log_af_total_min_sem,
  na.rm = TRUE
)

nuevo_dentro <- tibble::tibble(
  log_af_total_min_sem = punto_dentro_rango
)

pred_media_dentro <- predict(
  modelo_simple,
  newdata = nuevo_dentro,
  interval = "confidence",
  level = 0.95
)

pred_individual_dentro <- predict(
  modelo_simple,
  newdata = nuevo_dentro,
  interval = "prediction",
  level = 0.95
)

tabla_prediccion_dentro <- tibble::tibble(
  tipo = c(
    "IC de la media",
    "Intervalo de predicción"
  ),
  escenario = "Predicción dentro del rango",
  log_af_total_min_sem = punto_dentro_rango,
  fit = c(
    pred_media_dentro[1, "fit"],
    pred_individual_dentro[1, "fit"]
  ),
  lwr = c(
    pred_media_dentro[1, "lwr"],
    pred_individual_dentro[1, "lwr"]
  ),
  upr = c(
    pred_media_dentro[1, "upr"],
    pred_individual_dentro[1, "upr"]
  )
) %>%
  dplyr::mutate(
    log_af_total_min_sem = round(log_af_total_min_sem, 3),
    fit = round(fit, 3),
    lwr = round(lwr, 3),
    upr = round(upr, 3)
  )

cat("\nTabla 9. Predicción dentro del rango con IC media e IP\n")
print(tabla_prediccion_dentro)


###############################################################
# 12.15 Extrapolación fuera del rango:
#       IC de la media e intervalo de predicción
###############################################################

punto_extrapolado <- rango_log_af[2] +
  0.10 * diff(rango_log_af)

nuevo_extrapolado <- tibble::tibble(
  log_af_total_min_sem = punto_extrapolado
)

pred_media_extrapolada <- predict(
  modelo_simple,
  newdata = nuevo_extrapolado,
  interval = "confidence",
  level = 0.95
)

pred_individual_extrapolada <- predict(
  modelo_simple,
  newdata = nuevo_extrapolado,
  interval = "prediction",
  level = 0.95
)

tabla_prediccion_extrapolada <- tibble::tibble(
  tipo = c(
    "IC de la media",
    "Intervalo de predicción"
  ),
  escenario = "Extrapolación fuera del rango",
  log_af_total_min_sem = punto_extrapolado,
  fit = c(
    pred_media_extrapolada[1, "fit"],
    pred_individual_extrapolada[1, "fit"]
  ),
  lwr = c(
    pred_media_extrapolada[1, "lwr"],
    pred_individual_extrapolada[1, "lwr"]
  ),
  upr = c(
    pred_media_extrapolada[1, "upr"],
    pred_individual_extrapolada[1, "upr"]
  )
) %>%
  dplyr::mutate(
    log_af_total_min_sem = round(log_af_total_min_sem, 3),
    fit = round(fit, 3),
    lwr = round(lwr, 3),
    upr = round(upr, 3)
  )

cat("\nTabla 10. Extrapolación fuera del rango con IC media e IP\n")
print(tabla_prediccion_extrapolada)

tabla_predicciones_simple <- dplyr::bind_rows(
  tabla_prediccion_dentro,
  tabla_prediccion_extrapolada
)

saveRDS(
  tabla_predicciones_simple,
  "outputs/reporte_final/objetos/tabla_09_10_predicciones_simple.rds"
)


###############################################################
# 12.16 Residuos ordinarios, estandarizados, studentizados
#       y distancia de Cook
###############################################################

diagnostico_residuos_multiple <- broom::augment(modelo_multiple) %>%
  dplyr::mutate(
    residuo_ordinario = .resid,
    residuo_estandarizado = rstandard(modelo_multiple),
    residuo_studentizado = rstudent(modelo_multiple),
    distancia_cook = cooks.distance(modelo_multiple),
    leverage = hatvalues(modelo_multiple),
    observacion = dplyr::row_number()
  ) %>%
  dplyr::select(
    observacion,
    .fitted,
    residuo_ordinario,
    residuo_estandarizado,
    residuo_studentizado,
    distancia_cook,
    leverage,
    dplyr::everything()
  )

resumen_residuos_multiple <- diagnostico_residuos_multiple %>%
  dplyr::summarise(
    n = dplyr::n(),
    media_residuo = mean(residuo_ordinario, na.rm = TRUE),
    sd_residuo = sd(residuo_ordinario, na.rm = TRUE),
    min_residuo = min(residuo_ordinario, na.rm = TRUE),
    max_residuo = max(residuo_ordinario, na.rm = TRUE),
    max_abs_residuo_estandarizado = max(abs(residuo_estandarizado), na.rm = TRUE),
    max_abs_residuo_studentizado = max(abs(residuo_studentizado), na.rm = TRUE),
    max_cook = max(distancia_cook, na.rm = TRUE),
    n_cook_mayor_4n = sum(distancia_cook > 4 / n(), na.rm = TRUE)
  ) %>%
  dplyr::mutate(
    dplyr::across(
      where(is.numeric),
      ~round(.x, 4)
    )
  )

cat("\nTabla 11. Resumen de residuos e influencia del modelo múltiple\n")
print(resumen_residuos_multiple)

cat("\nObservaciones con mayor distancia de Cook:\n")
diagnostico_residuos_multiple %>%
  dplyr::arrange(desc(distancia_cook)) %>%
  dplyr::select(
    observacion,
    .fitted,
    residuo_ordinario,
    residuo_estandarizado,
    residuo_studentizado,
    distancia_cook,
    leverage
  ) %>%
  head(10) %>%
  print()

saveRDS(
  diagnostico_residuos_multiple,
  "outputs/reporte_final/objetos/tabla_11_diagnostico_residuos_completo.rds"
)

saveRDS(
  resumen_residuos_multiple,
  "outputs/reporte_final/objetos/tabla_11_resumen_residuos.rds"
)


###############################################################
# 12.17 Tabla comparativa de modelos en formato Markdown
#       para reutilizar en R Markdown
###############################################################

tabla_modelsummary_markdown <- capture.output(
  modelsummary::modelsummary(
    list(
      "Simple" = modelo_simple,
      "Múltiple básica" = modelo_multiple_basico,
      "Múltiple ampliada" = modelo_multiple
    ),
    statistic = "std.error",
    stars = TRUE,
    gof_map = c(
      "nobs",
      "r.squared",
      "adj.r.squared",
      "AIC",
      "BIC"
    ),
    output = "markdown"
  )
)

writeLines(
  tabla_modelsummary_markdown,
  "outputs/reporte_final/tablas/tabla_modelos_markdown.md"
)

cat("\nTabla comparativa en Markdown guardada en:\n")
cat("outputs/reporte_final/tablas/tabla_modelos_markdown.md\n")


###############################################################
# 12.18 Figuras APA 7:
#       dispersión, residuos, QQ plot, Cook
###############################################################

theme_apa_base <- function(){
  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "plain", hjust = 0),
      plot.subtitle = element_text(hjust = 0),
      axis.title = element_text(face = "plain"),
      panel.grid.minor = element_blank()
    )
}

figura_1_dispersion <- ggplot(
  base_modelo_completo,
  aes(
    x = log_af_total_min_sem,
    y = sedentarismo_min_w99
  )
) +
  geom_point(alpha = 0.25) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Figura 1",
    subtitle = "Relación entre actividad física total semanal y sedentarismo diario",
    x = "Logaritmo de actividad física total semanal",
    y = "Sedentarismo diario winsorizado (minutos)"
  ) +
  theme_apa_base()

ggsave(
  filename = "outputs/reporte_final/figuras/figura_01_dispersion_modelo_simple.png",
  plot = figura_1_dispersion,
  width = 7,
  height = 5,
  dpi = 300
)

figura_2_residuos_ajustados <- ggplot(
  diagnostico_residuos_multiple,
  aes(
    x = .fitted,
    y = residuo_ordinario
  )
) +
  geom_point(alpha = 0.25) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Figura 2",
    subtitle = "Residuos ordinarios frente a valores ajustados del modelo múltiple",
    x = "Valores ajustados",
    y = "Residuos ordinarios"
  ) +
  theme_apa_base()

ggsave(
  filename = "outputs/reporte_final/figuras/figura_02_residuos_vs_ajustados.png",
  plot = figura_2_residuos_ajustados,
  width = 7,
  height = 5,
  dpi = 300
)

figura_3_qq <- ggplot(
  diagnostico_residuos_multiple,
  aes(sample = residuo_studentizado)
) +
  stat_qq(alpha = 0.35) +
  stat_qq_line() +
  labs(
    title = "Figura 3",
    subtitle = "Gráfico Q-Q de residuos studentizados del modelo múltiple",
    x = "Cuantiles teóricos",
    y = "Cuantiles muestrales"
  ) +
  theme_apa_base()

ggsave(
  filename = "outputs/reporte_final/figuras/figura_03_qq_residuos_studentizados.png",
  plot = figura_3_qq,
  width = 7,
  height = 5,
  dpi = 300
)

figura_4_cook <- ggplot(
  diagnostico_residuos_multiple,
  aes(
    x = observacion,
    y = distancia_cook
  )
) +
  geom_col() +
  geom_hline(
    yintercept = 4 / nrow(diagnostico_residuos_multiple),
    linetype = "dashed"
  ) +
  labs(
    title = "Figura 4",
    subtitle = "Distancia de Cook del modelo múltiple",
    x = "Observación",
    y = "Distancia de Cook"
  ) +
  theme_apa_base()

ggsave(
  filename = "outputs/reporte_final/figuras/figura_04_distancia_cook.png",
  plot = figura_4_cook,
  width = 7,
  height = 5,
  dpi = 300
)


###############################################################
# 12.19 Texto metodológico base para R Markdown
###############################################################

texto_metodologico_base <- c(
  "# Texto metodológico base para el informe",
  "",
  "El análisis econométrico se estructuró en dos etapas. En primer lugar, se estimó una regresión lineal simple para evaluar la asociación bivariada entre la actividad física total semanal transformada logarítmicamente y el sedentarismo diario winsorizado. En segundo lugar, se estimaron modelos de regresión lineal múltiple con controles sociodemográficos, territoriales, educativos, económicos y de condición de actividad.",
  "",
  "La variable dependiente del estudio fue el sedentarismo diario en minutos, winsorizado en el extremo superior para reducir la influencia de valores atípicos extremos. La principal variable explicativa fue el logaritmo de la actividad física total semanal, construida como suma de minutos semanales de actividad vigorosa, moderada y caminata o actividad leve.",
  "",
  "La interpretación de los coeficientes se realizó bajo el criterio ceteris paribus. En la regresión simple, el coeficiente de actividad física representa la variación esperada en minutos diarios de sedentarismo ante un cambio unitario en el logaritmo de la actividad física semanal. En la regresión múltiple, cada coeficiente representa una asociación condicional, manteniendo constantes el resto de variables del modelo.",
  "",
  "Se evaluaron los supuestos de validación mediante pruebas de normalidad de residuos, heterocedasticidad, especificación funcional, multicolinealidad y análisis de observaciones influyentes. Además, se calcularon errores ordinarios, residuos estandarizados, residuos studentizados y distancia de Cook.",
  "",
  "Para la regresión lineal simple se generaron predicciones puntuales dentro del rango observado y en extrapolación fuera del rango, reportando intervalos de confianza para la media esperada e intervalos de predicción para una observación individual. Para la regresión múltiple se calcularon intervalos de confianza clásicos y correcciones Bonferroni para los parámetros.",
  "",
  "La comparación de modelos se realizó mediante prueba F de modelos anidados. Asimismo, se evaluaron restricciones lineales por bloques de variables para contrastar si grupos de covariables aportan de forma conjunta a la explicación del sedentarismo."
)

writeLines(
  texto_metodologico_base,
  "outputs/reporte_final/texto_metodologico_base.md"
)

cat("\nTexto metodológico base guardado en:\n")
cat("outputs/reporte_final/texto_metodologico_base.md\n")


###############################################################
# 12.20 Notas interpretativas actualizadas para el informe
###############################################################

notas_interpretativas <- c(
  "# Notas interpretativas del modelamiento",
  "",
  "## Hallazgo central",
  "",
  "El hallazgo más estable del modelamiento es la asociación negativa entre actividad física total semanal y sedentarismo diario. Esta relación se mantiene en la regresión simple, en la regresión múltiple y en las especificaciones de sensibilidad.",
  "",
  "## Educación e ingreso",
  "",
  "La evaluación de sensibilidad mostró que educación e ingreso comparten parte de su variación explicativa. Ambos se mantienen en el modelo por su relevancia teórica, pero deben interpretarse como dimensiones relacionadas de posición socioeconómica, no como efectos causales puros e independientes.",
  "",
  "## Sexo y horas de trabajo",
  "",
  "El coeficiente asociado a sexo se atenúa cuando se incorpora horas de trabajo en una especificación de sensibilidad. Por tanto, la diferencia por sexo debe interpretarse con cautela, dado que puede estar relacionada con inserción laboral o carga horaria remunerada.",
  "",
  "## Edad cuadrática",
  "",
  "La relación no lineal entre edad y sedentarismo se observa en el modelo principal, pero no es completamente robusta a la submuestra laboral con horas de trabajo. Por ello, se reporta como hallazgo condicionado a la especificación principal.",
  "",
  "## Pobreza",
  "",
  "La variable pobreza presenta inestabilidad entre especificaciones. Se mantiene como control teórico, pero no se interpreta como predictor robusto. El ingreso per cápita transformado logarítmicamente presenta una señal más estable dentro del bloque socioeconómico."
)

writeLines(
  notas_interpretativas,
  "outputs/reporte_final/notas_interpretativas_modelamiento.md"
)

cat("\nNotas interpretativas guardadas en:\n")
cat("outputs/reporte_final/notas_interpretativas_modelamiento.md\n")


###############################################################
# 12.21 Checklist de rúbrica
###############################################################

checklist_rubrica <- tibble::tibble(
  componente = c(
    "Regresión lineal simple",
    "Coeficiente de determinación y significancia global",
    "Supuestos de validación",
    "Significancia de parámetros y ceteris paribus",
    "Intervalos de confianza de parámetros",
    "IC media e IP dentro del rango",
    "IC media e IP fuera del rango",
    "Regresión lineal múltiple",
    "Intervalos Bonferroni",
    "Prueba F de modelos anidados",
    "Restricciones lineales H0: L beta = d",
    "Errores ordinarios, estandarizados, studentizados y Cook",
    "Tablas y figuras APA 7"
  ),
  estado = c(
    "Incluido",
    "Incluido",
    "Incluido",
    "Incluido",
    "Incluido",
    "Incluido",
    "Incluido",
    "Incluido",
    "Incluido",
    "Incluido",
    "Incluido",
    "Incluido",
    "Preparado para R Markdown/PDF"
  ),
  objeto_generado = c(
    "modelo_simple",
    "tabla_ajuste_modelos",
    "tabla_supuestos",
    "tabla_coeficientes_clasicos",
    "tabla_coeficientes_clasicos",
    "tabla_prediccion_dentro",
    "tabla_prediccion_extrapolada",
    "modelo_multiple",
    "tabla_bonferroni",
    "tabla_anova_anidados_df",
    "restriccion_sociodemografica, restriccion_socioeconomica, restriccion_condact",
    "diagnostico_residuos_multiple",
    "figuras 1 a 4 y tablas RDS/Markdown"
  )
)

cat("\nChecklist de cumplimiento de rúbrica:\n")
print(checklist_rubrica, n = 50)

saveRDS(
  checklist_rubrica,
  "outputs/reporte_final/objetos/checklist_rubrica.rds"
)


###############################################################
# 12.22 Guardar modelos y objetos principales
###############################################################

saveRDS(
  modelo_simple,
  "outputs/reporte_final/objetos/modelo_simple.rds"
)

saveRDS(
  modelo_multiple_basico,
  "outputs/reporte_final/objetos/modelo_multiple_basico.rds"
)

saveRDS(
  modelo_multiple,
  "outputs/reporte_final/objetos/modelo_multiple_ampliado.rds"
)


###############################################################
# 12.23 Mensaje final
###############################################################

cat("\n============================================================\n")
cat("PASO 12 FINALIZADO\n")
cat("Se prepararon insumos para el informe final en R Markdown/PDF.\n")
cat("Se generaron tablas RDS, tabla Markdown, figuras PNG y textos base.\n")
cat("Carpeta principal: outputs/reporte_final/\n")
cat("============================================================\n")

###############################################################
# 12.24 Nota de jerarquía final de modelos para el informe
###############################################################

nota_jerarquia_modelos <- c(
  "# Jerarquía final de modelos",
  "",
  "El presente script preparó los insumos solicitados para regresión lineal simple y múltiple mediante MCO, incluyendo coeficientes, errores robustos HC3, supuestos, predicciones, intervalos Bonferroni, restricciones lineales, residuos e influencia.",
  "",
  "No obstante, dada la naturaleza de la base de datos y la existencia de factor de expansión, estratos y unidades primarias de muestreo, la inferencia sustantiva principal del estudio debe basarse en el modelo ponderado con diseño complejo de encuesta estimado mediante survey::svyglm.",
  "",
  "Los modelos MCO se conservan como modelos pedagógicos, comparativos y de cumplimiento de la rúbrica. El modelo ponderado con diseño complejo se considera el modelo inferencial principal para la discusión final.",
  "",
  "Los resultados más robustos corresponden a la asociación negativa entre actividad física total semanal y sedentarismo diario. Los coeficientes de sexo, edad cuadrática, educación, ingreso y pobreza deben interpretarse como asociaciones condicionales, no como efectos causales."
)

writeLines(
  nota_jerarquia_modelos,
  "outputs/reporte_final/nota_jerarquia_final_modelos.md"
)

cat("\nNota de jerarquía final de modelos guardada en:\n")
cat("outputs/reporte_final/nota_jerarquia_final_modelos.md\n")



###############################################################
# PROYECTO:
# Actividad física, sedentarismo y factores sociodemográficos
# Réplica adaptada con base ENESEM/ENSANUT
#
# SCRIPT:
# 07_preparacion_modelo_encuesta_reporte_apa7.R
#
# PASO 13:
# Preparación de resultados del modelo con encuesta compleja
# para informe final en R Markdown/PDF, con orientación APA 7
###############################################################


###############################################################
# 13.1 Paquetes requeridos
###############################################################

paquetes <- c(
  "dplyr",
  "tidyr",
  "tibble",
  "purrr",
  "stringr",
  "readr",
  "haven",
  "survey",
  "broom",
  "knitr",
  "modelsummary"
)

instalar <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]

if(length(instalar) > 0){
  install.packages(instalar)
}

library(dplyr)
library(tidyr)
library(tibble)
library(purrr)
library(stringr)
library(readr)
library(haven)
library(survey)
library(broom)
library(knitr)
library(modelsummary)


###############################################################
# 13.2 Carpetas de salida
###############################################################

dir.create("outputs/reporte_final", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/reporte_final/objetos", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/reporte_final/tablas", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/reporte_final/textos", showWarnings = FALSE, recursive = TRUE)


###############################################################
# 13.3 Cargar base analítica de mayores de edad
###############################################################

datos_analiticos_mayores <- readRDS(
  "data/processed/03_datos_analiticos_mayores_vari_2025.rds"
)

cat("\nDimensión de datos_analiticos_mayores:\n")
print(dim(datos_analiticos_mayores))


###############################################################
# 13.4 Verificación de variables requeridas para encuesta compleja
###############################################################

variables_requeridas_encuesta <- c(
  "sedentarismo_min_w99",
  "log_af_total_min_sem",
  "edad",
  "sexo",
  "area_res",
  "educacion",
  "log_ingreso_pc",
  "pobreza_bin",
  "condact_cat",
  "fexp",
  "estrato",
  "upm"
)

variables_faltantes_encuesta <- setdiff(
  variables_requeridas_encuesta,
  names(datos_analiticos_mayores)
)

if(length(variables_faltantes_encuesta) > 0){
  stop(
    paste(
      "Faltan variables requeridas para el modelo de encuesta:",
      paste(variables_faltantes_encuesta, collapse = ", ")
    )
  )
}

cat("\nTodas las variables requeridas para encuesta compleja están disponibles.\n")


###############################################################
# 13.5 Construcción de base para modelo ponderado principal
###############################################################

media_edad_adultos <- mean(
  datos_analiticos_mayores$edad,
  na.rm = TRUE
)

base_encuesta_modelo <- datos_analiticos_mayores %>%
  dplyr::mutate(
    peso_encuesta = as.numeric(fexp),
    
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
    ),
    
    edad_c = edad - media_edad_adultos,
    edad_c2 = edad_c^2
  ) %>%
  dplyr::select(
    sedentarismo_min_w99,
    log_af_total_min_sem,
    edad,
    edad_c,
    edad_c2,
    sexo,
    area_res,
    educacion,
    log_ingreso_pc,
    pobreza_bin,
    condact_grupo,
    peso_encuesta,
    estrato,
    upm
  ) %>%
  tidyr::drop_na() %>%
  dplyr::filter(
    peso_encuesta > 0
  ) %>%
  dplyr::mutate(
    sexo = droplevels(sexo),
    area_res = droplevels(area_res),
    educacion = droplevels(educacion),
    pobreza_bin = droplevels(pobreza_bin),
    condact_grupo = droplevels(condact_grupo)
  )

cat("\nDimensión de base_encuesta_modelo:\n")
print(dim(base_encuesta_modelo))

cat("\nDistribución de condición de actividad agrupada:\n")
print(table(base_encuesta_modelo$condact_grupo, useNA = "ifany"))


###############################################################
# 13.6 Declaración del diseño muestral complejo
###############################################################

options(survey.lonely.psu = "adjust")

diseno_encuesta <- survey::svydesign(
  ids = ~upm,
  strata = ~estrato,
  weights = ~peso_encuesta,
  data = base_encuesta_modelo,
  nest = TRUE
)

cat("\nGrados de libertad del diseño de encuesta:\n")
print(survey::degf(diseno_encuesta))


###############################################################
# 13.7 Estimación de modelos ponderados anidados
###############################################################

modelo_1_svy <- survey::svyglm(
  sedentarismo_min_w99 ~ log_af_total_min_sem,
  design = diseno_encuesta
)

modelo_2_svy <- survey::svyglm(
  sedentarismo_min_w99 ~ log_af_total_min_sem +
    edad_c + edad_c2 + sexo + area_res,
  design = diseno_encuesta
)

modelo_3_svy <- survey::svyglm(
  sedentarismo_min_w99 ~ log_af_total_min_sem +
    edad_c + edad_c2 + sexo + area_res +
    educacion + log_ingreso_pc + pobreza_bin +
    condact_grupo,
  design = diseno_encuesta
)

cat("\nResumen Modelo 1 encuesta:\n")
print(summary(modelo_1_svy))

cat("\nResumen Modelo 2 encuesta:\n")
print(summary(modelo_2_svy))

cat("\nResumen Modelo 3 encuesta:\n")
print(summary(modelo_3_svy))


###############################################################
# 13.8 Función robusta para extraer coeficientes svyglm
###############################################################

extraer_directo_svy <- function(modelo_svy, nombre_modelo){
  
  coefs <- as.data.frame(coef(summary(modelo_svy))) %>%
    tibble::rownames_to_column("term") %>%
    tibble::as_tibble()
  
  nombres_coef <- names(coefs)
  
  col_estimate <- nombres_coef[2]
  col_se <- nombres_coef[3]
  col_stat <- nombres_coef[4]
  col_p <- nombres_coef[5]
  
  df_resid <- stats::df.residual(modelo_svy)
  t_crit <- qt(0.975, df = df_resid)
  
  coefs %>%
    dplyr::rename(
      estimate = dplyr::all_of(col_estimate),
      std.error = dplyr::all_of(col_se),
      statistic = dplyr::all_of(col_stat),
      p.value = dplyr::all_of(col_p)
    ) %>%
    dplyr::mutate(
      modelo = nombre_modelo,
      df_residual = df_resid,
      conf.low = estimate - t_crit * std.error,
      conf.high = estimate + t_crit * std.error
    ) %>%
    dplyr::select(
      modelo,
      term,
      estimate,
      std.error,
      statistic,
      p.value,
      conf.low,
      conf.high,
      df_residual
    )
}


###############################################################
# 13.9 Tabla principal de coeficientes ponderados
###############################################################

tabla_coeficientes_svy <- dplyr::bind_rows(
  extraer_directo_svy(modelo_1_svy, "Modelo 1 encuesta"),
  extraer_directo_svy(modelo_2_svy, "Modelo 2 encuesta"),
  extraer_directo_svy(modelo_3_svy, "Modelo 3 encuesta")
) %>%
  dplyr::mutate(
    estimate = round(estimate, 3),
    std.error = round(std.error, 3),
    statistic = round(statistic, 3),
    p.value = signif(p.value, 4),
    conf.low = round(conf.low, 3),
    conf.high = round(conf.high, 3)
  )

cat("\nTabla 13.1. Coeficientes de modelos ponderados con diseño complejo\n")
print(tabla_coeficientes_svy, n = 200)

saveRDS(
  tabla_coeficientes_svy,
  "outputs/reporte_final/objetos/tabla_13_1_coeficientes_svy.rds"
)


###############################################################
# 13.10 R2 ponderado descriptivo para modelos svyglm
###############################################################

calcular_r2_ponderado <- function(modelo_svy, base, y, peso){
  
  y_obs <- base[[y]]
  w <- base[[peso]]
  y_hat <- as.numeric(predict(modelo_svy, type = "response"))
  
  y_bar_w <- weighted.mean(y_obs, w, na.rm = TRUE)
  
  sse_w <- sum(w * (y_obs - y_hat)^2, na.rm = TRUE)
  sst_w <- sum(w * (y_obs - y_bar_w)^2, na.rm = TRUE)
  
  r2_w <- 1 - (sse_w / sst_w)
  
  return(r2_w)
}

tabla_ajuste_svy <- tibble::tibble(
  modelo = c(
    "Modelo 1 encuesta",
    "Modelo 2 encuesta",
    "Modelo 3 encuesta"
  ),
  n = c(
    nobs(modelo_1_svy),
    nobs(modelo_2_svy),
    nobs(modelo_3_svy)
  ),
  df_residual = c(
    stats::df.residual(modelo_1_svy),
    stats::df.residual(modelo_2_svy),
    stats::df.residual(modelo_3_svy)
  ),
  r2_ponderado_descriptivo = c(
    calcular_r2_ponderado(
      modelo_1_svy,
      base_encuesta_modelo,
      "sedentarismo_min_w99",
      "peso_encuesta"
    ),
    calcular_r2_ponderado(
      modelo_2_svy,
      base_encuesta_modelo,
      "sedentarismo_min_w99",
      "peso_encuesta"
    ),
    calcular_r2_ponderado(
      modelo_3_svy,
      base_encuesta_modelo,
      "sedentarismo_min_w99",
      "peso_encuesta"
    )
  )
) %>%
  dplyr::mutate(
    r2_ponderado_descriptivo = round(r2_ponderado_descriptivo, 4)
  )

cat("\nTabla 13.2. Ajuste descriptivo de modelos ponderados\n")
print(tabla_ajuste_svy)

saveRDS(
  tabla_ajuste_svy,
  "outputs/reporte_final/objetos/tabla_13_2_ajuste_svy.rds"
)


###############################################################
# 13.11 Pruebas de bloques con diseño complejo
###############################################################

test_af_modelo_3 <- survey::regTermTest(
  modelo_3_svy,
  ~log_af_total_min_sem
)

test_bloque_edad <- survey::regTermTest(
  modelo_3_svy,
  ~edad_c + edad_c2
)

test_bloque_sociodemografico <- survey::regTermTest(
  modelo_3_svy,
  ~edad_c + edad_c2 + sexo + area_res
)

test_bloque_educacion <- survey::regTermTest(
  modelo_3_svy,
  ~educacion
)

test_bloque_socioeconomico <- survey::regTermTest(
  modelo_3_svy,
  ~log_ingreso_pc + pobreza_bin
)

test_bloque_condact <- survey::regTermTest(
  modelo_3_svy,
  ~condact_grupo
)

cat("\nPruebas de bloques del Modelo 3 encuesta:\n")
print(test_af_modelo_3)
print(test_bloque_edad)
print(test_bloque_sociodemografico)
print(test_bloque_educacion)
print(test_bloque_socioeconomico)
print(test_bloque_condact)

saveRDS(
  list(
    actividad_fisica = test_af_modelo_3,
    edad = test_bloque_edad,
    sociodemografico = test_bloque_sociodemografico,
    educacion = test_bloque_educacion,
    socioeconomico = test_bloque_socioeconomico,
    condicion_actividad = test_bloque_condact
  ),
  "outputs/reporte_final/objetos/tabla_13_3_pruebas_bloques_svy.rds"
)


###############################################################
# 13.12 Bonferroni para coeficientes sustantivos del modelo svy
###############################################################

coef_m3_svy_sin_intercepto <- extraer_directo_svy(
  modelo_3_svy,
  "Modelo 3 encuesta"
) %>%
  dplyr::filter(term != "(Intercept)")

k_svy <- nrow(coef_m3_svy_sin_intercepto)
alpha <- 0.05
alpha_bonf_svy <- alpha / k_svy

t_bonf_svy <- qt(
  1 - alpha_bonf_svy / 2,
  df = stats::df.residual(modelo_3_svy)
)

tabla_bonferroni_svy <- coef_m3_svy_sin_intercepto %>%
  dplyr::mutate(
    conf.low.bonf = estimate - t_bonf_svy * std.error,
    conf.high.bonf = estimate + t_bonf_svy * std.error,
    alpha_global = alpha,
    alpha_bonferroni = alpha_bonf_svy,
    k_parametros_sustantivos = k_svy,
    significativo_bonferroni = dplyr::case_when(
      conf.low.bonf > 0 | conf.high.bonf < 0 ~ "Sí",
      TRUE ~ "No"
    )
  ) %>%
  dplyr::mutate(
    estimate = round(estimate, 3),
    std.error = round(std.error, 3),
    p.value = signif(p.value, 4),
    conf.low.bonf = round(conf.low.bonf, 3),
    conf.high.bonf = round(conf.high.bonf, 3),
    alpha_bonferroni = signif(alpha_bonferroni, 4)
  )

cat("\nTabla 13.4. Intervalos Bonferroni del Modelo 3 encuesta\n")
print(tabla_bonferroni_svy, n = 100)

saveRDS(
  tabla_bonferroni_svy,
  "outputs/reporte_final/objetos/tabla_13_4_bonferroni_svy.rds"
)


###############################################################
# 13.13 Sensibilidad educación-ingreso en modelo ponderado
###############################################################

modelo_svy_solo_educacion <- survey::svyglm(
  sedentarismo_min_w99 ~ log_af_total_min_sem +
    edad_c + edad_c2 + sexo + area_res +
    educacion + pobreza_bin + condact_grupo,
  design = diseno_encuesta
)

modelo_svy_solo_ingreso <- survey::svyglm(
  sedentarismo_min_w99 ~ log_af_total_min_sem +
    edad_c + edad_c2 + sexo + area_res +
    log_ingreso_pc + pobreza_bin + condact_grupo,
  design = diseno_encuesta
)

tabla_sensibilidad_educ_ingreso <- dplyr::bind_rows(
  extraer_directo_svy(
    modelo_svy_solo_educacion,
    "Sin ingreso, con educación"
  ),
  extraer_directo_svy(
    modelo_svy_solo_ingreso,
    "Con ingreso, sin educación"
  ),
  extraer_directo_svy(
    modelo_3_svy,
    "Con educación e ingreso"
  )
) %>%
  dplyr::filter(
    stringr::str_detect(
      stringr::str_to_lower(term),
      "educ|ingreso"
    )
  ) %>%
  dplyr::mutate(
    estimate = round(estimate, 3),
    std.error = round(std.error, 3),
    statistic = round(statistic, 3),
    p.value = signif(p.value, 4)
  ) %>%
  dplyr::select(
    modelo,
    term,
    estimate,
    std.error,
    statistic,
    p.value
  )

cat("\nTabla 13.5. Sensibilidad educación-ingreso\n")
print(tabla_sensibilidad_educ_ingreso, n = 100)

saveRDS(
  tabla_sensibilidad_educ_ingreso,
  "outputs/reporte_final/objetos/tabla_13_5_sensibilidad_educacion_ingreso.rds"
)


###############################################################
# 13.14 Sensibilidad de pobreza ante bloque socioeconómico
###############################################################

tabla_sensibilidad_pobreza <- dplyr::bind_rows(
  extraer_directo_svy(
    modelo_3_svy,
    "Modelo 3 encuesta principal"
  ),
  extraer_directo_svy(
    modelo_svy_solo_educacion,
    "Sin ingreso, con educación"
  ),
  extraer_directo_svy(
    modelo_svy_solo_ingreso,
    "Con ingreso, sin educación"
  )
) %>%
  dplyr::filter(
    stringr::str_detect(
      stringr::str_to_lower(term),
      "pobre"
    )
  ) %>%
  dplyr::mutate(
    estimate = round(estimate, 3),
    std.error = round(std.error, 3),
    statistic = round(statistic, 3),
    p.value = signif(p.value, 4)
  ) %>%
  dplyr::select(
    modelo,
    term,
    estimate,
    std.error,
    statistic,
    p.value
  )

cat("\nTabla 13.6. Sensibilidad de pobreza\n")
print(tabla_sensibilidad_pobreza, n = 50)

saveRDS(
  tabla_sensibilidad_pobreza,
  "outputs/reporte_final/objetos/tabla_13_6_sensibilidad_pobreza.rds"
)


###############################################################
# 13.15 Modelo de sensibilidad con horas_trabajo
###############################################################

if("horas_trabajo" %in% names(datos_analiticos_mayores)){
  
  variables_horas <- c(
    "sedentarismo_min_w99",
    "log_af_total_min_sem",
    "edad",
    "sexo",
    "area_res",
    "educacion",
    "log_ingreso_pc",
    "pobreza_bin",
    "condact_cat",
    "horas_trabajo",
    "fexp",
    "estrato",
    "upm"
  )
  
  base_svy_horas <- datos_analiticos_mayores %>%
    dplyr::select(dplyr::all_of(variables_horas)) %>%
    dplyr::mutate(
      peso_encuesta = as.numeric(fexp),
      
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
    tidyr::drop_na() %>%
    dplyr::filter(
      peso_encuesta > 0,
      horas_trabajo >= 0,
      horas_trabajo <= 105
    )
  
  media_edad_horas <- mean(base_svy_horas$edad, na.rm = TRUE)
  
  base_svy_horas <- base_svy_horas %>%
    dplyr::mutate(
      edad_c = edad - media_edad_horas,
      edad_c2 = edad_c^2,
      sexo = droplevels(sexo),
      area_res = droplevels(area_res),
      educacion = droplevels(educacion),
      pobreza_bin = droplevels(pobreza_bin),
      condact_grupo = droplevels(condact_grupo)
    )
  
  diseno_encuesta_horas <- survey::svydesign(
    ids = ~upm,
    strata = ~estrato,
    weights = ~peso_encuesta,
    data = base_svy_horas,
    nest = TRUE
  )
  
  modelo_3_svy_con_horas <- survey::svyglm(
    sedentarismo_min_w99 ~ log_af_total_min_sem +
      edad_c + edad_c2 + sexo + area_res +
      educacion + log_ingreso_pc + pobreza_bin +
      condact_grupo + horas_trabajo,
    design = diseno_encuesta_horas
  )
  
  tabla_sensibilidad_horas <- dplyr::bind_rows(
    extraer_directo_svy(
      modelo_3_svy,
      "Modelo 3 encuesta principal"
    ),
    extraer_directo_svy(
      modelo_3_svy_con_horas,
      "Modelo encuesta con horas_trabajo"
    )
  ) %>%
    dplyr::filter(
      stringr::str_detect(
        term,
        "log_af_total|sexo|edad_c|pobre|ingreso|horas"
      )
    ) %>%
    dplyr::mutate(
      estimate = round(estimate, 3),
      std.error = round(std.error, 3),
      statistic = round(statistic, 3),
      p.value = signif(p.value, 4)
    ) %>%
    dplyr::select(
      modelo,
      term,
      estimate,
      std.error,
      statistic,
      p.value
    )
  
  cat("\nTabla 13.7. Sensibilidad con horas_trabajo\n")
  print(tabla_sensibilidad_horas, n = 100)
  
  saveRDS(
    tabla_sensibilidad_horas,
    "outputs/reporte_final/objetos/tabla_13_7_sensibilidad_horas_trabajo.rds"
  )
  
  saveRDS(
    modelo_3_svy_con_horas,
    "outputs/reporte_final/objetos/modelo_3_svy_con_horas.rds"
  )
  
} else {
  
  cat("\nNo existe horas_trabajo en datos_analiticos_mayores. Se omite sensibilidad con horas.\n")
}


###############################################################
# 13.16 Comparación conceptual MCO vs encuesta compleja
###############################################################

if(file.exists("outputs/reporte_final/objetos/modelo_multiple_ampliado.rds")){
  
  modelo_multiple_mco <- readRDS(
    "outputs/reporte_final/objetos/modelo_multiple_ampliado.rds"
  )
  
  tabla_comparacion_mco_svy <- dplyr::bind_rows(
    broom::tidy(
      modelo_multiple_mco,
      conf.int = TRUE
    ) %>%
      dplyr::mutate(
        modelo = "MCO ampliado"
      ) %>%
      dplyr::select(
        modelo,
        term,
        estimate,
        std.error,
        statistic,
        p.value
      ),
    
    extraer_directo_svy(
      modelo_3_svy,
      "Encuesta compleja"
    ) %>%
      dplyr::select(
        modelo,
        term,
        estimate,
        std.error,
        statistic,
        p.value
      )
  ) %>%
    dplyr::filter(
      term %in% c(
        "log_af_total_min_sem",
        "sexo Mujer",
        "log_ingreso_pc",
        "pobreza_binPOBRE"
      ) |
        stringr::str_detect(term, "educacionSuperior|area_res Rural|condact_grupo")
    ) %>%
    dplyr::mutate(
      estimate = round(estimate, 3),
      std.error = round(std.error, 3),
      statistic = round(statistic, 3),
      p.value = signif(p.value, 4)
    )
  
  cat("\nTabla 13.8. Comparación MCO ampliado vs encuesta compleja\n")
  print(tabla_comparacion_mco_svy, n = 100)
  
  saveRDS(
    tabla_comparacion_mco_svy,
    "outputs/reporte_final/objetos/tabla_13_8_comparacion_mco_svy.rds"
  )
  
} else {
  
  cat("\nNo se encontró modelo_multiple_ampliado.rds. Se omite comparación MCO vs encuesta.\n")
}


###############################################################
# 13.17 Tablas Markdown para insertar en R Markdown
###############################################################

tabla_13_1_md <- capture.output(
  knitr::kable(
    tabla_coeficientes_svy,
    format = "markdown",
    caption = "Tabla 13.1. Coeficientes de modelos ponderados con diseño complejo."
  )
)

writeLines(
  tabla_13_1_md,
  "outputs/reporte_final/tablas/tabla_13_1_coeficientes_svy.md"
)

tabla_13_2_md <- capture.output(
  knitr::kable(
    tabla_ajuste_svy,
    format = "markdown",
    caption = "Tabla 13.2. Ajuste descriptivo de los modelos ponderados."
  )
)

writeLines(
  tabla_13_2_md,
  "outputs/reporte_final/tablas/tabla_13_2_ajuste_svy.md"
)

tabla_13_5_md <- capture.output(
  knitr::kable(
    tabla_sensibilidad_educ_ingreso,
    format = "markdown",
    caption = "Tabla 13.5. Sensibilidad de educación e ingreso en el modelo ponderado."
  )
)

writeLines(
  tabla_13_5_md,
  "outputs/reporte_final/tablas/tabla_13_5_sensibilidad_educacion_ingreso.md"
)

tabla_13_6_md <- capture.output(
  knitr::kable(
    tabla_sensibilidad_pobreza,
    format = "markdown",
    caption = "Tabla 13.6. Sensibilidad de pobreza en el bloque socioeconómico."
  )
)

writeLines(
  tabla_13_6_md,
  "outputs/reporte_final/tablas/tabla_13_6_sensibilidad_pobreza.md"
)

if(exists("tabla_sensibilidad_horas")){
  
  tabla_13_7_md <- capture.output(
    knitr::kable(
      tabla_sensibilidad_horas,
      format = "markdown",
      caption = "Tabla 13.7. Sensibilidad del modelo ponderado con horas de trabajo."
    )
  )
  
  writeLines(
    tabla_13_7_md,
    "outputs/reporte_final/tablas/tabla_13_7_sensibilidad_horas_trabajo.md"
  )
}


###############################################################
# 13.18 Texto interpretativo para el informe final
###############################################################

texto_modelo_encuesta <- c(
  "# Modelo inferencial con encuesta compleja",
  "",
  "El modelo inferencial principal se estimó mediante regresión lineal con diseño complejo de encuesta, utilizando `survey::svyglm`. Esta especificación incorpora el factor de expansión, los estratos y las unidades primarias de muestreo, por lo que resulta más adecuada para la inferencia poblacional que el modelo MCO convencional.",
  "",
  "La variable dependiente fue el sedentarismo diario en minutos winsorizado en el extremo superior. La principal variable explicativa fue el logaritmo de la actividad física total semanal, construida como suma de actividad vigorosa, moderada y caminata o actividad leve.",
  "",
  "Los modelos MCO se conservan como modelos comparativos y para cubrir los requerimientos técnicos de regresión lineal simple y múltiple. No obstante, la discusión sustantiva final debe priorizar el modelo ponderado con diseño complejo.",
  "",
  "El hallazgo central del modelo ponderado es que la actividad física total semanal se asocia negativamente con el sedentarismo diario. Esta relación se mantiene después de controlar por edad, sexo, área de residencia, educación, ingreso per cápita, pobreza y condición de actividad.",
  "",
  "Los controles socioeconómicos deben interpretarse con cautela. Educación e ingreso comparten parte de la variación explicativa asociada a posición socioeconómica, capital humano e inserción ocupacional. Por tanto, sus coeficientes representan asociaciones condicionales, no efectos causales puros e independientes.",
  "",
  "La variable pobreza mostró sensibilidad a la especificación del bloque socioeconómico, por lo que se mantiene como control teórico, pero no se interpreta como predictor robusto. El ingreso per cápita transformado logarítmicamente presentó mayor estabilidad inferencial.",
  "",
  "El análisis de sensibilidad con horas de trabajo debe considerarse una especificación de submuestra laboral. Esta especificación no reemplaza el modelo principal, pero ayuda a delimitar la interpretación de sexo y edad cuadrática, cuyos coeficientes mostraron sensibilidad al control por horas trabajadas."
)

writeLines(
  texto_modelo_encuesta,
  "outputs/reporte_final/textos/texto_modelo_encuesta_compleja.md"
)


###############################################################
# 13.19 Nota de jerarquía final de modelos
###############################################################

nota_jerarquia_modelos <- c(
  "# Jerarquía final de modelos",
  "",
  "El informe final debe distinguir tres niveles de resultados:",
  "",
  "1. Modelos MCO: cumplen funciones pedagógicas, comparativas y de validación técnica de regresión lineal simple y múltiple.",
  "",
  "2. Modelos con errores robustos HC3: corrigen parcialmente la inferencia frente a heterocedasticidad, pero no incorporan el diseño muestral completo.",
  "",
  "3. Modelo con encuesta compleja: constituye la especificación inferencial principal, porque incorpora factor de expansión, estratos y unidades primarias de muestreo.",
  "",
  "La conclusión sustantiva debe basarse en el tercer nivel. El resultado más robusto corresponde a la asociación negativa entre actividad física total semanal y sedentarismo diario.",
  "",
  "Los controles sexo, edad cuadrática, educación, ingreso y pobreza deben interpretarse como asociaciones condicionales y no como efectos causales."
)

writeLines(
  nota_jerarquia_modelos,
  "outputs/reporte_final/textos/nota_jerarquia_final_modelos.md"
)


###############################################################
# 13.20 Guardar modelos principales
###############################################################

saveRDS(
  base_encuesta_modelo,
  "outputs/reporte_final/objetos/base_encuesta_modelo.rds"
)

saveRDS(
  diseno_encuesta,
  "outputs/reporte_final/objetos/diseno_encuesta.rds"
)

saveRDS(
  modelo_1_svy,
  "outputs/reporte_final/objetos/modelo_1_svy.rds"
)

saveRDS(
  modelo_2_svy,
  "outputs/reporte_final/objetos/modelo_2_svy.rds"
)

saveRDS(
  modelo_3_svy,
  "outputs/reporte_final/objetos/modelo_3_svy.rds"
)


###############################################################
# 13.21 Mensaje final
###############################################################

cat("\n============================================================\n")
cat("PASO 13 FINALIZADO\n")
cat("Se prepararon los resultados del modelo con encuesta compleja.\n")
cat("Modelo inferencial principal: Modelo 3 encuesta.\n")
cat("Se generaron tablas RDS, tablas Markdown y textos interpretativos.\n")
cat("Carpeta principal: outputs/reporte_final/\n")
cat("============================================================\n")