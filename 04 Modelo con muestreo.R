###############################################################
# PROYECTO:
# Réplica adaptada de Vári et al. (2025)
# Actividad física, sedentarismo y factores sociodemográficos
#
# SCRIPT:
# 11_modelos_encuesta_compleja_factor_expansion.R
#
# PASO 11:
# Modelización considerando factor de expansión y diseño
# muestral complejo
###############################################################


###############################################################
# 11.1 Paquetes requeridos
###############################################################

paquetes <- c(
  "dplyr",
  "readr",
  "tibble",
  "tidyr",
  "stringr",
  "purrr",
  "survey",
  "broom",
  "modelsummary"
)

instalar <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]

if(length(instalar) > 0){
  install.packages(instalar)
}

library(dplyr)
library(readr)
library(tibble)
library(tidyr)
library(stringr)
library(purrr)
library(survey)
library(broom)
library(modelsummary)


###############################################################
# 11.2 Opciones para encuestas complejas
###############################################################

options(survey.lonely.psu = "adjust")


###############################################################
# 11.3 Crear carpetas de salida
###############################################################

dir.create("outputs/modelos_encuesta", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/diagnostico_encuesta", showWarnings = FALSE, recursive = TRUE)
dir.create("models", showWarnings = FALSE, recursive = TRUE)


###############################################################
# 11.4 Cargar base analítica de mayores de edad
#
# Se usa esta base y no base_modelo_completo porque la base
# de modelamiento del Paso 10 no conservó necesariamente el
# factor de expansión, estrato o conglomerado.
###############################################################

datos_analiticos_mayores <- readRDS(
  "data/processed/03_datos_analiticos_mayores_vari_2025.rds"
)

dim(datos_analiticos_mayores)
names(datos_analiticos_mayores)


###############################################################
# 11.5 Identificar variables de diseño muestral
#
# Revise en consola si los nombres detectados corresponden
# efectivamente a la documentación de la encuesta.
###############################################################

candidatas_peso <- c(
  "fexp",
  "factor_expansion",
  "factor_expansión",
  "peso",
  "ponderador",
  "weight",
  "weights"
)

candidatas_estrato <- c(
  "estrato",
  "strata",
  "estrato_muestreo"
)

candidatas_upm <- c(
  "upm",
  "conglomerado",
  "cluster",
  "psu",
  "unidad_primaria"
)

variable_peso <- intersect(candidatas_peso, names(datos_analiticos_mayores))[1]
variable_estrato <- intersect(candidatas_estrato, names(datos_analiticos_mayores))[1]
variable_upm <- intersect(candidatas_upm, names(datos_analiticos_mayores))[1]

cat("\nVariables de diseño detectadas:\n")
cat("Peso:", variable_peso, "\n")
cat("Estrato:", variable_estrato, "\n")
cat("UPM/Conglomerado:", variable_upm, "\n")

if(is.na(variable_peso)){
  stop("No se detectó variable de factor de expansión. Revise el nombre del ponderador en la base.")
}


###############################################################
# 11.6 Reconstruir variables necesarias para el modelo
###############################################################

base_encuesta <- datos_analiticos_mayores %>%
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
    ),
    
    sexo = droplevels(sexo),
    area_res = droplevels(area_res),
    educacion = droplevels(educacion),
    pobreza_bin = droplevels(pobreza_bin),
    condact_grupo = droplevels(condact_grupo)
  )

###############################################################
# 11.6B Identificador único para auditoría de incluidos/excluidos
###############################################################

base_encuesta <- base_encuesta %>%
  dplyr::mutate(
    id_adulto_modelo = dplyr::row_number()
  )


###############################################################
# 11.7 Crear base de casos completos para modelo principal
#      con variables de diseño
#
# Corrección técnica:
# Se incorpora sedentarismo_min original para calcular
# winsorización ponderada al percentil 99.
# La variable sedentarismo_min_w99 previa se conserva solo como
# trazabilidad de la winsorización no ponderada del pipeline anterior.
###############################################################

if(!"sedentarismo_min" %in% names(base_encuesta)){
  stop("No existe sedentarismo_min en la base. Revise el Paso 8 de construcción de variables.")
}

if(!"sedentarismo_min_w99" %in% names(base_encuesta)){
  stop("No existe sedentarismo_min_w99 en la base. Se requiere conservarla como referencia no ponderada.")
}

variables_modelo_encuesta <- c(
  "id_adulto_modelo",
  "sedentarismo_min",
  "sedentarismo_min_w99",
  "log_af_total_min_sem",
  "edad",
  "sexo",
  "area_res",
  "educacion",
  "log_ingreso_pc",
  "pobreza_bin",
  "condact_grupo",
  variable_peso,
  variable_estrato,
  variable_upm
)

base_encuesta_modelo <- base_encuesta %>%
  dplyr::select(
    dplyr::all_of(variables_modelo_encuesta)
  ) %>%
  tidyr::drop_na(
    sedentarismo_min,
    sedentarismo_min_w99,
    log_af_total_min_sem,
    edad,
    sexo,
    area_res,
    educacion,
    log_ingreso_pc,
    pobreza_bin,
    condact_grupo,
    dplyr::all_of(variable_peso),
    dplyr::all_of(variable_estrato),
    dplyr::all_of(variable_upm)
  ) %>%
  dplyr::mutate(
    peso_encuesta = as.numeric(.data[[variable_peso]])
  ) %>%
  dplyr::filter(
    !is.na(peso_encuesta),
    peso_encuesta > 0,
    !is.na(sedentarismo_min),
    sedentarismo_min >= 0,
    sedentarismo_min <= 1440
  )

###############################################################
# 11.7A Centrado de edad y creación de variable de trazabilidad
#      para winsorización no ponderada previa
###############################################################

media_edad_encuesta <- mean(
  base_encuesta_modelo$edad,
  na.rm = TRUE
)

base_encuesta_modelo <- base_encuesta_modelo %>%
  dplyr::mutate(
    edad_c = edad - media_edad_encuesta,
    edad_c2 = edad_c^2,
    
    # Variable de trazabilidad:
    # sedentarismo_min_w99 corresponde a la winsorización previa
    # no ponderada generada en el pipeline anterior.
    sedentarismo_min_w99_np = sedentarismo_min_w99,
    
    sexo = droplevels(sexo),
    area_res = droplevels(area_res),
    educacion = droplevels(educacion),
    pobreza_bin = droplevels(pobreza_bin),
    condact_grupo = droplevels(condact_grupo)
  )

resumen_base_encuesta <- tibble::tibble(
  indicador = c(
    "Base mayores de edad",
    "Base encuesta modelo principal",
    "Media de edad usada para centrar",
    "Suma del factor de expansión",
    "Número de estratos",
    "Número de UPM"
  ),
  valor = c(
    nrow(datos_analiticos_mayores),
    nrow(base_encuesta_modelo),
    media_edad_encuesta,
    sum(base_encuesta_modelo$peso_encuesta, na.rm = TRUE),
    dplyr::n_distinct(base_encuesta_modelo[[variable_estrato]]),
    dplyr::n_distinct(base_encuesta_modelo[[variable_upm]])
  )
)

print(resumen_base_encuesta)

readr::write_csv(
  resumen_base_encuesta,
  "outputs/diagnostico_encuesta/01_resumen_base_encuesta_modelo.csv"
)

cat("\nVariables creadas en 11.7A:\n")
cat("edad_c:", "edad_c" %in% names(base_encuesta_modelo), "\n")
cat("edad_c2:", "edad_c2" %in% names(base_encuesta_modelo), "\n")
cat("sedentarismo_min_w99_np:", "sedentarismo_min_w99_np" %in% names(base_encuesta_modelo), "\n")

###############################################################
# 11.7B Verificación de variables de diseño muestral
###############################################################

diagnostico_diseno <- tibble::tibble(
  variable = c(variable_peso, variable_estrato, variable_upm),
  rol = c("Peso / factor de expansión", "Estrato", "UPM / conglomerado"),
  n_validos = c(
    sum(!is.na(base_encuesta_modelo[[variable_peso]])),
    sum(!is.na(base_encuesta_modelo[[variable_estrato]])),
    sum(!is.na(base_encuesta_modelo[[variable_upm]]))
  ),
  n_unicos = c(
    dplyr::n_distinct(base_encuesta_modelo[[variable_peso]], na.rm = TRUE),
    dplyr::n_distinct(base_encuesta_modelo[[variable_estrato]], na.rm = TRUE),
    dplyr::n_distinct(base_encuesta_modelo[[variable_upm]], na.rm = TRUE)
  ),
  minimo = c(
    min(base_encuesta_modelo[[variable_peso]], na.rm = TRUE),
    NA_real_,
    NA_real_
  ),
  maximo = c(
    max(base_encuesta_modelo[[variable_peso]], na.rm = TRUE),
    NA_real_,
    NA_real_
  )
)

print(diagnostico_diseno)

readr::write_csv(
  diagnostico_diseno,
  "outputs/diagnostico_encuesta/01B_diagnostico_variables_diseno.csv"
)


###############################################################
# 11.8 Definir diseño muestral complejo
###############################################################

diseno_encuesta <- survey::svydesign(
  ids = as.formula(paste0("~", variable_upm)),
  strata = as.formula(paste0("~", variable_estrato)),
  weights = ~peso_encuesta,
  data = base_encuesta_modelo,
  nest = TRUE
)

summary(diseno_encuesta)

capture.output(
  summary(diseno_encuesta),
  file = "outputs/diagnostico_encuesta/01C_resumen_diseno_encuesta.txt"
)


###############################################################
# 11.8B Corrección 1:
#      Percentil 99 ponderado y winsorización ponderada
###############################################################

p99_sed_no_ponderado <- stats::quantile(
  base_encuesta_modelo$sedentarismo_min,
  probs = 0.99,
  na.rm = TRUE,
  type = 7
)

p99_sed_ponderado_obj <- survey::svyquantile(
  ~sedentarismo_min,
  design = diseno_encuesta,
  quantiles = 0.99,
  na.rm = TRUE,
  ci = FALSE
)

p99_sed_ponderado <- as.numeric(p99_sed_ponderado_obj)

cat("\nPercentil 99 no ponderado de sedentarismo_min:", 
    as.numeric(p99_sed_no_ponderado), "\n")

cat("Percentil 99 ponderado de sedentarismo_min:", 
    p99_sed_ponderado, "\n")

base_encuesta_modelo <- base_encuesta_modelo %>%
  dplyr::mutate(
    sedentarismo_min_w99_pond = pmin(
      sedentarismo_min,
      p99_sed_ponderado
    )
  )

diseno_encuesta <- survey::svydesign(
  ids = as.formula(paste0("~", variable_upm)),
  strata = as.formula(paste0("~", variable_estrato)),
  weights = ~peso_encuesta,
  data = base_encuesta_modelo,
  nest = TRUE
)

auditoria_winsorizacion <- tibble::tibble(
  indicador = c(
    "Percentil 99 no ponderado",
    "Percentil 99 ponderado",
    "Diferencia absoluta p99 ponderado - no ponderado",
    "N casos afectados por winsorización no ponderada previa",
    "N casos afectados por winsorización ponderada",
    "% casos afectados por winsorización no ponderada previa",
    "% casos afectados por winsorización ponderada",
    "Media sedentarismo original",
    "Media sedentarismo w99 no ponderado previo",
    "Media sedentarismo w99 ponderado",
    "Máximo sedentarismo original",
    "Máximo sedentarismo w99 no ponderado previo",
    "Máximo sedentarismo w99 ponderado"
  ),
  valor = c(
    as.numeric(p99_sed_no_ponderado),
    as.numeric(p99_sed_ponderado),
    as.numeric(p99_sed_ponderado - p99_sed_no_ponderado),
    
    sum(
      base_encuesta_modelo$sedentarismo_min >
        as.numeric(p99_sed_no_ponderado),
      na.rm = TRUE
    ),
    
    sum(
      base_encuesta_modelo$sedentarismo_min >
        as.numeric(p99_sed_ponderado),
      na.rm = TRUE
    ),
    
    mean(
      base_encuesta_modelo$sedentarismo_min >
        as.numeric(p99_sed_no_ponderado),
      na.rm = TRUE
    ) * 100,
    
    mean(
      base_encuesta_modelo$sedentarismo_min >
        as.numeric(p99_sed_ponderado),
      na.rm = TRUE
    ) * 100,
    
    mean(base_encuesta_modelo$sedentarismo_min, na.rm = TRUE),
    mean(base_encuesta_modelo$sedentarismo_min_w99_np, na.rm = TRUE),
    mean(base_encuesta_modelo$sedentarismo_min_w99_pond, na.rm = TRUE),
    
    max(base_encuesta_modelo$sedentarismo_min, na.rm = TRUE),
    max(base_encuesta_modelo$sedentarismo_min_w99_np, na.rm = TRUE),
    max(base_encuesta_modelo$sedentarismo_min_w99_pond, na.rm = TRUE)
  )
)

print(auditoria_winsorizacion)

readr::write_csv(
  auditoria_winsorizacion,
  "outputs/diagnostico_encuesta/01D_auditoria_winsorizacion_ponderada.csv"
)

capture.output(
  list(
    p99_sed_no_ponderado = p99_sed_no_ponderado,
    p99_sed_ponderado = p99_sed_ponderado,
    auditoria_winsorizacion = auditoria_winsorizacion,
    resumen_diseno_actualizado = summary(diseno_encuesta)
  ),
  file = "outputs/diagnostico_encuesta/01E_resumen_correccion_winsorizacion_ponderada.txt"
)


###############################################################
# 11.8C Auditoría de casos incluidos versus excluidos
#       respecto al modelo principal con encuesta compleja
#
# Objetivo:
# Comparar la base adulta original con la submuestra efectivamente
# utilizada en el modelo principal, para evaluar posible sesgo de
# selección por casos completos.
###############################################################

dir.create("outputs/auditoria_muestra", showWarnings = FALSE, recursive = TRUE)

ids_incluidos_modelo <- base_encuesta_modelo$id_adulto_modelo

base_auditoria_incl_excl <- base_encuesta %>%
  dplyr::mutate(
    incluido_modelo = dplyr::if_else(
      id_adulto_modelo %in% ids_incluidos_modelo,
      "Incluido en modelo principal",
      "Excluido del modelo principal"
    ),
    incluido_modelo = factor(
      incluido_modelo,
      levels = c(
        "Incluido en modelo principal",
        "Excluido del modelo principal"
      )
    ),
    peso_encuesta = as.numeric(.data[[variable_peso]])
  )

###############################################################
# 11.8C.1 Resumen general de inclusión/exclusión
###############################################################

resumen_inclusion_exclusion <- base_auditoria_incl_excl %>%
  dplyr::count(incluido_modelo, name = "n") %>%
  dplyr::mutate(
    porcentaje_no_ponderado = round(n / sum(n) * 100, 2)
  )

print(resumen_inclusion_exclusion)

readr::write_csv(
  resumen_inclusion_exclusion,
  "outputs/auditoria_muestra/01_resumen_inclusion_exclusion.csv"
)

###############################################################
# 11.8C.2 Base válida para comparación ponderada
#
# Nota:
# Para comparaciones ponderadas se restringe a observaciones con
# peso, estrato y UPM válidos, porque el diseño muestral no puede
# estimarse si estos elementos están ausentes.
###############################################################

base_auditoria_diseno <- base_auditoria_incl_excl %>%
  dplyr::filter(
    !is.na(peso_encuesta),
    peso_encuesta > 0,
    !is.na(.data[[variable_estrato]]),
    !is.na(.data[[variable_upm]])
  )

diseno_auditoria <- survey::svydesign(
  ids = as.formula(paste0("~", variable_upm)),
  strata = as.formula(paste0("~", variable_estrato)),
  weights = ~peso_encuesta,
  data = base_auditoria_diseno,
  nest = TRUE
)

###############################################################
# 11.8C.3 Comparación de variables numéricas
###############################################################

variables_numericas_auditoria <- c(
  "edad",
  "log_ingreso_pc",
  "sedentarismo_min",
  "log_af_total_min_sem"
)

comparar_numerica_no_ponderada <- function(base, variable){
  
  base_tmp <- base %>%
    dplyr::select(incluido_modelo, dplyr::all_of(variable)) %>%
    dplyr::filter(!is.na(.data[[variable]]))
  
  salida <- base_tmp %>%
    dplyr::group_by(incluido_modelo) %>%
    dplyr::summarise(
      n = dplyr::n(),
      media = mean(.data[[variable]], na.rm = TRUE),
      desviacion_estandar = sd(.data[[variable]], na.rm = TRUE),
      mediana = median(.data[[variable]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      variable = variable
    ) %>%
    dplyr::select(
      variable,
      incluido_modelo,
      n,
      media,
      desviacion_estandar,
      mediana
    )
  
  return(salida)
}

tabla_numericas_no_ponderadas <- purrr::map_dfr(
  variables_numericas_auditoria,
  ~ comparar_numerica_no_ponderada(
    base = base_auditoria_incl_excl,
    variable = .x
  )
)

print(tabla_numericas_no_ponderadas)

readr::write_csv(
  tabla_numericas_no_ponderadas,
  "outputs/auditoria_muestra/02_comparacion_numericas_no_ponderada.csv"
)

comparar_numerica_ponderada <- function(diseno, variable){
  
  formula_media <- as.formula(
    paste0("~", variable)
  )
  
  formula_grupo <- ~incluido_modelo
  
  media_pond <- survey::svyby(
    formula_media,
    formula_grupo,
    diseno,
    survey::svymean,
    na.rm = TRUE,
    vartype = c("se", "ci")
  )
  
  salida <- as.data.frame(media_pond) %>%
    tibble::as_tibble() %>%
    dplyr::rename(
      media_ponderada = dplyr::all_of(variable)
    ) %>%
    dplyr::mutate(
      variable = variable
    ) %>%
    dplyr::select(
      variable,
      incluido_modelo,
      media_ponderada,
      dplyr::everything()
    )
  
  return(salida)
}

tabla_numericas_ponderadas <- purrr::map_dfr(
  variables_numericas_auditoria,
  ~ comparar_numerica_ponderada(
    diseno = diseno_auditoria,
    variable = .x
  )
)

print(tabla_numericas_ponderadas)

readr::write_csv(
  tabla_numericas_ponderadas,
  "outputs/auditoria_muestra/03_comparacion_numericas_ponderada.csv"
)

###############################################################
# 11.8C.4 Comparación de variables categóricas
###############################################################

variables_categoricas_auditoria <- c(
  "sexo",
  "area_res",
  "educacion",
  "pobreza_bin",
  "condact_grupo"
)

comparar_categorica_no_ponderada <- function(base, variable){
  
  base %>%
    dplyr::filter(!is.na(.data[[variable]])) %>%
    dplyr::count(
      incluido_modelo,
      categoria = .data[[variable]],
      name = "n"
    ) %>%
    dplyr::group_by(incluido_modelo) %>%
    dplyr::mutate(
      porcentaje_no_ponderado = round(n / sum(n) * 100, 2)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      variable = variable
    ) %>%
    dplyr::select(
      variable,
      incluido_modelo,
      categoria,
      n,
      porcentaje_no_ponderado
    )
}

tabla_categoricas_no_ponderadas <- purrr::map_dfr(
  variables_categoricas_auditoria,
  ~ comparar_categorica_no_ponderada(
    base = base_auditoria_incl_excl,
    variable = .x
  )
)

print(tabla_categoricas_no_ponderadas, n = 200)

readr::write_csv(
  tabla_categoricas_no_ponderadas,
  "outputs/auditoria_muestra/04_comparacion_categoricas_no_ponderada.csv"
)

comparar_categorica_ponderada <- function(diseno, variable){
  
  formula_tabla <- as.formula(
    paste0("~incluido_modelo + ", variable)
  )
  
  tabla_pond <- survey::svytable(
    formula_tabla,
    design = diseno
  )
  
  prop_pond <- prop.table(
    tabla_pond,
    margin = 1
  ) * 100
  
  salida <- as.data.frame(prop_pond) %>%
    tibble::as_tibble() %>%
    dplyr::rename(
      porcentaje_ponderado = Freq,
      categoria = dplyr::all_of(variable)
    ) %>%
    dplyr::mutate(
      variable = variable,
      porcentaje_ponderado = round(porcentaje_ponderado, 2)
    ) %>%
    dplyr::select(
      variable,
      incluido_modelo,
      categoria,
      porcentaje_ponderado
    )
  
  return(salida)
}

tabla_categoricas_ponderadas <- purrr::map_dfr(
  variables_categoricas_auditoria,
  ~ comparar_categorica_ponderada(
    diseno = diseno_auditoria,
    variable = .x
  )
)

print(tabla_categoricas_ponderadas, n = 200)

readr::write_csv(
  tabla_categoricas_ponderadas,
  "outputs/auditoria_muestra/05_comparacion_categoricas_ponderada.csv"
)

###############################################################
# 11.8C.5 Indicadores sintéticos de diferencia
#
# Para variables numéricas:
# Diferencia absoluta de medias ponderadas.
#
# Para variables categóricas:
# Máxima diferencia absoluta en puntos porcentuales ponderados
# entre incluidos y excluidos.
###############################################################

tabla_numericas_sintesis <- tabla_numericas_ponderadas %>%
  dplyr::select(
    variable,
    incluido_modelo,
    media_ponderada
  ) %>%
  tidyr::pivot_wider(
    names_from = incluido_modelo,
    values_from = media_ponderada
  ) %>%
  dplyr::mutate(
    diferencia_absoluta = abs(
      `Incluido en modelo principal` -
        `Excluido del modelo principal`
    ),
    tipo_variable = "Numérica"
  ) %>%
  dplyr::select(
    tipo_variable,
    variable,
    media_incluidos = `Incluido en modelo principal`,
    media_excluidos = `Excluido del modelo principal`,
    diferencia_absoluta
  )

tabla_categoricas_sintesis <- tabla_categoricas_ponderadas %>%
  tidyr::pivot_wider(
    names_from = incluido_modelo,
    values_from = porcentaje_ponderado
  ) %>%
  dplyr::mutate(
    diferencia_pp = abs(
      `Incluido en modelo principal` -
        `Excluido del modelo principal`
    )
  ) %>%
  dplyr::group_by(variable) %>%
  dplyr::summarise(
    maxima_diferencia_pp = max(diferencia_pp, na.rm = TRUE),
    categoria_mayor_diferencia = categoria[which.max(diferencia_pp)],
    porcentaje_incluidos_categoria = `Incluido en modelo principal`[which.max(diferencia_pp)],
    porcentaje_excluidos_categoria = `Excluido del modelo principal`[which.max(diferencia_pp)],
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    tipo_variable = "Categórica"
  ) %>%
  dplyr::select(
    tipo_variable,
    variable,
    categoria_mayor_diferencia,
    porcentaje_incluidos_categoria,
    porcentaje_excluidos_categoria,
    maxima_diferencia_pp
  )

print(tabla_numericas_sintesis)
print(tabla_categoricas_sintesis)

readr::write_csv(
  tabla_numericas_sintesis,
  "outputs/auditoria_muestra/06_sintesis_diferencias_numericas.csv"
)

readr::write_csv(
  tabla_categoricas_sintesis,
  "outputs/auditoria_muestra/07_sintesis_diferencias_categoricas.csv"
)

###############################################################
# 11.8C.6 Tabla compacta para informe
###############################################################

tabla_compacta_informe_numericas <- tabla_numericas_sintesis %>%
  dplyr::mutate(
    incluidos = round(media_incluidos, 2),
    excluidos = round(media_excluidos, 2),
    diferencia = round(diferencia_absoluta, 2),
    indicador = "Media ponderada"
  ) %>%
  dplyr::select(
    variable,
    indicador,
    incluidos,
    excluidos,
    diferencia
  )

tabla_compacta_informe_categoricas <- tabla_categoricas_sintesis %>%
  dplyr::mutate(
    indicador = paste0(
      "Mayor diferencia: ",
      categoria_mayor_diferencia
    ),
    incluidos = round(porcentaje_incluidos_categoria, 2),
    excluidos = round(porcentaje_excluidos_categoria, 2),
    diferencia = round(maxima_diferencia_pp, 2)
  ) %>%
  dplyr::select(
    variable,
    indicador,
    incluidos,
    excluidos,
    diferencia
  )

tabla_compacta_informe <- dplyr::bind_rows(
  tabla_compacta_informe_numericas,
  tabla_compacta_informe_categoricas
)

print(tabla_compacta_informe, n = 100)

readr::write_csv(
  tabla_compacta_informe,
  "outputs/auditoria_muestra/08_tabla_compacta_incluidos_excluidos_informe.csv"
)

###############################################################
# 11.8C.7 Síntesis interpretativa automática
###############################################################

sintesis_auditoria_incl_excl <- tibble::tibble(
  elemento = c(
    "Base de referencia",
    "Base incluida",
    "Criterio de inclusión",
    "Comparación principal",
    "Uso de ponderadores",
    "Archivo principal para informe",
    "Interpretación"
  ),
  descripcion = c(
    "Base analítica de adultos posterior a reconstrucción de variables",
    "Casos completos del modelo principal con diseño muestral válido",
    "Disponibilidad completa de dependiente, actividad física, controles y variables de diseño",
    "Incluidos versus excluidos del modelo principal",
    "Sí, para medias y porcentajes principales",
    "08_tabla_compacta_incluidos_excluidos_informe.csv",
    "Diferencias grandes sugieren posible sesgo de selección por casos completos; diferencias pequeñas respaldan mayor estabilidad de la muestra analítica"
  )
)

print(sintesis_auditoria_incl_excl)

readr::write_csv(
  sintesis_auditoria_incl_excl,
  "outputs/auditoria_muestra/09_sintesis_auditoria_incluidos_excluidos.csv"
)

###############################################################
# 11.9 Estadísticos ponderados descriptivos principales
#      usando sedentarismo winsorizado ponderado
###############################################################

media_sedentarismo_original_pond <- survey::svymean(
  ~sedentarismo_min,
  design = diseno_encuesta,
  na.rm = TRUE
)

media_sedentarismo_w99_np_pond <- survey::svymean(
  ~sedentarismo_min_w99_np,
  design = diseno_encuesta,
  na.rm = TRUE
)

media_sedentarismo_w99_pond <- survey::svymean(
  ~sedentarismo_min_w99_pond,
  design = diseno_encuesta,
  na.rm = TRUE
)

media_af_pond <- survey::svymean(
  ~log_af_total_min_sem,
  design = diseno_encuesta,
  na.rm = TRUE
)

media_edad_pond <- survey::svymean(
  ~edad,
  design = diseno_encuesta,
  na.rm = TRUE
)

total_poblacional_modelo <- survey::svytotal(
  ~I(!is.na(sedentarismo_min_w99_pond)),
  design = diseno_encuesta,
  na.rm = TRUE
)

totales_categoricos_pond <- list(
  sexo = survey::svytable(~sexo, design = diseno_encuesta),
  area_res = survey::svytable(~area_res, design = diseno_encuesta),
  pobreza_bin = survey::svytable(~pobreza_bin, design = diseno_encuesta),
  condact_grupo = survey::svytable(~condact_grupo, design = diseno_encuesta)
)

print(media_sedentarismo_original_pond)
print(media_sedentarismo_w99_np_pond)
print(media_sedentarismo_w99_pond)
print(media_af_pond)
print(media_edad_pond)
print(total_poblacional_modelo)
print(totales_categoricos_pond)

capture.output(
  list(
    media_sedentarismo_original_pond = media_sedentarismo_original_pond,
    media_sedentarismo_w99_np_pond = media_sedentarismo_w99_np_pond,
    media_sedentarismo_w99_pond = media_sedentarismo_w99_pond,
    media_af_pond = media_af_pond,
    media_edad_pond = media_edad_pond,
    total_poblacional_modelo = total_poblacional_modelo,
    totales_categoricos_pond = totales_categoricos_pond
  ),
  file = "outputs/diagnostico_encuesta/02_descriptivos_ponderados.txt"
)


###############################################################
# 11.10 Estimar modelos lineales con diseño muestral complejo
#       Variable dependiente corregida:
#       sedentarismo_min_w99_pond
###############################################################

modelo_1_svy <- survey::svyglm(
  sedentarismo_min_w99_pond ~ log_af_total_min_sem,
  design = diseno_encuesta
)

modelo_2_svy <- survey::svyglm(
  sedentarismo_min_w99_pond ~ log_af_total_min_sem +
    edad_c + edad_c2 + sexo + area_res,
  design = diseno_encuesta
)

modelo_3_svy <- survey::svyglm(
  sedentarismo_min_w99_pond ~ log_af_total_min_sem +
    edad_c + edad_c2 + sexo + area_res +
    educacion + log_ingreso_pc + pobreza_bin +
    condact_grupo,
  design = diseno_encuesta
)

summary(modelo_1_svy)
summary(modelo_2_svy)
summary(modelo_3_svy)

capture.output(
  list(
    modelo_1_svy = summary(modelo_1_svy),
    modelo_2_svy = summary(modelo_2_svy),
    modelo_3_svy = summary(modelo_3_svy)
  ),
  file = "outputs/modelos_encuesta/00_resumen_modelos_svyglm.txt"
)

###############################################################
# 11.10B Modelos de sensibilidad por tratamiento de la variable dependiente
#
# Sensibilidad 2:
# Modelo con sedentarismo original no winsorizado.
#
# Sensibilidad 3:
# Modelo con winsorización no ponderada previa.
#
# Objetivo:
# Evaluar si la conclusión sustantiva depende del tratamiento
# de valores extremos en la cola superior del sedentarismo.
###############################################################

modelo_3_svy_raw <- survey::svyglm(
  sedentarismo_min ~ log_af_total_min_sem +
    edad_c + edad_c2 + sexo + area_res +
    educacion + log_ingreso_pc + pobreza_bin +
    condact_grupo,
  design = diseno_encuesta
)

modelo_3_svy_w99_np <- survey::svyglm(
  sedentarismo_min_w99_np ~ log_af_total_min_sem +
    edad_c + edad_c2 + sexo + area_res +
    educacion + log_ingreso_pc + pobreza_bin +
    condact_grupo,
  design = diseno_encuesta
)

summary(modelo_3_svy_raw)
summary(modelo_3_svy_w99_np)

capture.output(
  list(
    modelo_3_svy_raw = summary(modelo_3_svy_raw),
    modelo_3_svy_w99_np = summary(modelo_3_svy_w99_np)
  ),
  file = "outputs/modelos_encuesta/00B_resumen_modelos_sensibilidad_dependiente.txt"
)


###############################################################
# 11.11 Extraer coeficientes de modelos con diseño complejo
#       Versión corregida
###############################################################

extraer_coef_svy <- function(modelo_svy, nombre_modelo){
  
  resumen <- summary(modelo_svy)
  coefs <- as.data.frame(resumen$coefficients)
  
  df_resid <- stats::df.residual(modelo_svy)
  t_critico <- qt(0.975, df = df_resid)
  
  coefs %>%
    tibble::rownames_to_column("term") %>%
    tibble::as_tibble() %>%
    dplyr::rename(
      estimate = Estimate,
      std.error = `Std. Error`,
      statistic = `t value`,
      p.value = `Pr(>|t|)`
    ) %>%
    dplyr::mutate(
      modelo = nombre_modelo,
      df_residual = df_resid,
      conf.low = estimate - t_critico * std.error,
      conf.high = estimate + t_critico * std.error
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

coeficientes_svy <- dplyr::bind_rows(
  extraer_coef_svy(modelo_1_svy, "Modelo 1 encuesta: w99 ponderado"),
  extraer_coef_svy(modelo_2_svy, "Modelo 2 encuesta: w99 ponderado"),
  extraer_coef_svy(modelo_3_svy, "Modelo 3 encuesta: w99 ponderado")
)

print(coeficientes_svy, n = 200)

readr::write_csv(
  coeficientes_svy,
  "outputs/modelos_encuesta/01_coeficientes_modelos_encuesta.csv"
)


###############################################################
# 11.12 Pruebas de términos y bloques con diseño complejo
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

print(test_af_modelo_3)
print(test_bloque_edad)
print(test_bloque_sociodemografico)
print(test_bloque_educacion)
print(test_bloque_socioeconomico)
print(test_bloque_condact)

capture.output(
  list(
    actividad_fisica = test_af_modelo_3,
    edad = test_bloque_edad,
    sociodemografico = test_bloque_sociodemografico,
    educacion = test_bloque_educacion,
    socioeconomico = test_bloque_socioeconomico,
    condicion_actividad = test_bloque_condact
  ),
  file = "outputs/modelos_encuesta/02_pruebas_bloques_modelo_3_encuesta.txt"
)


###############################################################
# 11.13 Guardar modelos corregidos y base de encuesta corregida
###############################################################

saveRDS(
  modelo_1_svy,
  "models/modelo_1_svy_w99_ponderado_vari_2025.rds"
)

saveRDS(
  modelo_2_svy,
  "models/modelo_2_svy_w99_ponderado_vari_2025.rds"
)

saveRDS(
  modelo_3_svy,
  "models/modelo_3_svy_w99_pond_principal_vari_2025.rds"
)

saveRDS(
  modelo_3_svy_raw,
  "models/modelo_3_svy_raw_sensibilidad_vari_2025.rds"
)

saveRDS(
  modelo_3_svy_w99_np,
  "models/modelo_3_svy_w99_np_trazabilidad_vari_2025.rds"
)

saveRDS(
  base_encuesta_modelo,
  "data/processed/05_base_encuesta_modelo_w99_ponderado_vari_2025.rds"
)

readr::write_csv(
  base_encuesta_modelo,
  "data/processed/05_base_encuesta_modelo_w99_ponderado_vari_2025.csv"
)


###############################################################
# 11.14 Síntesis técnica del Paso 11 corregido
###############################################################

sintesis_paso_11_corregido <- tibble::tibble(
  elemento = c(
    "Variable dependiente original",
    "Variable dependiente previa",
    "Nueva variable dependiente principal",
    "Criterio de corrección",
    "Percentil 99 no ponderado",
    "Percentil 99 ponderado",
    "Modelo principal",
    "Diseño muestral",
    "Estimador"
  ),
  decision = c(
    "sedentarismo_min",
    "sedentarismo_min_w99_np",
    "sedentarismo_min_w99_pond",
    "Winsorización superior al percentil 99 ponderado por diseño muestral",
    as.character(round(as.numeric(p99_sed_no_ponderado), 4)),
    as.character(round(as.numeric(p99_sed_ponderado), 4)),
    "Modelo 3 encuesta con sedentarismo_min_w99_pond",
    paste0(
      "ids = ", variable_upm,
      "; strata = ", variable_estrato,
      "; weights = ", variable_peso
    ),
    "survey::svyglm"
  )
)

print(sintesis_paso_11_corregido)

readr::write_csv(
  sintesis_paso_11_corregido,
  "outputs/modelos_encuesta/03_sintesis_paso_11_corregido.csv"
)

cat("\n============================================================\n")
cat("PASO 11 CORREGIDO FINALIZADO\n")
cat("Se calculó el percentil 99 ponderado de sedentarismo_min.\n")
cat("Se creó sedentarismo_min_w99_pond.\n")
cat("Se reestimaron los modelos svyglm con la nueva dependiente principal.\n")
cat("Modelo principal corregido: modelo_3_svy.\n")
cat("============================================================\n")


###############################################################
# Modelo ponderado adicional con horas_trabajo
# Solo para evaluación en consola
###############################################################

base_svy_horas <- datos_analiticos_mayores %>%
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
    horas_trabajo,
    peso_encuesta,
    estrato,
    upm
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

summary(modelo_3_svy_con_horas)


comparacion_principal_horas <- dplyr::bind_rows(
  extraer_directo_svy(
    modelo_3_svy,
    "Modelo 3 ponderado principal"
  ),
  extraer_directo_svy(
    modelo_3_svy_con_horas,
    "Modelo ponderado con horas_trabajo"
  )
) %>%
  dplyr::filter(
    stringr::str_detect(
      term,
      "sexo|edad_c|pobre|ingreso|af_total|horas"
    )
  ) %>%
  dplyr::select(
    modelo,
    term,
    estimate,
    std.error,
    statistic,
    p.value
  )

print(comparacion_principal_horas, n = 100)


library(tidyverse)
library(grid)

# ------------------------------------------------------------
# 1. Datos
# Reemplazar por sus valores reales
# ------------------------------------------------------------

coef_af <- tribble(
  ~modelo,                                      ~beta,  ~ic_inf, ~ic_sup, ~grupo,
  "Main: svyglm w99 weighted",                  -20.5,  -23.8,   -17.1,   "Main model (svyglm)",
  "Comparative: OLS-HC3",                       -20.0,  -21.7,   -18.3,   "Sensitivity / comparative",
  "Sensitivity 1: OLS-HC3 + work hours",        -20.8,  -23.0,   -18.5,   "Sensitivity / comparative",
  "Sensitivity 2: svyglm unwinsorized",         -21.3,  -24.9,   -17.7,   "Sensitivity / comparative",
  "Sensitivity 3: svyglm unweighted wins.",     -21.1,  -24.7,   -17.5,   "Sensitivity / comparative"
) %>%
  mutate(
    modelo = factor(modelo, levels = rev(modelo)),
    y = c(5, 4, 3, 2, 1),
    grupo = factor(
      grupo,
      levels = c("Main model (svyglm)", "Sensitivity / comparative")
    ),
    
    # Colores de borde
    col_borde = case_when(
      grupo == "Main model (svyglm)" ~ "#2B6DAA",
      TRUE ~ "#8E8C84"
    ),
    
    # Colores de relleno más tenues
    col_relleno = case_when(
      grupo == "Main model (svyglm)" ~ "#BFD7EE",
      TRUE ~ "#D8D7D2"
    )
  )

# ------------------------------------------------------------
# 2. Parámetros visuales
# ------------------------------------------------------------

alto_barra <- 0.22   # grosor de la barra rellena
alto_ic    <- 0.14   # medio alto para topes de IC

# ------------------------------------------------------------
# 3. Gráfico
# ------------------------------------------------------------

figura_1 <- ggplot(coef_af) +
  
  # Línea vertical en beta = 0
  geom_vline(
    xintercept = 0,
    linewidth = 0.6,
    linetype = "dashed",
    color = "#7C7C7C"
  ) +
  
  # Líneas guía verticales
  geom_vline(
    xintercept = c(-25, -20, -15, -10, -5),
    linewidth = 0.35,
    linetype = "dotted",
    color = "#CFCFCF"
  ) +
  
  # Barra rellena desde beta hasta 0
  geom_rect(
    aes(
      xmin = beta,
      xmax = 0,
      ymin = y - alto_barra / 2,
      ymax = y + alto_barra / 2,
      fill = grupo,
      color = grupo
    ),
    linewidth = 1.4
  ) +
  
  # Intervalo de confianza
  geom_segment(
    aes(
      x = ic_inf,
      xend = ic_sup,
      y = y,
      yend = y,
      color = grupo
    ),
    linewidth = 1.1
  ) +
  
  # Tope izquierdo del IC
  geom_segment(
    aes(
      x = ic_inf,
      xend = ic_inf,
      y = y - alto_ic,
      yend = y + alto_ic,
      color = grupo
    ),
    linewidth = 1.1
  ) +
  
  # Tope derecho del IC
  geom_segment(
    aes(
      x = ic_sup,
      xend = ic_sup,
      y = y - alto_ic,
      yend = y + alto_ic,
      color = grupo
    ),
    linewidth = 1.1
  ) +
  
  # Punto del coeficiente
  geom_point(
    aes(
      x = beta,
      y = y,
      fill = grupo,
      color = grupo
    ),
    shape = 21,
    size = 3.5,
    stroke = 1
  ) +
  
  scale_y_continuous(
    breaks = coef_af$y,
    labels = coef_af$modelo,
    expand = expansion(mult = c(0.06, 0.08))
  ) +
  
  scale_x_continuous(
    limits = c(-28, 2),
    breaks = c(-28, -25, -20, -15, -10, -5, 0, 2),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  
  scale_fill_manual(
    values = c(
      "Main model (svyglm)" = "#BFD7EE",
      "Sensitivity / comparative" = "#D8D7D2"
    ),
    name = NULL
  ) +
  
  scale_color_manual(
    values = c(
      "Main model (svyglm)" = "#2B6DAA",
      "Sensitivity / comparative" = "#8E8C84"
    ),
    name = NULL
  ) +
  
  labs(
    x = expression(beta~"(minutes/day)"),
    y = NULL,
    caption = "Bars show coefficient magnitude toward the reference value β = 0. Thin horizontal lines indicate 95% confidence intervals."
  ) +
  
  theme_minimal(base_size = 11) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    
    legend.position = "top",
    legend.justification = "left",
    legend.direction = "horizontal",
    legend.key = element_rect(fill = "white", color = NA),
    legend.text = element_text(size = 10, color = "#333333"),
    
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    
    axis.text.y = element_text(size = 10, color = "#333333"),
    axis.text.x = element_text(size = 9, color = "#555555"),
    axis.title.x = element_text(size = 10, color = "#333333", margin = margin(t = 6)),
    
    plot.caption = element_text(
      size = 8.5,
      color = "#555555",
      hjust = 0.5,
      margin = margin(t = 10)
    ),
    
    plot.margin = margin(8, 18, 8, 12)
  ) +
  
  coord_cartesian(clip = "off")

figura_1
