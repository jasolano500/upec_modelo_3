###############################################################
# PROYECTO:
# Modelos lineales con base 2024
# Tema: Actividad física, sedentarismo y condiciones socioeconómicas
#
# SCRIPT 01:
# Escaneo de variables, clasificación estadística y selección
# preliminar de variables dependientes e independientes
#
# Objetivo:
# 1. Inspeccionar todas las variables de la base.
# 2. Identificar naturaleza estadística y configuración.
# 3. Detectar variables cuantitativas continuas candidatas a Y.
# 4. Proponer tres variables dependientes potenciales.
# 5. Identificar variables independientes candidatas con respaldo
#    conceptual desde economía de la salud, economía laboral,
#    capital humano y condiciones socioeconómicas.
###############################################################


###############################################################
# 1. Paquetes requeridos
###############################################################

paquetes <- c(
  "dplyr",
  "tibble",
  "purrr",
  "stringr",
  "haven",
  "labelled",
  "readr",
  "janitor"
)

instalar <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]

if(length(instalar) > 0){
  install.packages(instalar)
}

library(dplyr)
library(tibble)
library(purrr)
library(stringr)
library(haven)
library(labelled)
library(readr)
library(janitor)


###############################################################
# 2. Definir base de trabajo
###############################################################

# La base ya fue importada desde SPSS con haven::read_sav().
# En el entorno aparece como:
# X1_BDD_ACTIVIDAD_FISICA_2024_12_SPSS

datos_originales <- X1_BDD_ACTIVIDAD_FISICA_2024_12_SPSS

# Verificaciones iniciales
dim(datos_originales)
names(datos_originales)
glimpse(datos_originales)


###############################################################
# 3. Crear carpetas de salida
###############################################################

dir.create("outputs", showWarnings = FALSE)
dir.create("outputs/tablas", showWarnings = FALSE)
dir.create("outputs/diagnostico", showWarnings = FALSE)
dir.create("data", showWarnings = FALSE)
dir.create("data/processed", showWarnings = FALSE)


###############################################################
# 4. Funciones auxiliares para escaneo de variables
###############################################################

###############################################################
# 4.1 Extraer etiqueta de variable SPSS, si existe
###############################################################

extraer_etiqueta_variable <- function(x){
  
  etiqueta <- attr(x, "label")
  
  if(is.null(etiqueta)){
    return(NA_character_)
  } else {
    return(as.character(etiqueta))
  }
}


###############################################################
# 4.2 Extraer etiquetas de valores SPSS, si existen
###############################################################

extraer_etiquetas_valores <- function(x){
  
  etiquetas <- attr(x, "labels")
  
  if(is.null(etiquetas)){
    return(NA_character_)
  } else {
    salida <- paste(
      paste0(names(etiquetas), "=", as.character(etiquetas)),
      collapse = " | "
    )
    return(salida)
  }
}


###############################################################
# 4.3 Determinar clase principal de R
###############################################################

clase_principal <- function(x){
  
  paste(class(x), collapse = " | ")
}


###############################################################
# 4.4 Conversión numérica segura
#
# Propósito:
# Convertir a numérico solo aquellas variables que realmente
# pueden interpretarse como numéricas.
#
# Evita errores con variables SPSS tipo:
# haven_labelled + character
# Ejemplo: panelm, vivienda, hogar, p01.
###############################################################

convertir_numerico_seguro <- function(x){
  
  x_base <- unclass(x)
  
  # Caso 1: variables numéricas o enteras
  if(is.numeric(x_base) || is.integer(x_base)){
    return(as.numeric(x_base))
  }
  
  # Caso 2: variables factor
  if(is.factor(x_base)){
    return(suppressWarnings(as.numeric(as.character(x_base))))
  }
  
  # Caso 3: variables character con apariencia numérica
  if(is.character(x_base)){
    
    x_no_na <- x_base[!is.na(x_base)]
    
    if(length(x_no_na) == 0){
      return(rep(NA_real_, length(x_base)))
    }
    
    patron_numerico <- "^[-+]?[0-9]*\\.?[0-9]+$"
    
    if(all(stringr::str_detect(x_no_na, patron_numerico))){
      return(suppressWarnings(as.numeric(x_base)))
    } else {
      return(rep(NA_real_, length(x_base)))
    }
  }
  
  # Caso residual: no convertible
  return(rep(NA_real_, length(x_base)))
}


###############################################################
# 4.5 Clasificar naturaleza estadística preliminar
#
# Clasificación orientada al análisis estadístico y econométrico:
# - Variables cuantitativas continuas o de conteo.
# - Variables discretas o categóricas codificadas.
# - Variables categóricas etiquetadas.
# - Identificadores o códigos textuales.
###############################################################

clasificar_variable <- function(x){
  
  x_base <- unclass(x)
  n_unicos <- length(unique(x_base[!is.na(x_base)]))
  
  # Variables importadas desde SPSS con etiquetas
  if(inherits(x, "haven_labelled")){
    
    if(is.character(x_base)){
      
      if(n_unicos <= 20){
        return("Categórica etiquetada textual")
      } else {
        return("Identificador/código textual etiquetado")
      }
    }
    
    if(is.numeric(x_base) || is.integer(x_base)){
      
      if(n_unicos <= 15){
        return("Categórica etiquetada numérica")
      } else {
        return("Numérica etiquetada")
      }
    }
  }
  
  # Variables numéricas no etiquetadas
  if(is.numeric(x_base) || is.integer(x_base)){
    
    if(n_unicos <= 10){
      return("Cuantitativa discreta / categórica codificada")
    } else {
      return("Cuantitativa continua o de conteo")
    }
  }
  
  # Variables factor
  if(is.factor(x_base)){
    return("Categórica factor")
  }
  
  # Variables character
  if(is.character(x_base)){
    
    if(n_unicos > 50){
      return("Identificador/código textual")
    } else {
      return("Categórica textual")
    }
  }
  
  return("Otra")
}


###############################################################
# 4.6 Calcular estadísticos básicos según tipo de variable
#
# Esta función genera una fila resumen por cada variable:
# - nombre;
# - etiqueta SPSS;
# - clase de R;
# - naturaleza preliminar;
# - etiquetas de valores;
# - valores válidos y perdidos;
# - número de valores únicos;
# - mínimos, máximos, media y desviación estándar cuando procede.
###############################################################

resumen_variable <- function(nombre, x, n_total){
  
  x_base <- unclass(x)
  x_num <- convertir_numerico_seguro(x)
  tiene_num_validos <- any(!is.na(x_num))
  
  tibble::tibble(
    variable = nombre,
    etiqueta_variable = extraer_etiqueta_variable(x),
    clase_r = clase_principal(x),
    naturaleza_preliminar = clasificar_variable(x),
    etiquetas_valores = extraer_etiquetas_valores(x),
    
    n_total = n_total,
    n_validos = sum(!is.na(x_base)),
    n_perdidos = sum(is.na(x_base)),
    pct_perdidos = round(mean(is.na(x_base)) * 100, 2),
    n_unicos = length(unique(x_base[!is.na(x_base)])),
    
    minimo = if(tiene_num_validos) {
      suppressWarnings(min(x_num, na.rm = TRUE))
    } else {
      NA_real_
    },
    
    maximo = if(tiene_num_validos) {
      suppressWarnings(max(x_num, na.rm = TRUE))
    } else {
      NA_real_
    },
    
    media = if(tiene_num_validos) {
      suppressWarnings(mean(x_num, na.rm = TRUE))
    } else {
      NA_real_
    },
    
    desviacion_estandar = if(tiene_num_validos) {
      suppressWarnings(sd(x_num, na.rm = TRUE))
    } else {
      NA_real_
    }
  )
}


###############################################################
# 4.7 Prueba de funcionamiento sobre variable problemática
#
# Esta prueba permite confirmar que el Paso 4 maneja correctamente
# variables haven_labelled de tipo character, como panelm.
###############################################################

resumen_variable(
  nombre = "panelm",
  x = datos_originales$panelm,
  n_total = nrow(datos_originales)
)


###############################################################
# 5. Escaneo completo de todas las variables
###############################################################

n_total <- nrow(datos_originales)

diccionario_variables <- purrr::map_dfr(
  names(datos_originales),
  ~ resumen_variable(
    nombre = .x,
    x = datos_originales[[.x]],
    n_total = n_total
  )
) %>%
  dplyr::arrange(variable)

# Visualización inicial
print(diccionario_variables, n = 50)

# Exportar diccionario general
readr::write_csv(
  diccionario_variables,
  "outputs/diagnostico/01_diccionario_variables_completo.csv"
)


###############################################################
# 6. Identificación preliminar de variables cuantitativas
#    candidatas a variables dependientes
###############################################################

variables_cuantitativas_candidatas <- diccionario_variables %>%
  filter(
    naturaleza_preliminar %in% c(
      "Cuantitativa continua o de conteo",
      "Numérica etiquetada"
    ),
    n_validos > 100,
    n_unicos >= 15,
    pct_perdidos <= 60,
    !stringr::str_detect(
      variable,
      "id_|conglomerado|vivienda|hogar|panelm|upm|estrato|ciudad|fexp"
    )
  ) %>%
  arrange(desc(n_validos), pct_perdidos)

print(variables_cuantitativas_candidatas, n = 100)

readr::write_csv(
  variables_cuantitativas_candidatas,
  "outputs/diagnostico/02_variables_cuantitativas_candidatas_Y.csv"
)

###############################################################
# 7. Exploración basada en estudio de Vári et al. (2025)
#    Actividad física, sedentarismo y variables sociodemográficas
###############################################################

###############################################################
# 7.1 Exploración específica del módulo de actividad física
###############################################################

variables_af <- diccionario_variables %>%
  dplyr::filter(stringr::str_detect(variable, "^af")) %>%
  dplyr::arrange(variable)

print(variables_af, n = 100)

readr::write_csv(
  variables_af,
  "outputs/diagnostico/03_variables_modulo_actividad_fisica.csv"
)


###############################################################
# 7.2 Identificación de variables necesarias para construir
#     sedentarismo y actividad física
###############################################################

variables_af_clave <- diccionario_variables %>%
  dplyr::filter(
    variable %in% c(
      "af101",
      "af102h", "af102m",
      "af201cod", "af201d", "af201h", "af201m",
      "af202cod", "af202d", "af202h", "af202m",
      "af203cod", "af203d", "af203h", "af203m",
      "af204h", "af204m"
    )
  ) %>%
  dplyr::mutate(
    uso_analitico = dplyr::case_when(
      variable == "af101" ~ "Días con actividad física; posible variable dependiente secundaria o explicativa.",
      variable %in% c("af102h", "af102m") ~ "Tiempo diario asociado a actividad física; revisar pertinencia según etiqueta.",
      variable %in% c("af201cod", "af201d", "af201h", "af201m") ~ "Construcción de minutos semanales de actividad vigorosa.",
      variable %in% c("af202cod", "af202d", "af202h", "af202m") ~ "Construcción de minutos semanales de actividad moderada.",
      variable %in% c("af203cod", "af203d", "af203h", "af203m") ~ "Construcción de minutos semanales de caminata.",
      variable %in% c("af204h", "af204m") ~ "Construcción de minutos diarios de sedentarismo.",
      TRUE ~ "Variable del módulo de actividad física."
    ),
    decision_modelamiento = dplyr::case_when(
      variable %in% c("af204h", "af204m") ~ "No usar aislada; combinar en sedentarismo_min.",
      variable %in% c("af201d", "af201h", "af201m") ~ "No usar aislada; combinar en vigorosa_min_sem.",
      variable %in% c("af202d", "af202h", "af202m") ~ "No usar aislada; combinar en moderada_min_sem.",
      variable %in% c("af203d", "af203h", "af203m") ~ "No usar aislada; combinar en caminata_min_sem.",
      variable %in% c("af201cod", "af202cod", "af203cod") ~ "Usar para asignar cero minutos cuando la persona declara no realizar la actividad.",
      variable == "af101" ~ "Usar con cautela; es discreta y acotada entre 0 y 7.",
      TRUE ~ "Revisar después de depuración."
    )
  )

print(variables_af_clave, n = 100)

readr::write_csv(
  variables_af_clave,
  "outputs/diagnostico/04_variables_af_clave_para_construccion.csv"
)


###############################################################
# 7.3 Exploración de variables sociodemográficas y económicas
#     compatibles con Vári et al. (2025)
###############################################################

variables_sociodemograficas_vari <- diccionario_variables %>%
  dplyr::filter(
    variable %in% c(
      "area",
      "p02",
      "p03",
      "p06",
      "nnivins",
      "p10a",
      "p10b",
      "ingpc",
      "pobreza",
      "epobreza",
      "condact",
      "empleo",
      "desempleo",
      "p24",
      "p45",
      "p51a",
      "rama1",
      "grupo1"
    )
  ) %>%
  dplyr::mutate(
    bloque_teorico = dplyr::case_when(
      variable %in% c("p02") ~ "Género y roles sociales",
      variable %in% c("p03") ~ "Ciclo de vida",
      variable %in% c("area") ~ "Territorio y residencia",
      variable %in% c("nnivins", "p10a", "p10b") ~ "Capital humano",
      variable %in% c("ingpc", "pobreza", "epobreza") ~ "Condición socioeconómica",
      variable %in% c("condact", "empleo", "desempleo", "p24", "p45", "p51a") ~ "Restricción laboral y asignación del tiempo",
      variable %in% c("rama1", "grupo1") ~ "Estructura ocupacional",
      variable %in% c("p06") ~ "Estructura familiar / estado civil",
      TRUE ~ "Control sociodemográfico"
    ),
    uso_modelo = dplyr::case_when(
      variable == "p02" ~ "Control principal: sexo.",
      variable == "p03" ~ "Control principal: edad y edad al cuadrado.",
      variable == "area" ~ "Control principal: residencia urbana/rural.",
      variable == "nnivins" ~ "Control principal: nivel de instrucción.",
      variable == "ingpc" ~ "Control principal: ingreso per cápita; usar preferentemente log_ingreso_pc.",
      variable == "pobreza" ~ "Control alternativo o complementario de vulnerabilidad socioeconómica.",
      variable == "condact" ~ "Control laboral relevante para asignación del tiempo.",
      variable == "empleo" ~ "Control laboral; revisar pérdida de información.",
      variable == "p24" ~ "Horas de trabajo; posible proxy de restricción temporal.",
      variable %in% c("rama1", "grupo1") ~ "Usar con cautela; variables categóricas ocupacionales con muchas categorías.",
      TRUE ~ "Variable complementaria; revisar después de depuración."
    )
  )

print(variables_sociodemograficas_vari, n = 100)

readr::write_csv(
  variables_sociodemograficas_vari,
  "outputs/diagnostico/05_variables_sociodemograficas_vari.csv"
)


###############################################################
# 7.4 Matriz conceptual de variables para réplica adaptada
#     de Vári et al. (2025)
###############################################################

matriz_replicacion_vari <- tibble::tibble(
  componente_estudio = c(
    "Variable dependiente principal",
    "Variable dependiente alternativa",
    "Actividad física vigorosa",
    "Actividad física moderada",
    "Caminata",
    "Actividad física total",
    "Sexo",
    "Edad",
    "Residencia",
    "Educación",
    "Ingreso",
    "Pobreza",
    "Condición laboral",
    "Horas de trabajo"
  ),
  variable_base = c(
    "af204h + af204m",
    "af101",
    "af201cod + af201d + af201h + af201m",
    "af202cod + af202d + af202h + af202m",
    "af203cod + af203d + af203h + af203m",
    "vigorosa_min_sem + moderada_min_sem + caminata_min_sem",
    "p02",
    "p03",
    "area",
    "nnivins",
    "ingpc",
    "pobreza",
    "condact",
    "p24"
  ),
  variable_a_construir = c(
    "sedentarismo_min",
    "dias_af",
    "vigorosa_min_sem",
    "moderada_min_sem",
    "caminata_min_sem",
    "af_total_min_sem",
    "sexo",
    "edad, edad2",
    "area_res",
    "educacion",
    "log_ingreso_pc",
    "pobreza_bin",
    "condact_cat",
    "horas_trabajo"
  ),
  justificacion_teorica = c(
    "Tiempo diario sentado como resultado principal de sedentarismo.",
    "Frecuencia semanal de actividad física; variable discreta de apoyo.",
    "Componente de actividad física de mayor intensidad.",
    "Componente de actividad física intermedia.",
    "Componente de movilidad activa.",
    "Indicador agregado del volumen semanal de actividad física.",
    "Diferencias por roles sociales, uso del tiempo y patrones de actividad.",
    "Efecto de ciclo de vida sobre sedentarismo y actividad física.",
    "Diferencias territoriales en acceso, movilidad y estilos de vida.",
    "Capital humano asociado a información, preferencias y ocupación.",
    "Restricción presupuestaria y acceso a oportunidades de actividad.",
    "Condición de vulnerabilidad socioeconómica.",
    "Asignación del tiempo entre trabajo, ocio y actividad física.",
    "Restricción temporal directa asociada a jornadas laborales."
  ),
  decision = c(
    "Usar como Y principal.",
    "Usar como Y secundaria o análisis descriptivo.",
    "Construir como X o componente de actividad total.",
    "Construir como X o componente de actividad total.",
    "Construir como X o componente de actividad total.",
    "Usar como X principal en modelo simple y múltiple.",
    "Usar como control.",
    "Usar como control lineal y cuadrático.",
    "Usar como control.",
    "Usar como control.",
    "Usar como control económico transformado.",
    "Usar como control socioeconómico.",
    "Usar como control laboral.",
    "Usar con cautela por pérdida de datos."
  )
)

print(matriz_replicacion_vari, n = 100)

readr::write_csv(
  matriz_replicacion_vari,
  "outputs/diagnostico/06_matriz_replicacion_vari_2025.csv"
)


###############################################################
# 7.5 Síntesis de decisión metodológica
###############################################################

cat("\n============================================================\n")
cat("PASO 7 FINALIZADO\n")
cat("Resultado metodológico:\n")
cat("1. Se identificaron las variables del módulo de actividad física.\n")
cat("2. Se definieron las variables base para construir sedentarismo y actividad física.\n")
cat("3. Se identificaron variables sociodemográficas y económicas compatibles con Vári et al. (2025).\n")
cat("4. Se generó una matriz conceptual para réplica adaptada.\n")
cat("5. La variable dependiente principal recomendada es sedentarismo_min.\n")
cat("============================================================\n")


###############################################################
# 8. Construcción de variables analíticas depuradas
#    Réplica adaptada del enfoque de Vári et al. (2025)
###############################################################

###############################################################
# 8.1 Función auxiliar para convertir variables SPSS a numéricas
###############################################################

a_num <- function(x){
  suppressWarnings(as.numeric(unclass(x)))
}


###############################################################
# 8.2 Construcción inicial de variables numéricas y categóricas
###############################################################

datos_analiticos <- datos_originales %>%
  dplyr::mutate(
    af101_num = a_num(af101),
    
    af102h_num = a_num(af102h),
    af102m_num = a_num(af102m),
    
    af201cod_num = a_num(af201cod),
    af201d_num   = a_num(af201d),
    af201h_num   = a_num(af201h),
    af201m_num   = a_num(af201m),
    
    af202cod_num = a_num(af202cod),
    af202d_num   = a_num(af202d),
    af202h_num   = a_num(af202h),
    af202m_num   = a_num(af202m),
    
    af203cod_num = a_num(af203cod),
    af203d_num   = a_num(af203d),
    af203h_num   = a_num(af203h),
    af203m_num   = a_num(af203m),
    
    af204h_num = a_num(af204h),
    af204m_num = a_num(af204m),
    
    edad = a_num(p03),
    ingreso_pc = as.numeric(ingpc),
    pobreza_num = a_num(pobreza),
    epobreza_num = a_num(epobreza),
    condact_num = a_num(condact),
    empleo_num = a_num(empleo),
    horas_trabajo_raw = a_num(p24)
  ) %>%
  
  #############################################################
# 8.3 Recodificación de códigos especiales del módulo AF
#############################################################

dplyr::mutate(
  dplyr::across(
    c(
      af101_num,
      af102h_num, af102m_num,
      af201cod_num, af201d_num, af201h_num, af201m_num,
      af202cod_num, af202d_num, af202h_num, af202m_num,
      af203cod_num, af203d_num, af203h_num, af203m_num,
      af204h_num, af204m_num
    ),
    ~ dplyr::case_when(
      .x %in% c(88, 99) ~ NA_real_,
      TRUE ~ .x
    )
  )
) %>%
  
  #############################################################
# 8.4 Recodificación de variables laborales y económicas
#############################################################

dplyr::mutate(
  horas_trabajo = dplyr::case_when(
    horas_trabajo_raw %in% c(88, 99, 999, 9999) ~ NA_real_,
    horas_trabajo_raw < 0 ~ NA_real_,
    horas_trabajo_raw > 112 ~ NA_real_,
    TRUE ~ horas_trabajo_raw
  ),
  
  ingreso_pc = dplyr::case_when(
    is.na(ingreso_pc) ~ NA_real_,
    ingreso_pc < 0 ~ NA_real_,
    ingreso_pc >= 999999 ~ NA_real_,
    TRUE ~ ingreso_pc
  ),
  
  log_ingreso_pc = log(ingreso_pc + 1)
) %>%
  
  #############################################################
# 8.5 Validaciones lógicas de rango
#############################################################

dplyr::mutate(
  af101_num = dplyr::case_when(
    af101_num < 0 | af101_num > 7 ~ NA_real_,
    TRUE ~ af101_num
  ),
  
  dplyr::across(
    c(af201d_num, af202d_num, af203d_num),
    ~ dplyr::case_when(
      .x < 0 | .x > 7 ~ NA_real_,
      TRUE ~ .x
    )
  ),
  
  dplyr::across(
    c(af102h_num, af201h_num, af202h_num, af203h_num, af204h_num),
    ~ dplyr::case_when(
      .x < 0 | .x > 24 ~ NA_real_,
      TRUE ~ .x
    )
  ),
  
  dplyr::across(
    c(af102m_num, af201m_num, af202m_num, af203m_num, af204m_num),
    ~ dplyr::case_when(
      .x < 0 | .x > 59 ~ NA_real_,
      TRUE ~ .x
    )
  )
) %>%
  
  #############################################################
# 8.6 Construcción de sedentarismo diario original
#############################################################

dplyr::mutate(
  sedentarismo_min = af204h_num * 60 + af204m_num,
  
  sedentarismo_min = dplyr::case_when(
    is.na(sedentarismo_min) ~ NA_real_,
    sedentarismo_min < 0 ~ NA_real_,
    sedentarismo_min > 1440 ~ NA_real_,
    TRUE ~ sedentarismo_min
  ),
  
  log_sedentarismo_min = log(sedentarismo_min + 1)
)

###############################################################
# 8.6B Winsorización de sedentarismo diario al percentil 99
###############################################################

p_sed_99 <- stats::quantile(
  datos_analiticos$sedentarismo_min,
  probs = 0.99,
  na.rm = TRUE
)

p_sed_95 <- stats::quantile(
  datos_analiticos$sedentarismo_min,
  probs = 0.95,
  na.rm = TRUE
)

p_sed_975 <- stats::quantile(
  datos_analiticos$sedentarismo_min,
  probs = 0.975,
  na.rm = TRUE
)

puntos_corte_sedentarismo <- tibble::tibble(
  percentil = c("p95", "p97.5", "p99"),
  valor_minutos = c(
    as.numeric(p_sed_95),
    as.numeric(p_sed_975),
    as.numeric(p_sed_99)
  )
)

print(puntos_corte_sedentarismo)

readr::write_csv(
  puntos_corte_sedentarismo,
  "outputs/diagnostico/15_puntos_corte_sedentarismo.csv"
)

datos_analiticos <- datos_analiticos %>%
  dplyr::mutate(
    sedentarismo_min_w99 = dplyr::case_when(
      is.na(sedentarismo_min) ~ NA_real_,
      sedentarismo_min > as.numeric(p_sed_99) ~ as.numeric(p_sed_99),
      TRUE ~ sedentarismo_min
    ),
    
    log_sedentarismo_min_w99 = log(sedentarismo_min_w99 + 1),
    
    sedentarismo_alto_480_w99 = dplyr::case_when(
      is.na(sedentarismo_min_w99) ~ NA_real_,
      sedentarismo_min_w99 >= 480 ~ 1,
      sedentarismo_min_w99 < 480 ~ 0
    )
  )

#############################################################
# 8.7 Construcción de actividad física vigorosa semanal
#############################################################

datos_analiticos <- datos_analiticos %>%
  dplyr::mutate(
    vigorosa_min_sem = dplyr::case_when(
      af201cod_num == 1 ~ af201d_num * (af201h_num * 60 + af201m_num),
      af201cod_num == 2 ~ 0,
      TRUE ~ NA_real_
    ),
    
    vigorosa_min_sem = dplyr::case_when(
      is.na(vigorosa_min_sem) ~ NA_real_,
      vigorosa_min_sem < 0 ~ NA_real_,
      vigorosa_min_sem > 10080 ~ NA_real_,
      TRUE ~ vigorosa_min_sem
    ),
    
    log_vigorosa_min_sem = log(vigorosa_min_sem + 1)
  )


#############################################################
# 8.8 Construcción de actividad física moderada semanal
#############################################################

datos_analiticos <- datos_analiticos %>%
  dplyr::mutate(
    moderada_min_sem = dplyr::case_when(
      af202cod_num == 1 ~ af202d_num * (af202h_num * 60 + af202m_num),
      af202cod_num == 2 ~ 0,
      TRUE ~ NA_real_
    ),
    
    moderada_min_sem = dplyr::case_when(
      is.na(moderada_min_sem) ~ NA_real_,
      moderada_min_sem < 0 ~ NA_real_,
      moderada_min_sem > 10080 ~ NA_real_,
      TRUE ~ moderada_min_sem
    ),
    
    log_moderada_min_sem = log(moderada_min_sem + 1)
  )


#############################################################
# 8.9 Construcción de caminata semanal
#############################################################

datos_analiticos <- datos_analiticos %>%
  dplyr::mutate(
    caminata_min_sem = dplyr::case_when(
      af203cod_num == 1 ~ af203d_num * (af203h_num * 60 + af203m_num),
      af203cod_num == 2 ~ 0,
      TRUE ~ NA_real_
    ),
    
    caminata_min_sem = dplyr::case_when(
      is.na(caminata_min_sem) ~ NA_real_,
      caminata_min_sem < 0 ~ NA_real_,
      caminata_min_sem > 10080 ~ NA_real_,
      TRUE ~ caminata_min_sem
    ),
    
    log_caminata_min_sem = log(caminata_min_sem + 1)
  )


#############################################################
# 8.10 Actividad física total semanal
#############################################################

datos_analiticos <- datos_analiticos %>%
  dplyr::mutate(
    af_total_min_sem = vigorosa_min_sem +
      moderada_min_sem +
      caminata_min_sem,
    
    af_total_min_sem = dplyr::case_when(
      is.na(af_total_min_sem) ~ NA_real_,
      af_total_min_sem < 0 ~ NA_real_,
      af_total_min_sem > 10080 ~ NA_real_,
      TRUE ~ af_total_min_sem
    ),
    
    log_af_total_min_sem = log(af_total_min_sem + 1)
  )


#############################################################
# 8.11 Variables sociodemográficas y económicas
#############################################################

datos_analiticos <- datos_analiticos %>%
  dplyr::mutate(
    edad = dplyr::case_when(
      edad < 0 | edad > 98 ~ NA_real_,
      TRUE ~ edad
    ),
    
    edad2 = edad^2,
    
    sexo = haven::as_factor(p02),
    area_res = haven::as_factor(area),
    educacion = haven::as_factor(nnivins),
    pobreza_bin = haven::as_factor(pobreza),
    epobreza_bin = haven::as_factor(epobreza),
    condact_cat = haven::as_factor(condact),
    empleo_cat = haven::as_factor(empleo)
  )


#############################################################
# 8.12 Clasificación descriptiva de sedentarismo y actividad
#      física para análisis comparativo tipo Vári et al.
#############################################################

datos_analiticos <- datos_analiticos %>%
  dplyr::mutate(
    sedentarismo_alto_480 = sedentarismo_alto_480_w99,
    
    cumple_oms_150 = dplyr::case_when(
      is.na(af_total_min_sem) ~ NA_real_,
      af_total_min_sem >= 150 ~ 1,
      af_total_min_sem < 150 ~ 0
    ),
    
    nivel_af_oms = dplyr::case_when(
      is.na(af_total_min_sem) ~ NA_character_,
      af_total_min_sem < 150 ~ "Baja actividad física",
      af_total_min_sem >= 150 & af_total_min_sem < 300 ~ "Actividad física moderada",
      af_total_min_sem >= 300 ~ "Actividad física alta"
    )
  )

###############################################################
# 8.13 Verificación de variables construidas
###############################################################

# Verificación previa: confirmar que las variables clave existen
variables_clave_813 <- c(
  "sedentarismo_min",
  "sedentarismo_min_w99",
  "log_sedentarismo_min",
  "log_sedentarismo_min_w99",
  "sedentarismo_alto_480",
  "sedentarismo_alto_480_w99",
  "vigorosa_min_sem",
  "moderada_min_sem",
  "caminata_min_sem",
  "af_total_min_sem",
  "log_af_total_min_sem",
  "edad",
  "edad2",
  "ingreso_pc",
  "log_ingreso_pc",
  "horas_trabajo",
  "sexo",
  "area_res",
  "educacion",
  "pobreza_bin",
  "epobreza_bin",
  "condact_cat",
  "empleo_cat",
  "cumple_oms_150",
  "nivel_af_oms"
)

variables_faltantes_813 <- setdiff(
  variables_clave_813,
  names(datos_analiticos)
)

if(length(variables_faltantes_813) > 0){
  stop(
    paste(
      "Faltan variables construidas:",
      paste(variables_faltantes_813, collapse = ", ")
    )
  )
}

# Selección de variables construidas
variables_construidas <- datos_analiticos %>%
  dplyr::select(
    dplyr::all_of(variables_clave_813)
  )

# Resumen descriptivo para variables numéricas
resumen_variables_construidas <- variables_construidas %>%
  dplyr::summarise(
    dplyr::across(
      where(is.numeric),
      list(
        n = ~sum(!is.na(.)),
        media = ~mean(., na.rm = TRUE),
        de = ~sd(., na.rm = TRUE),
        min = ~min(., na.rm = TRUE),
        p25 = ~quantile(., 0.25, na.rm = TRUE),
        mediana = ~median(., na.rm = TRUE),
        p75 = ~quantile(., 0.75, na.rm = TRUE),
        p95 = ~quantile(., 0.95, na.rm = TRUE),
        p99 = ~quantile(., 0.99, na.rm = TRUE),
        max = ~max(., na.rm = TRUE)
      ),
      .names = "{.col}_{.fn}"
    )
  ) %>%
  tidyr::pivot_longer(
    cols = dplyr::everything(),
    names_to = c("variable", ".value"),
    names_pattern = "(.+)_(n|media|de|min|p25|mediana|p75|p95|p99|max)$"
  ) %>%
  dplyr::arrange(variable)

print(resumen_variables_construidas, n = 100)

readr::write_csv(
  resumen_variables_construidas,
  "outputs/diagnostico/07_resumen_variables_construidas.csv"
)

###############################################################
# 8.13B Comparación del sedentarismo original y winsorizado
###############################################################

comparacion_sedentarismo_w99 <- datos_analiticos %>%
  dplyr::summarise(
    n = sum(!is.na(sedentarismo_min)),
    
    media_original = mean(sedentarismo_min, na.rm = TRUE),
    mediana_original = median(sedentarismo_min, na.rm = TRUE),
    p95_original = quantile(sedentarismo_min, 0.95, na.rm = TRUE),
    p99_original = quantile(sedentarismo_min, 0.99, na.rm = TRUE),
    max_original = max(sedentarismo_min, na.rm = TRUE),
    
    media_w99 = mean(sedentarismo_min_w99, na.rm = TRUE),
    mediana_w99 = median(sedentarismo_min_w99, na.rm = TRUE),
    p95_w99 = quantile(sedentarismo_min_w99, 0.95, na.rm = TRUE),
    p99_w99 = quantile(sedentarismo_min_w99, 0.99, na.rm = TRUE),
    max_w99 = max(sedentarismo_min_w99, na.rm = TRUE),
    
    n_afectados_w99 = sum(
      sedentarismo_min > as.numeric(p_sed_99),
      na.rm = TRUE
    ),
    
    pct_afectados_w99 = round(
      n_afectados_w99 / n * 100,
      2
    )
  )

print(comparacion_sedentarismo_w99)

readr::write_csv(
  comparacion_sedentarismo_w99,
  "outputs/diagnostico/15_comparacion_sedentarismo_w99.csv"
)

###############################################################
# 8.14 Tablas de frecuencia de variables categóricas
###############################################################

###############################################################
# 8.14.1 Función auxiliar para tablas de frecuencia
###############################################################

frecuencia_variable <- function(base, variable){
  
  base %>%
    dplyr::count({{ variable }}, name = "n") %>%
    dplyr::mutate(
      porcentaje = round(n / sum(n) * 100, 2)
    ) %>%
    dplyr::arrange(dplyr::desc(n))
}


###############################################################
# 8.14.2 Construcción de tablas de frecuencia
###############################################################

tabla_sexo <- frecuencia_variable(datos_analiticos, sexo)

tabla_area <- frecuencia_variable(datos_analiticos, area_res)

tabla_educacion <- frecuencia_variable(datos_analiticos, educacion)

tabla_pobreza <- frecuencia_variable(datos_analiticos, pobreza_bin)

tabla_epobreza <- frecuencia_variable(datos_analiticos, epobreza_bin)

tabla_condact <- frecuencia_variable(datos_analiticos, condact_cat)

tabla_empleo <- frecuencia_variable(datos_analiticos, empleo_cat)

tabla_nivel_af <- frecuencia_variable(datos_analiticos, nivel_af_oms)

tabla_cumple_oms <- frecuencia_variable(datos_analiticos, cumple_oms_150)

tabla_sedentarismo_alto <- frecuencia_variable(
  datos_analiticos,
  sedentarismo_alto_480_w99
)


###############################################################
# 8.14.3 Visualización en consola
###############################################################

print(tabla_sexo)
print(tabla_area)
print(tabla_educacion)
print(tabla_pobreza)
print(tabla_epobreza)
print(tabla_condact)
print(tabla_empleo)
print(tabla_nivel_af)
print(tabla_cumple_oms)
print(tabla_sedentarismo_alto)


###############################################################
# 8.14.4 Exportación de tablas de frecuencia
###############################################################

readr::write_csv(tabla_sexo, "outputs/diagnostico/08_frecuencia_sexo.csv")

readr::write_csv(tabla_area, "outputs/diagnostico/09_frecuencia_area.csv")

readr::write_csv(tabla_educacion, "outputs/diagnostico/10_frecuencia_educacion.csv")

readr::write_csv(tabla_pobreza, "outputs/diagnostico/11_frecuencia_pobreza.csv")

readr::write_csv(tabla_epobreza, "outputs/diagnostico/12_frecuencia_pobreza_extrema.csv")

readr::write_csv(tabla_condact, "outputs/diagnostico/13_frecuencia_condact.csv")

readr::write_csv(tabla_empleo, "outputs/diagnostico/14_frecuencia_empleo.csv")

readr::write_csv(tabla_nivel_af, "outputs/diagnostico/15_frecuencia_nivel_af.csv")

readr::write_csv(tabla_cumple_oms, "outputs/diagnostico/16_frecuencia_cumple_oms_150.csv")

readr::write_csv(
  tabla_sedentarismo_alto,
  "outputs/diagnostico/17_frecuencia_sedentarismo_alto_w99.csv"
)
  
###############################################################
# 8.15 Guardar base analítica depurada completa
#      y crear base restringida a mayores de edad
###############################################################

###############################################################
# 8.15.1 Guardar base analítica completa
###############################################################

saveRDS(
  datos_analiticos,
  "data/processed/02_datos_analiticos_vari_2025.rds"
)

readr::write_csv(
  datos_analiticos,
  "data/processed/02_datos_analiticos_vari_2025.csv"
)


###############################################################
# 8.15.2 Crear base analítica restringida a mayores de edad
###############################################################

datos_analiticos_mayores <- datos_analiticos %>%
  dplyr::filter(
    edad >= 18
  ) %>%
  dplyr::mutate(
    sexo = droplevels(sexo),
    area_res = droplevels(area_res),
    educacion = droplevels(educacion),
    pobreza_bin = droplevels(pobreza_bin),
    epobreza_bin = droplevels(epobreza_bin),
    condact_cat = droplevels(condact_cat),
    empleo_cat = droplevels(empleo_cat)
  )


###############################################################
# 8.15.3 Guardar base restringida a mayores de edad
###############################################################

saveRDS(
  datos_analiticos_mayores,
  "data/processed/03_datos_analiticos_mayores_vari_2025.rds"
)

readr::write_csv(
  datos_analiticos_mayores,
  "data/processed/03_datos_analiticos_mayores_vari_2025.csv"
)


###############################################################
# 8.15.4 Resumen de restricción muestral
###############################################################

resumen_restriccion_edad <- tibble::tibble(
  indicador = c(
    "Base analítica completa",
    "Base restringida a mayores de edad",
    "Casos excluidos por edad menor a 18 años"
  ),
  n = c(
    nrow(datos_analiticos),
    nrow(datos_analiticos_mayores),
    nrow(datos_analiticos) - nrow(datos_analiticos_mayores)
  )
)

print(resumen_restriccion_edad)

readr::write_csv(
  resumen_restriccion_edad,
  "outputs/diagnostico/18_resumen_restriccion_mayores_edad.csv"
)


###############################################################
# 8.15.5 Mensaje final
###############################################################

cat("\n============================================================\n")
cat("PASO 8.15 FINALIZADO\n")
cat("Se guardó la base analítica completa.\n")
cat("Se creó y guardó la base restringida a mayores de edad.\n")
cat("Criterio de restricción: edad >= 18 años.\n")
cat("Variable dependiente principal: sedentarismo_min_w99.\n")
cat("Criterio aplicado: winsorización superior al percentil 99.\n")
cat("============================================================\n")


 
