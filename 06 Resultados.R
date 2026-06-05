###############################################################
# PROYECTO:
# Actividad física, sedentarismo y condiciones socioeconómicas
#
# SCRIPT 07:
# Reporte HTML panorámico de resultados del pipeline
#
# Objetivo:
# Generar un HTML navegable con resultados de:
# 1. Premodelamiento
# 2. Análisis univariado
# 3. Modelamiento MCO
# 4. Correcciones metodológicas
# 5. Modelamiento con encuesta compleja
# 6. Auditoría de muestra
# 7. Jerarquía final
# 8. Cierre metodológico
###############################################################


###############################################################
# 7.1 Paquetes requeridos
###############################################################

paquetes <- c(
  "dplyr",
  "tibble",
  "readr",
  "stringr",
  "purrr",
  "fs",
  "htmltools",
  "DT"
)

instalar <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]

if(length(instalar) > 0){
  install.packages(instalar)
}

library(dplyr)
library(tibble)
library(readr)
library(stringr)
library(purrr)
library(fs)
library(htmltools)
library(DT)


###############################################################
# 7.2 Carpetas de entrada y salida
###############################################################

dir.create("outputs/reporte_html", showWarnings = FALSE, recursive = TRUE)

archivo_html_salida <- "outputs/reporte_html/00_panorama_completo_resultados.html"


###############################################################
# 7.3 Inventario manual de resultados esperados por fase
###############################################################

inventario_resultados <- tibble::tribble(
  ~fase, ~elemento, ~descripcion, ~archivo,
  
  "Premodelamiento",
  "Base de modelamiento inicial",
  "Base inicial con variable dependiente y explicativas candidatas.",
  "outputs/diagnostico/19_base_modelamiento_inicial.csv",
  
  "Premodelamiento",
  "Resumen de muestra para modelamiento",
  "Tamaño de base adulta, base inicial y base completa.",
  "outputs/diagnostico/20_resumen_muestra_modelamiento.csv",
  
  "Análisis univariado",
  "Descriptivos numéricos",
  "Estadísticos univariados de variables cuantitativas.",
  "outputs/diagnostico/21_analisis_univariado_variables_numericas.csv",
  
  "Análisis univariado",
  "Pruebas de normalidad",
  "Shapiro-Wilk, Anderson-Darling y decisión de normalidad.",
  "outputs/diagnostico/22_pruebas_normalidad_variables_numericas.csv",
  
  "Análisis univariado",
  "Frecuencias categóricas",
  "Frecuencias absolutas y relativas de variables categóricas.",
  "outputs/diagnostico/23_analisis_univariado_variables_categoricas.csv",
  
  "Análisis univariado",
  "Regresiones simples",
  "Modelos bivariados preliminares de sedentarismo contra cada explicativa.",
  "outputs/diagnostico/25_regresiones_simples_y_vs_x.csv",
  
  "Análisis univariado",
  "Resumen de regresiones simples",
  "Síntesis de R², F y significancia por regresión simple.",
  "outputs/diagnostico/26_resumen_regresiones_simples.csv",
  
  "Análisis univariado",
  "Especificaciones de modelos anidados",
  "Definición de Modelo 1, Modelo 2, Modelo 3 y Modelo 4.",
  "outputs/diagnostico/27_especificaciones_modelos_anidados.csv",
  
  "Modelamiento MCO",
  "Modelo 4 sensibilidad: resumen de muestra",
  "Comparación de tamaño muestral entre modelo principal y modelo con horas de trabajo.",
  "outputs/modelos/14A_resumen_muestra_modelo_4_sensibilidad_edad_c.csv",
  
  "Modelamiento MCO",
  "Modelo 4 sensibilidad: ajuste",
  "Indicadores de ajuste del modelo con horas de trabajo.",
  "outputs/modelos/14_ajuste_modelo_4_sensibilidad_edad_c.csv",
  
  "Modelamiento MCO",
  "Modelo 4 sensibilidad: coeficientes clásicos",
  "Coeficientes MCO del modelo de sensibilidad.",
  "outputs/modelos/15_coeficientes_modelo_4_sensibilidad_edad_c.csv",
  
  "Modelamiento MCO",
  "Modelo 4 sensibilidad: coeficientes HC3",
  "Coeficientes con errores robustos HC3.",
  "outputs/modelos/16_coeficientes_modelo_4_sensibilidad_edad_c_HC3.csv",
  
  "Modelamiento MCO",
  "Comparación Modelo 3 vs Modelo 4",
  "Tabla HTML comparativa entre modelo principal MCO y sensibilidad.",
  "outputs/modelos/17_comparacion_modelo_3_modelo_4_sensibilidad_edad_c_HC3.html",
  
  "Modelamiento MCO",
  "Comparación focal coeficiente de actividad física",
  "Estabilidad del coeficiente log_af_total_min_sem entre Modelo 3 y Modelo 4.",
  "outputs/modelos/18_comparacion_coeficiente_af_modelo_3_4_sensibilidad.csv",
  
  "Modelamiento MCO",
  "Síntesis Modelo 4 corregido",
  "Documentación del rol del modelo de sensibilidad con horas de trabajo.",
  "outputs/modelos/19_sintesis_modelo_4_sensibilidad_corregido.csv",
  
  "Correcciones metodológicas",
  "Auditoría de winsorización ponderada",
  "Comparación entre percentil 99 no ponderado y ponderado.",
  "outputs/diagnostico_encuesta/01D_auditoria_winsorizacion_ponderada.csv",
  
  "Correcciones metodológicas",
  "Resumen de corrección de winsorización",
  "Resumen textual de percentiles, auditoría y diseño actualizado.",
  "outputs/diagnostico_encuesta/01E_resumen_correccion_winsorizacion_ponderada.txt",
  
  "Encuesta compleja",
  "Resumen diseño de encuesta",
  "Resumen del diseño muestral con pesos, estratos y UPM.",
  "outputs/diagnostico_encuesta/01C_resumen_diseno_encuesta.txt",
  
  "Encuesta compleja",
  "Resumen base encuesta modelo",
  "Tamaño de muestra, media de edad para centrar, suma de pesos, estratos y UPM.",
  "outputs/diagnostico_encuesta/01_resumen_base_encuesta_modelo.csv",
  
  "Encuesta compleja",
  "Descriptivos ponderados",
  "Medias y distribuciones ponderadas principales.",
  "outputs/diagnostico_encuesta/02_descriptivos_ponderados.txt",
  
  "Encuesta compleja",
  "Resumen modelos svyglm",
  "Resumen de los modelos estimados con diseño muestral complejo.",
  "outputs/modelos_encuesta/00_resumen_modelos_svyglm.txt",
  
  "Encuesta compleja",
  "Sensibilidad dependiente",
  "Resumen de modelos con sedentarismo original y winsorización no ponderada.",
  "outputs/modelos_encuesta/00B_resumen_modelos_sensibilidad_dependiente.txt",
  
  "Encuesta compleja",
  "Coeficientes modelos svyglm",
  "Coeficientes de modelos de encuesta compleja.",
  "outputs/modelos_encuesta/01_coeficientes_modelos_svyglm.csv",
  
  "Auditoría de muestra",
  "Resumen incluidos/excluidos",
  "Número y porcentaje de casos incluidos y excluidos.",
  "outputs/auditoria_muestra/01_resumen_inclusion_exclusion.csv",
  
  "Auditoría de muestra",
  "Comparación numérica no ponderada",
  "Medias, desviaciones estándar y medianas por grupo incluido/excluido.",
  "outputs/auditoria_muestra/02_comparacion_numericas_no_ponderada.csv",
  
  "Auditoría de muestra",
  "Comparación numérica ponderada",
  "Medias ponderadas por diseño de encuesta.",
  "outputs/auditoria_muestra/03_comparacion_numericas_ponderada.csv",
  
  "Auditoría de muestra",
  "Comparación categórica no ponderada",
  "Frecuencias y porcentajes no ponderados.",
  "outputs/auditoria_muestra/04_comparacion_categoricas_no_ponderada.csv",
  
  "Auditoría de muestra",
  "Comparación categórica ponderada",
  "Porcentajes ponderados por diseño de encuesta.",
  "outputs/auditoria_muestra/05_comparacion_categoricas_ponderada.csv",
  
  "Auditoría de muestra",
  "Síntesis diferencias numéricas",
  "Diferencias absolutas de medias ponderadas.",
  "outputs/auditoria_muestra/06_sintesis_diferencias_numericas.csv",
  
  "Auditoría de muestra",
  "Síntesis diferencias categóricas",
  "Máxima diferencia porcentual ponderada por variable.",
  "outputs/auditoria_muestra/07_sintesis_diferencias_categoricas.csv",
  
  "Auditoría de muestra",
  "Tabla compacta para informe",
  "Tabla resumida de incluidos versus excluidos.",
  "outputs/auditoria_muestra/08_tabla_compacta_incluidos_excluidos_informe.csv",
  
  "Auditoría de muestra",
  "Síntesis auditoría incluidos/excluidos",
  "Resumen metodológico de composición muestral.",
  "outputs/auditoria_muestra/09_sintesis_auditoria_incluidos_excluidos.csv",
  
  "Jerarquía final",
  "Jerarquía final de modelos",
  "Define modelo principal, comparativos, sensibilidades y trazabilidad.",
  "outputs/jerarquia_modelos/01_jerarquia_final_modelos.csv",
  
  "Jerarquía final",
  "Coeficiente central por jerarquía",
  "Comparación del coeficiente log_af_total_min_sem en los modelos finales.",
  "outputs/jerarquia_modelos/02_coeficiente_central_jerarquia_modelos.csv",
  
  "Jerarquía final",
  "Indicadores globales de jerarquía",
  "Tamaño muestral e indicadores globales cuando aplican.",
  "outputs/jerarquia_modelos/03_indicadores_globales_jerarquia.csv",
  
  "Jerarquía final",
  "Tabla final de jerarquía",
  "Tabla integrada para informe con modelo, uso, beta, error, p-valor y efecto por duplicación.",
  "outputs/tablas_finales/01_tabla_final_jerarquia_modelos.csv",
  
  "Jerarquía final",
  "Tabla HTML comparativa final",
  "Comparación visual de los cinco modelos finales.",
  "outputs/tablas_finales/02_tabla_comparativa_jerarquia_modelos.html",
  
  "Jerarquía final",
  "Redacción jerarquía modelos",
  "Texto metodológico para informe.",
  "outputs/tablas_finales/03_redaccion_jerarquia_modelos.csv",
  
  "Cierre metodológico",
  "Inventario de objetos y archivos finales",
  "Relación entre objeto final, objeto de origen, archivo, uso y estado.",
  "outputs/cierre_metodologico/01_inventario_objetos_y_archivos_finales.csv",
  
  "Cierre metodológico",
  "Matriz de variables auditadas",
  "Estado antes, estado corregido, decisión final y observación técnica por variable.",
  "outputs/cierre_metodologico/02_matriz_variables_auditadas_actualizada.csv",
  
  "Cierre metodológico",
  "Correcciones críticas aplicadas",
  "Problema detectado, solución aplicada y estado de cada corrección.",
  "outputs/cierre_metodologico/03_correcciones_criticas_aplicadas.csv",
  
  "Cierre metodológico",
  "Redacción cierre metodológico",
  "Texto metodológico sobre nomenclatura, trazabilidad, edad centrada y modelo final.",
  "outputs/cierre_metodologico/04_redaccion_cierre_metodologico.csv",
  
  "Cierre metodológico",
  "Validaciones de cierre",
  "Verificación de existencia de variables, modelos y matriz final.",
  "outputs/cierre_metodologico/05_validaciones_cierre.csv"
)


###############################################################
# 7.4 Verificar existencia de archivos
###############################################################

inventario_resultados <- inventario_resultados %>%
  dplyr::mutate(
    existe = file.exists(archivo),
    extension = stringr::str_to_lower(fs::path_ext(archivo))
  )

readr::write_csv(
  inventario_resultados,
  "outputs/reporte_html/01_inventario_resultados_reporte_html.csv"
)


###############################################################
# 7.5 Funciones auxiliares para construir el HTML
###############################################################

link_archivo <- function(path){
  
  if(!file.exists(path)){
    return(tags$span("Archivo no encontrado", style = "color:#9b1c1c;"))
  }
  
  rel <- fs::path_rel(path, start = "outputs/reporte_html")
  
  tags$a(
    href = rel,
    target = "_blank",
    "Abrir archivo"
  )
}


leer_csv_seguro <- function(path){
  
  tryCatch(
    readr::read_csv(path, show_col_types = FALSE),
    error = function(e) NULL
  )
}


render_tabla_csv <- function(path, max_rows_preview = 5000){
  
  datos <- leer_csv_seguro(path)
  
  if(is.null(datos)){
    return(tags$p("No fue posible leer este CSV."))
  }
  
  n_total <- nrow(datos)
  
  if(n_total > max_rows_preview){
    datos <- datos %>% dplyr::slice_head(n = max_rows_preview)
    nota <- tags$p(
      paste0(
        "Vista previa de ",
        max_rows_preview,
        " filas de un total de ",
        n_total,
        ". Use el enlace para abrir el archivo completo."
      ),
      style = "font-size: 12px; color: #555;"
    )
  } else {
    nota <- tags$p(
      paste0("Tabla completa: ", n_total, " filas."),
      style = "font-size: 12px; color: #555;"
    )
  }
  
  tagList(
    nota,
    DT::datatable(
      datos,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        autoWidth = TRUE
      )
    )
  )
}


render_txt <- function(path){
  
  contenido <- tryCatch(
    readLines(path, warn = FALSE, encoding = "UTF-8"),
    error = function(e) character(0)
  )
  
  if(length(contenido) == 0){
    return(tags$p("No fue posible leer este archivo de texto."))
  }
  
  tags$pre(
    paste(contenido, collapse = "\n"),
    style = "
      background:#f7f7f7;
      padding:12px;
      border-radius:8px;
      overflow-x:auto;
      white-space:pre-wrap;
      font-size:12px;
    "
  )
}


render_html_externo <- function(path){
  
  rel <- fs::path_rel(path, start = "outputs/reporte_html")
  
  tags$iframe(
    src = rel,
    style = "
      width:100%;
      height:650px;
      border:1px solid #ddd;
      border-radius:8px;
      background:white;
    "
  )
}


render_png <- function(path){
  
  rel <- fs::path_rel(path, start = "outputs/reporte_html")
  
  tags$img(
    src = rel,
    style = "
      max-width:100%;
      border:1px solid #ddd;
      border-radius:8px;
      padding:4px;
      background:white;
    "
  )
}


render_resultado <- function(path, extension){
  
  if(!file.exists(path)){
    return(tags$p("Archivo no disponible."))
  }
  
  if(extension == "csv"){
    return(render_tabla_csv(path))
  }
  
  if(extension %in% c("txt", "log")){
    return(render_txt(path))
  }
  
  if(extension == "html"){
    return(render_html_externo(path))
  }
  
  if(extension %in% c("png", "jpg", "jpeg")){
    return(render_png(path))
  }
  
  tags$p("Archivo disponible para descarga o apertura externa.")
}


crear_bloque_resultado <- function(fase, elemento, descripcion, archivo, existe, extension){
  
  tags$details(
    open = FALSE,
    tags$summary(
      tags$strong(elemento),
      tags$span(
        paste0(" — ", descripcion),
        style = "color:#555;"
      )
    ),
    tags$div(
      style = "
        margin-top:10px;
        padding:12px;
        border-left:4px solid #2f5597;
        background:#fbfbfb;
      ",
      tags$p(
        tags$strong("Ruta: "),
        tags$code(archivo)
      ),
      tags$p(
        tags$strong("Estado: "),
        if(existe) {
          tags$span("Encontrado", style = "color:#1a7f37;")
        } else {
          tags$span("No encontrado", style = "color:#9b1c1c;")
        }
      ),
      tags$p(
        tags$strong("Acceso: "),
        link_archivo(archivo)
      ),
      render_resultado(archivo, extension)
    )
  )
}


crear_seccion_fase <- function(nombre_fase, datos_fase){
  
  tags$section(
    tags$h2(nombre_fase),
    tags$p(
      paste0(
        "Resultados disponibles en la fase: ",
        nombre_fase,
        "."
      )
    ),
    tagList(
      purrr::pmap(
        datos_fase,
        crear_bloque_resultado
      )
    )
  )
}


###############################################################
# 7.6 Resumen ejecutivo del inventario
###############################################################

resumen_fases <- inventario_resultados %>%
  dplyr::group_by(fase) %>%
  dplyr::summarise(
    resultados_registrados = dplyr::n(),
    archivos_encontrados = sum(existe),
    archivos_no_encontrados = sum(!existe),
    .groups = "drop"
  )

tabla_resumen_fases <- DT::datatable(
  resumen_fases,
  rownames = FALSE,
  options = list(
    pageLength = 10,
    scrollX = TRUE
  )
)

tabla_inventario_general <- DT::datatable(
  inventario_resultados %>%
    dplyr::select(
      fase,
      elemento,
      descripcion,
      archivo,
      existe
    ),
  rownames = FALSE,
  filter = "top",
  options = list(
    pageLength = 15,
    scrollX = TRUE
  )
)


###############################################################
# 7.7 Construir secciones del HTML
###############################################################

orden_fases <- c(
  "Premodelamiento",
  "Análisis univariado",
  "Modelamiento MCO",
  "Correcciones metodológicas",
  "Encuesta compleja",
  "Auditoría de muestra",
  "Jerarquía final",
  "Cierre metodológico"
)

secciones_html <- purrr::map(
  orden_fases,
  function(f){
    
    datos_fase <- inventario_resultados %>%
      dplyr::filter(fase == f) %>%
      dplyr::select(
        fase,
        elemento,
        descripcion,
        archivo,
        existe,
        extension
      )
    
    crear_seccion_fase(f, datos_fase)
  }
)

###############################################################
# 7.7B Sección interpretativa actualizada del modelamiento
###############################################################

seccion_actualizacion_modelamiento <- tags$div(
  
  tags$h2("Síntesis metodológica actualizada del modelamiento"),
  
  tags$div(
    class = "card",
    tags$h3("Modelo principal vigente"),
    tags$p(
      "El modelo principal inferencial corresponde al modelo ponderado con diseño muestral complejo, estimado mediante survey::svyglm, usando como variable dependiente sedentarismo_min_w99_pond. Esta variable incorpora winsorización superior al percentil 99 ponderado por el diseño muestral."
    ),
    tags$p(
      "La interpretación sustantiva final debe basarse en este modelo. Los modelos MCO, modelos con errores HC3, modelos con sedentarismo no winsorizado, modelos con winsorización no ponderada y modelos con horas_trabajo cumplen funciones comparativas o de sensibilidad, pero no reemplazan el modelo principal."
    )
  ),
  
  tags$div(
    class = "card",
    tags$h3("Hallazgo central"),
    tags$p(
      "El resultado más estable del pipeline es la asociación negativa entre actividad física total semanal transformada logarítmicamente y minutos diarios de sedentarismo. En términos sustantivos, mayores niveles de actividad física se asocian con menor tiempo sedentario diario, aun después de controlar por edad, sexo, residencia, educación, ingreso, pobreza y condición de actividad."
    ),
    tags$p(
      "Este resultado se mantiene en las especificaciones ponderadas y en los análisis de sensibilidad, por lo que constituye el hallazgo principal del estudio."
    )
  ),
  
  tags$div(
    class = "card",
    tags$h3("Educación e ingreso"),
    tags$p(
      "La evaluación adicional mostró solapamiento sustantivo entre educación e ingreso per cápita. Al estimar modelos alternativos con educación sin ingreso, ingreso sin educación y ambos simultáneamente, se observó que los coeficientes cambian en magnitud, especialmente en educación superior y log_ingreso_pc."
    ),
    tags$p(
      "La decisión metodológica fue mantener ambas variables en el modelo principal porque representan dimensiones teóricamente distintas de posición socioeconómica: capital humano e ingreso disponible. Sin embargo, sus coeficientes no deben interpretarse como efectos causales puros e independientes, sino como asociaciones condicionales dentro del bloque socioeconómico."
    )
  ),
  
  tags$div(
    class = "card",
    tags$h3("Sexo, edad cuadrática y horas de trabajo"),
    tags$p(
      "La incorporación de horas_trabajo como análisis de sensibilidad mostró que el coeficiente de sexo pierde magnitud y significancia, mientras que la edad cuadrática también pierde robustez. Esto sugiere que parte de las diferencias por sexo y ciclo de vida puede estar vinculada a la inserción laboral y a la disponibilidad de información sobre horas trabajadas."
    ),
    tags$p(
      "El modelo con horas_trabajo no se adopta como principal porque restringe la muestra a una subpoblación con información laboral disponible. Por tanto, debe interpretarse como sensibilidad en submuestra laboral y no como sustituto del modelo ponderado principal."
    )
  ),
  
  tags$div(
    class = "card",
    tags$h3("Pobreza"),
    tags$p(
      "La variable pobreza_bin presentó inestabilidad entre especificaciones. En el modelo ponderado principal su asociación no fue estadísticamente concluyente; al modificar el bloque socioeconómico, el signo y la significancia cambiaron."
    ),
    tags$p(
      "Por esta razón, pobreza_bin se conserva como control teórico de vulnerabilidad socioeconómica, pero no se interpreta como predictor robusto del sedentarismo. Para la discusión sustantiva, log_ingreso_pc se considera un indicador socioeconómico más estable."
    )
  ),
  
  tags$div(
    class = "card",
    tags$h3("Actividad física y tratamiento de valores faltantes"),
    tags$p(
      "La auditoría de actividad física confirmó que la reconstrucción vigente de la actividad física total no modificó los valores previamente generados: los casos válidos y los valores agregados coincidieron entre la versión actual y la reconstruida."
    ),
    tags$p(
      "La categoría de información incompleta no debe interpretarse automáticamente como ausencia de actividad física. La ausencia de minutos válidos en los bloques de actividad física puede deberse a la lógica del cuestionario, omisión de respuestas o no aplicabilidad. Por tanto, los casos excluidos por información incompleta se tratan como limitación muestral, no como cero actividad física."
    )
  ),
  
  tags$div(
    class = "card",
    tags$h3("Decisión final de modelamiento"),
    tags$p(
      "No se modifica el modelo principal ponderado. Las evaluaciones adicionales delimitan la interpretación de los controles, pero no alteran el resultado central: la actividad física total semanal presenta una asociación negativa y estadísticamente robusta con el sedentarismo diario."
    ),
    tags$p(
      "En el informe final debe distinguirse entre hallazgo principal, controles interpretables con cautela y análisis de sensibilidad."
    )
  )
)


###############################################################
# 7.8 HTML final
###############################################################

html_final <- tags$html(
  tags$head(
    tags$title("Panorámica completa de resultados del pipeline"),
    tags$meta(charset = "UTF-8"),
    tags$style(HTML("
      body {
        font-family: Arial, sans-serif;
        margin: 34px;
        line-height: 1.45;
        color: #222;
        background: #ffffff;
      }
      h1 {
        color: #1f3864;
        border-bottom: 3px solid #1f3864;
        padding-bottom: 8px;
      }
      h2 {
        color: #2f5597;
        margin-top: 36px;
        border-bottom: 1px solid #d9e2f3;
        padding-bottom: 6px;
      }
      h3 {
        color: #333;
      }
      details {
        margin: 12px 0;
        padding: 10px 12px;
        border: 1px solid #ddd;
        border-radius: 8px;
        background: #fafafa;
      }
      summary {
        cursor: pointer;
        font-size: 15px;
      }
      code {
        background: #f2f2f2;
        padding: 2px 5px;
        border-radius: 4px;
      }
      .card {
        padding: 14px;
        border: 1px solid #d9e2f3;
        border-radius: 10px;
        background: #f8fbff;
        margin-bottom: 16px;
      }
      .toc {
        padding: 14px;
        border: 1px solid #ddd;
        border-radius: 10px;
        background: #f7f7f7;
        margin-bottom: 20px;
      }
      .nota {
        color: #555;
        font-size: 13px;
      }
    "))
  ),
  tags$body(
    tags$h1("Panorámica completa de resultados del pipeline"),
    
    tags$div(
      class = "card",
      tags$p(
        "Este reporte integra los resultados exportados en las fases de premodelamiento, análisis univariado, modelamiento, correcciones metodológicas, encuesta compleja, auditoría de muestra, jerarquía final y cierre metodológico."
      ),
      tags$p(
        class = "nota",
        paste0("Fecha de generación: ", Sys.time())
      ),
      tags$p(
        class = "nota",
        "El HTML no reestima modelos. Solo organiza y muestra archivos previamente exportados por los scripts del proyecto."
      )
    ),
    
    tags$div(
      class = "toc",
      tags$h3("Contenido"),
      tags$ul(
        purrr::map(
          orden_fases,
          ~tags$li(.x)
        )
      )
    ),
    
    tags$h2("Resumen de archivos por fase"),
    tabla_resumen_fases,
    
    tags$h2("Inventario general de resultados"),
    tabla_inventario_general,
    
    seccion_actualizacion_modelamiento,
    
    tagList(secciones_html)
  )
)

###############################################################
# 7.9 Guardar HTML
###############################################################

htmltools::save_html(
  html_final,
  file = archivo_html_salida
)

cat("\n============================================================\n")
cat("REPORTE HTML PANORÁMICO GENERADO\n")
cat("Archivo: ", archivo_html_salida, "\n")
cat("Inventario: outputs/reporte_html/01_inventario_resultados_reporte_html.csv\n")
cat("============================================================\n")