# ==============================================================================
# BECA: DISCAPACIDAD INTELECTUAL Y ALTAS NECESIDADES DE APOYO
# CIUDAD AUTONOMA DE BUENOS AIRES
# ==============================================================================
#
# SCRIPT:
# Identificacion del universo con indicios de discapacidad intelectual
# y priorizacion de casos para la segunda etapa de revision documental.
#
# AUTOR:
# Marcos Andres May
#
# VERSION:
# Septiembre de 2026
#
# ==============================================================================
# 1. OBJETIVO GENERAL
# ==============================================================================
#
# La poblacion objetivo de la investigacion esta constituida por:
#
#   PERSONAS CON DISCAPACIDAD INTELECTUAL
#           +
#   POSIBLES ALTAS NECESIDADES DE APOYO
#
# Estas dos condiciones no deben confundirse.
#
# El procedimiento se organiza en dos etapas sucesivas:
#
# ETAPA A:
# Identificar registros con evidencia directa o indicios consistentes de
# discapacidad intelectual.
#
# ETAPA B:
# Dentro del universo anterior, identificar y ordenar registros con posibles
# altas necesidades de apoyo.
#
# El indice resultante NO:
#
# - diagnostica discapacidad intelectual;
# - determina de manera definitiva altas necesidades de apoyo;
# - reemplaza una evaluacion clinica o funcional;
# - mide prevalencia poblacional;
# - establece elegibilidad para prestaciones;
# - debe utilizarse para excluir derechos o beneficios.
#
# El indice SI:
#
# - organiza la seleccion de casos para la segunda etapa de la beca;
# - permite construir estratos de prioridad para revision documental;
# - combina informacion diagnostica, funcional y administrativa;
# - permite contrastar la base tabular con certificados o legajos;
# - ayuda a identificar perfiles que requieren validacion documental.
#
# ==============================================================================
# 2. PRINCIPIOS METODOLOGICOS
# ==============================================================================
#
# 2.1. PUERTA DE ENTRADA
#
# La discapacidad intelectual constituye la puerta de entrada al universo
# principal. Una persona con alta dependencia motora, sensorial o respiratoria,
# pero sin indicios de discapacidad intelectual, no integra automaticamente
# la poblacion objetivo principal de esta investigacion.
#
# 2.2. PRIORIZACION POSTERIOR
#
# Los indicadores de dependencia, asistencia humana, supervision, movilidad,
# alimentacion, comunicacion, dispositivos y complejidad multidominio se aplican
# despues de identificar indicios de discapacidad intelectual.
#
# 2.3. NIVELES DE INFERENCIA
#
# El script diferencia:
#
# a) Evidencia directa de discapacidad intelectual:
#    diagnosticos F70-F79, tipo de deficiencia intelectual y codigos
#    especificamente asociados con discapacidad intelectual grave.
#
# b) Evidencia asociada:
#    sindromes geneticos frecuentemente asociados con discapacidad intelectual,
#    que requieren corroboracion mediante otras variables o documentos.
#
# c) Aproximaciones funcionales:
#    diagnosticos o registros relacionados con autocuidado, movilidad,
#    alimentacion, comunicacion, supervision o apoyo vital.
#
# d) Proxies administrativos (revisar esto):
#    ley de acompanante, vivienda colectiva, equipamiento, deficiencia multiple
#    y otros campos administrativos que pueden aproximar necesidades de apoyo.
#
# e) Validacion documental:
#    revision de certificados o legajos para observar intensidad, frecuencia,
#    permanencia y dominios concretos de los apoyos requeridos.
#
# 2.4. UNIDAD DE ANALISIS
#
# La unidad de analisis utilizada por este script es la persona o registro
# individual de la base.
#
#  (ver esto para ver ids, legajos)
# La variable "id_analisis" se genera con row_number(). Si la base contiene
# un identificador anonimizado estable de persona, conviene reemplazar
# "id_analisis" por ese identificador.
#
# 2.5. CARACTER EXPLORATORIO
#
# Los pesos y puntos de corte son operativos, exploratorios y perfectibles.
# Deben revisarse mediante:
#
# - analisis de distribucion;
# - revision de casos reales;
# - consulta con especialistas;
# - contraste con evidencia documental;
# - analisis de falsos positivos y falsos negativos.
#
# ==============================================================================


{library(httr)
library(jsonlite)
library(tidyverse)
library(stringr)
library(tictoc)
library(googledrive)
library(here)
library(googlesheets4)
library(openxlsx)
library(janitor)
library(readxl)}


# ==============================================================================
# 4. CARPETAS DE TRABAJO
# ==============================================================================

dir.create(
  path = "data",
  showWarnings = FALSE,
  recursive = TRUE
)

dir.create(
  path = "resultados",
  showWarnings = FALSE,
  recursive = TRUE
)


# ==============================================================================
# 5. DESCARGA Y LECTURA DE LA BASE
# ==============================================================================

# Identificador del archivo de Google Drive.
# Se utiliza el ID y no el enlace HTML completo.

#id_archivo_drive <- "1sAfzu82spdX3bNjg7vS0wRQrnoIIuAOh" #es la base que me paso r 
#https://docs.google.com/spreadsheets/d/1sAfzu82spdX3bNjg7vS0wRQrnoIIuAOh/edit?usp=drive_link&ouid=118184938313502858180&rtpof=true&sd=true
archivo_base <- file.path(
  "data",
  "CUD vigentes residentes en CABA anonimizada 1-10-2025.xlsx"
)

# Descargar el archivo.
#
# Si el archivo ya existe y no se desea descargar nuevamente,
# comentar este bloque.

#drive_download(
#  file = as_id(id_archivo_drive),
#  path = archivo_base,
#  overwrite = TRUE
#)

# Leer la base.
#
# show_col_types = FALSE evita imprimir todos los tipos de columna.
# guess_max elevado mejora la inferencia cuando la base es grande.

base <- read.xlsx(archivo_base)

# Normalizar nombres de variables.

base <-
  base |>
  clean_names()

# Crear identificador interno de analisis.

base <- base |>
  mutate(
    id_analisis = row_number())

# ==============================================================================
# 7. FUNCIONES AUXILIARES
# ==============================================================================

# ------------------------------------------------------------------------------
# 7.1. Funcion para convertir variables a texto de manera segura
# ------------------------------------------------------------------------------

texto_seguro <- function(x) {

  x |>
    as.character() |>
    replace_na("") |>
    str_squish() |>
    str_to_lower()
}


# ------------------------------------------------------------------------------
# 7.2. Funcion para identificar respuestas afirmativas
# ------------------------------------------------------------------------------

normalizar_si <- function(x) {

  texto_seguro(x) %in% c(
    "si",
    "sí",
    "s",
    "1",
    "true",
    "verdadero",
    "afirmativo"
  )
}


# ------------------------------------------------------------------------------
# 7.3. Funcion para obtener una variable si existe
# ------------------------------------------------------------------------------

# Si una columna no existe, devuelve un vector de NA del largo de la base.
# Esto permite que el script continue funcionando aun cuando cambien algunos
# nombres de columnas.

obtener_variable <- function(datos, variable) {

  if (variable %in% names(datos)) {

    return(datos[[variable]])

  } else {

    return(rep(NA_character_, nrow(datos)))
  }
}


# ------------------------------------------------------------------------------
# 7.4. Funcion para obtener el maximo de un vector con NA
# ------------------------------------------------------------------------------

maximo_seguro <- function(x, valor_si_vacio = 0) {

  if (length(x) == 0 || all(is.na(x))) {

    return(valor_si_vacio)

  } else {

    return(max(x, na.rm = TRUE))
  }
}


# ------------------------------------------------------------------------------
# 7.5. Funcion para contar valores distintos no faltantes
# ------------------------------------------------------------------------------

n_distinct_no_na <- function(x) {

  n_distinct(x[!is.na(x) & x != ""])
}


# ==============================================================================
# 8. VARIABLES CIE-10
# ==============================================================================

cie_vars_esperadas <- paste0("cie10_", 1:8)

cie_vars <- intersect(
  cie_vars_esperadas,
  names(base)
)

if (length(cie_vars) == 0) {

  stop(
    paste(
      "No se encontraron variables CIE-10.",
      "Se esperaban columnas llamadas cie10_1 a cie10_8."
    )
  )
}

cat("\n")
cat("Variables CIE-10 encontradas:\n")
print(cie_vars)


# ==============================================================================
# 9. TABLA GENERAL DE FRECUENCIAS CIE-10
# ==============================================================================

tabla_frecuencias_cie <- base |>
  select(
    id_analisis,
    all_of(cie_vars)
  ) |>
  pivot_longer(
    cols = all_of(cie_vars),
    names_to = "cie_variable",
    values_to = "cie10_original"
  ) |>
  mutate(
    cie10_original = str_squish(as.character(cie10_original))
  ) |>
  filter(
    !is.na(cie10_original),
    cie10_original != ""
  ) |>
  count(
    cie10_original,
    sort = TRUE,
    name = "cantidad"
  )

cat("\n")
cat("============================================================\n")
cat("40 CODIGOS CIE-10 MAS FRECUENTES\n")
cat("============================================================\n")

print(
  tabla_frecuencias_cie,
  n = 40
)


# ==============================================================================
# 10. NORMALIZACION DE LOS CODIGOS CIE-10
# ==============================================================================

# Se construye una base larga con una fila por persona y campo diagnostico.
#
# Se conservan:
#
# - cie10_original: valor tal como figura en la base;
# - cie10_limpio: valor normalizado;
# - cie10_4: categoria con un decimal, por ejemplo F84.2;
# - cie10_3: categoria de tres caracteres, por ejemplo F84.
#
# La estrategia jerarquica permite:
#
# - buscar primero el codigo especifico;
# - si no existe, utilizar la categoria general;
# - evitar que F84.2 sea reemplazado por F84;
# - reconocer Q90.0 mediante la categoria general Q90;
# - reconocer F72.1 mediante la categoria general F72.

cie_long_base <- base |>
  select(
    id_analisis,
    all_of(cie_vars)
  ) |>
  pivot_longer(
    cols = all_of(cie_vars),
    names_to = "cie_variable",
    values_to = "cie10_original"
  ) |>
  mutate(
    cie10_original = as.character(cie10_original),
    cie10_original = str_squish(cie10_original)
  ) |>
  filter(
    !is.na(cie10_original),
    cie10_original != ""
  ) |>
  mutate(
    cie10_limpio = cie10_original |>
      str_to_upper() |>
      str_replace_all("\\*", "") |>
      str_replace_all("\\s+", "") |>
      str_trim(),

    cie10_4 = str_extract(
      cie10_limpio,
      "^[A-Z][0-9]{2}(\\.[0-9])?"
    ),

    cie10_3 = str_extract(
      cie10_limpio,
      "^[A-Z][0-9]{2}"
    )
  )


# ==============================================================================
# 11. DICCIONARIO DE EVIDENCIA DE DISCAPACIDAD INTELECTUAL
# ==============================================================================

# Este diccionario se utiliza para definir la puerta de entrada al universo
# principal.
#
# NIVEL_DI = 3:
# Evidencia diagnostica directa o muy especifica.
#
# NIVEL_DI = 2:
# Condicion fuertemente asociada con discapacidad intelectual, pero que requiere
# corroboracion tabular o documental.
#
# NIVEL_DI = 1:
# Indicio debil o complementario. En esta version no se incluyen diagnosticos
# inespecificos como F80, F81, F90 o F84 general.
#
# IMPORTANTE:
#
# - F84 general no se utiliza como prueba de discapacidad intelectual.
# - F84.0 y F84.1 tampoco se utilizan por si solos como puerta de entrada.
# - Los trastornos del lenguaje, aprendizaje o atencion no prueban DI.
# - Las demencias y el deterioro cognitivo adquirido no equivalen a
#   discapacidad intelectual del desarrollo.
# - Los sindromes geneticos ingresan como evidencia asociada, no como
#   confirmacion individual automatica.

diccionario_di <- tribble(

  ~cie10,  ~descripcion_di,                                      ~tipo_evidencia_di, ~nivel_di,

  # Discapacidad intelectual: evidencia directa
  "F70",   "Discapacidad intelectual leve",                      "directa",                   3,
  "F71",   "Discapacidad intelectual moderada",                  "directa",                   3,
  "F72",   "Discapacidad intelectual grave",                     "directa",                   3,
  "F73",   "Discapacidad intelectual profunda",                  "directa",                   3,
  "F78",   "Otra discapacidad intelectual",                      "directa",                   3,
  "F79",   "Discapacidad intelectual no especificada",           "directa",                   3,

  # Neurodesarrollo con referencia especifica a DI grave
  "F84.2", "Sindrome de Rett",                                   "directa_especifica",        3,
  "F84.4", "Trastorno hiperactivo asociado con DI grave",        "directa_especifica",        3,

  # Sindromes geneticos y cromosomicos asociados
  "Q90",   "Sindrome de Down",                                   "asociada",                  2,
  "Q91",   "Sindrome de Edwards o de Patau",                     "asociada",                  2,
  "Q93.3", "Sindrome de Wolf-Hirschhorn",                        "asociada",                  2,
  "Q93.4", "Sindrome de Cri du Chat",                            "asociada",                  2,
  "Q93.5", "Otras deleciones cromosomicas, incluido Angelman",   "asociada",                  2
) |>
  distinct(
    cie10,
    .keep_all = TRUE
  )


# ==============================================================================
# 12. DICCIONARIO DE POSIBLES ALTAS NECESIDADES DE APOYO
# ==============================================================================

# Este diccionario NO define la discapacidad intelectual.
#
# Se aplica para priorizar casos dentro del universo con evidencia directa
# o asociada de discapacidad intelectual.
#
# Los pesos representan fuerza operativa del indicio:
#
# PESO 4:
# Indicio muy fuerte de apoyo humano permanente, supervision continua,
# dependencia intensa o compromiso funcional grave.
#
# PESO 3:
# Indicio fuerte de apoyo frecuente, dependencia importante o afectacion
# multidominio.
#
# PESO 2:
# Indicio intermedio. Requiere combinacion con otras variables.
#
# PESO 1:
# Indicio debil o complementario. No debe definir ANA por si solo.
#
# Los pesos NO representan gravedad medica.
# Los pesos NO son una escala clinica validada.

diccionario_apoyos <- tribble(

  ~cie10,  ~descripcion_apoyo,                                  ~dominio_apoyo,       ~peso_apoyo,

  # ---------------------------------------------------------------------------
  # A. DISCAPACIDAD INTELECTUAL Y NIVEL DE APOYO ESPERABLE
  # ---------------------------------------------------------------------------

  "F70",   "Discapacidad intelectual leve",                      "intelectual",                  1,
  "F71",   "Discapacidad intelectual moderada",                  "intelectual",                  2,
  "F72",   "Discapacidad intelectual grave",                     "intelectual",                  4,
  "F73",   "Discapacidad intelectual profunda",                  "intelectual",                  4,
  "F78",   "Otra discapacidad intelectual",                      "intelectual",                  2,
  "F79",   "Discapacidad intelectual no especificada",           "intelectual",                  2,
  "F84.2", "Sindrome de Rett",                                   "multidominio",                 4,
  "F84.4", "Trastorno hiperactivo asociado con DI grave",        "multidominio",                 4,

  # ---------------------------------------------------------------------------
  # B. DEPENDENCIA FUNCIONAL Y APOYO HUMANO DIRECTO
  # ---------------------------------------------------------------------------

  "Z74.0", "Movilidad reducida",                                 "movilidad",                    2,
  "Z74.1", "Necesidad de ayuda para cuidado personal",           "autocuidado",                  4,
  "Z74.2", "Necesidad de asistencia domiciliaria",               "asistencia_humana",            4,
  "Z74.3", "Necesidad de supervision continua",                  "supervision",                  4,
  "Z74.8", "Otros problemas relacionados con cuidados",          "asistencia_humana",            2,
  "Z74.9", "Problema relacionado con cuidados no especificado",  "asistencia_humana",            1,

  # ---------------------------------------------------------------------------
  # C. DEPENDENCIA DE DISPOSITIVOS
  # ---------------------------------------------------------------------------

  "Z99.0", "Dependencia de aspirador",                           "apoyo_vital",                  4,
  "Z99.1", "Dependencia de respirador",                          "apoyo_vital",                  4,
  "Z99.2", "Dependencia de dialisis",                            "apoyo_vital",                  3,
  "Z99.3", "Dependencia de silla de ruedas",                     "movilidad",                    3,
  "Z99.8", "Dependencia de otros dispositivos",                  "dispositivos",                 2,
  "Z99.9", "Dependencia de dispositivo no especificado",         "dispositivos",                 1,

  # ---------------------------------------------------------------------------
  # D. COMPROMISO MOTOR
  # ---------------------------------------------------------------------------

  "G80",   "Paralisis cerebral",                                 "movilidad",                    3,
  "G81",   "Hemiplejia",                                         "movilidad",                    2,
  "G82",   "Paraplejia o tetraplejia",                           "movilidad",                    4,
  "G83",   "Otros sindromes paraliticos",                        "movilidad",                    2,

  # ---------------------------------------------------------------------------
  # E. CONDICIONES NEUROLOGICAS O NEURODEGENERATIVAS
  # ---------------------------------------------------------------------------

  # Estas condiciones no identifican DI.
  # Solo aportan a la priorizacion si la persona ya tiene evidencia de DI.

  "G20",   "Enfermedad de Parkinson",                            "neurologico",                  2,
  "G21",   "Parkinsonismo secundario",                           "neurologico",                  2,
  "G30",   "Enfermedad de Alzheimer",                            "neurologico",                  2,
  "G35",   "Esclerosis multiple",                                "neurologico",                  2,
  "G40",   "Epilepsia",                                          "neurologico",                  2,
  "G40.2", "Epilepsia focal compleja",                           "neurologico",                  3,
  "I69",   "Secuelas de enfermedad cerebrovascular",             "neurologico",                  2,

  # ---------------------------------------------------------------------------
  # F. FUNCIONES COTIDIANAS
  # ---------------------------------------------------------------------------

  "R13",   "Disfagia",                                           "alimentacion",                 3,
  "R26",   "Trastornos de la marcha",                            "movilidad",                    1,
  "R26.0", "Marcha ataxica",                                     "movilidad",                    1,
  "R26.2", "Dificultad para caminar",                            "movilidad",                    1,
  "R26.8", "Otros trastornos de la marcha",                      "movilidad",                    1,
  "R27",   "Falta de coordinacion",                              "movilidad",                    1,
  "R32",   "Incontinencia urinaria",                             "autocuidado",                  1,
  "R47",   "Alteraciones del habla",                             "comunicacion",                 1,
  "R47.1", "Disartria",                                          "comunicacion",                 2,

  # ---------------------------------------------------------------------------
  # G. APOYO VITAL Y RESPIRATORIO
  # ---------------------------------------------------------------------------

  "J96",   "Insuficiencia respiratoria",                         "apoyo_vital",                  3,
  "J96.0", "Insuficiencia respiratoria aguda",                   "apoyo_vital",                  3,
  "Z93",   "Presencia de abertura artificial",                   "apoyo_vital",                  3,

  # ---------------------------------------------------------------------------
  # H. AMPUTACIONES Y AUSENCIA DE MIEMBROS
  # ---------------------------------------------------------------------------

  "S48.1", "Amputacion de brazo",                                "movilidad",                    2,
  "S98.2", "Amputacion bilateral de pie",                        "movilidad",                    3,
  "S98.3", "Otras amputaciones de pie",                          "movilidad",                    2,
  "Z89.5", "Ausencia adquirida de pierna",                       "movilidad",                    2,
  "Z89.6", "Ausencia adquirida de ambas piernas",                "movilidad",                    3,

  # ---------------------------------------------------------------------------
  # I. PROXY FUNCIONAL ADMINISTRATIVO
  # ---------------------------------------------------------------------------

  "Z73.6", "Limitacion de actividades por discapacidad",         "proxy_funcional",              1
) |>
  distinct(
    cie10,
    .keep_all = TRUE
  )


# ==============================================================================
# 13. DICCIONARIO DE DOMINIOS COMPLEMENTARIOS
# ==============================================================================

# Los dominios sensoriales y de comunicacion no identifican DI ni ANA por si
# solos. Se utilizan para medir complejidad multidominio.
#
# Por ejemplo:
#
# - H90 indica un dominio auditivo;
# - H54 indica un dominio visual;
# - Z97.4 indica presencia de apoyo auditivo;
# - F80 indica dificultades del desarrollo del habla o lenguaje.
#
# Una persona puede tener una deficiencia sensorial importante sin presentar
# discapacidad intelectual. Por eso estas variables no funcionan como puerta
# de entrada al universo principal.

diccionario_complementario <- tribble(

  ~cie10,  ~descripcion_complementaria,                         ~dominio_complementario,

  "H90",   "Perdida auditiva",                                  "auditivo",
  "H54",   "Ceguera o disminucion de la agudeza visual",         "visual",
  "H53.4", "Defectos del campo visual",                          "visual",
  "Z97.4", "Presencia de audifono",                              "apoyo_auditivo",
  "F80",   "Trastornos del desarrollo del habla y lenguaje",     "comunicacion",
  "R47",   "Alteraciones del habla",                             "comunicacion",
  "R13",   "Disfagia",                                           "alimentacion",
  "R26",   "Trastornos de la marcha",                            "movilidad",
  "R32",   "Incontinencia urinaria",                             "autocuidado"
) |>
  distinct(
    cie10,
    .keep_all = TRUE
  )


# ==============================================================================
# 14. FUNCION DE EMPAREJAMIENTO JERARQUICO
# ==============================================================================

# Esta funcion:
#
# 1. Busca primero coincidencias de cuatro caracteres.
# 2. Si no encuentra una coincidencia especifica, busca tres caracteres.
# 3. Conserva la clasificacion mas especifica disponible.
#
# Permite que:
#
# - F84.2 use su entrada especifica;
# - Q90.0 utilice Q90;
# - F72.1 utilice F72;
# - G40.2 tenga prioridad sobre G40.

clasificar_jerarquico <- function# ==============================================================================
# BECA: DISCAPACIDAD INTELECTUAL Y ALTAS NECESIDADES DE APOYO
# CIUDAD AUTONOMA DE BUENOS AIRES
# ==============================================================================
#
# SCRIPT:
# Identificacion del universo con indicios de discapacidad intelectual
# y priorizacion de casos para la segunda etapa de revision documental.
#
# AUTOR:
# Marcos Andres May
#
# VERSION:
# Septiembre de 2026
#
# ==============================================================================
# 1. OBJETIVO GENERAL
# ==============================================================================
#
# La poblacion objetivo de la investigacion esta constituida por:
#
#   PERSONAS CON DISCAPACIDAD INTELECTUAL
#           +
#   POSIBLES ALTAS NECESIDADES DE APOYO
#
# Estas dos condiciones no deben confundirse.
#
# El procedimiento se organiza en dos etapas sucesivas:
#
# ETAPA A:
# Identificar registros con evidencia directa o indicios consistentes de
# discapacidad intelectual.
#
# ETAPA B:
# Dentro del universo anterior, identificar y ordenar registros con posibles
# altas necesidades de apoyo.
#
# El indice resultante NO:
#
# - diagnostica discapacidad intelectual;
# - determina de manera definitiva altas necesidades de apoyo;
# - reemplaza una evaluacion clinica o funcional;
# - mide prevalencia poblacional;
# - establece elegibilidad para prestaciones;
# - debe utilizarse para excluir derechos o beneficios.
#
# El indice SI:
#
# - organiza la seleccion de casos para la segunda etapa de la beca;
# - permite construir estratos de prioridad para revision documental;
# - combina informacion diagnostica, funcional y administrativa;
# - permite contrastar la base tabular con certificados o legajos;
# - ayuda a identificar perfiles que requieren validacion documental.
#
# ==============================================================================
# 2. PRINCIPIOS METODOLOGICOS
# ==============================================================================
#
# 2.1. PUERTA DE ENTRADA
#
# La discapacidad intelectual constituye la puerta de entrada al universo
# principal. Una persona con alta dependencia motora, sensorial o respiratoria,
# pero sin indicios de discapacidad intelectual, no integra automaticamente
# la poblacion objetivo principal de esta investigacion.
#
# 2.2. PRIORIZACION POSTERIOR
#
# Los indicadores de dependencia, asistencia humana, supervision, movilidad,
# alimentacion, comunicacion, dispositivos y complejidad multidominio se aplican
# despues de identificar indicios de discapacidad intelectual.
#
# 2.3. NIVELES DE INFERENCIA
#
# El script diferencia:
#
# a) Evidencia directa de discapacidad intelectual:
#    diagnosticos F70-F79, tipo de deficiencia intelectual y codigos
#    especificamente asociados con discapacidad intelectual grave.
#
# b) Evidencia asociada:
#    sindromes geneticos frecuentemente asociados con discapacidad intelectual,
#    que requieren corroboracion mediante otras variables o documentos.
#
# c) Aproximaciones funcionales:
#    diagnosticos o registros relacionados con autocuidado, movilidad,
#    alimentacion, comunicacion, supervision o apoyo vital.
#
# d) Proxies administrativos (revisar esto):
#    ley de acompanante, vivienda colectiva, equipamiento, deficiencia multiple
#    y otros campos administrativos que pueden aproximar necesidades de apoyo.
#
# e) Validacion documental:
#    revision de certificados o legajos para observar intensidad, frecuencia,
#    permanencia y dominios concretos de los apoyos requeridos.
#
# 2.4. UNIDAD DE ANALISIS
#
# La unidad de analisis utilizada por este script es la persona o registro
# individual de la base.
#
#  (ver esto para ver ids, legajos)
# La variable "id_analisis" se genera con row_number(). Si la base contiene
# un identificador anonimizado estable de persona, conviene reemplazar
# "id_analisis" por ese identificador.
#
# 2.5. CARACTER EXPLORATORIO
#
# Los pesos y puntos de corte son operativos, exploratorios y perfectibles.
# Deben revisarse mediante:
#
# - analisis de distribucion;
# - revision de casos reales;
# - consulta con especialistas;
# - contraste con evidencia documental;
# - analisis de falsos positivos y falsos negativos.
#
# ==============================================================================


{library(httr)
library(jsonlite)
library(tidyverse)
library(stringr)
library(tictoc)
library(googledrive)
library(here)
library(googlesheets4)
library(openxlsx)
library(janitor)
library(readxl)}


# ==============================================================================
# 4. CARPETAS DE TRABAJO
# ==============================================================================

dir.create(
  path = "data",
  showWarnings = FALSE,
  recursive = TRUE
)

dir.create(
  path = "resultados",
  showWarnings = FALSE,
  recursive = TRUE
)


# ==============================================================================
# 5. DESCARGA Y LECTURA DE LA BASE
# ==============================================================================

# Identificador del archivo de Google Drive.
# Se utiliza el ID y no el enlace HTML completo.

#id_archivo_drive <- "1sAfzu82spdX3bNjg7vS0wRQrnoIIuAOh" #es la base que me paso r 
#https://docs.google.com/spreadsheets/d/1sAfzu82spdX3bNjg7vS0wRQrnoIIuAOh/edit?usp=drive_link&ouid=118184938313502858180&rtpof=true&sd=true
archivo_base <- file.path(
  "data",
  "CUD vigentes residentes en CABA anonimizada 1-10-2025.xlsx"
)

# Descargar el archivo.
#
# Si el archivo ya existe y no se desea descargar nuevamente,
# comentar este bloque.

#drive_download(
#  file = as_id(id_archivo_drive),
#  path = archivo_base,
#  overwrite = TRUE
#)

# Leer la base.
#
# show_col_types = FALSE evita imprimir todos los tipos de columna.
# guess_max elevado mejora la inferencia cuando la base es grande.

base <- read.xlsx(archivo_base)

# Normalizar nombres de variables.

base <-
  base |>
  clean_names()

# Crear identificador interno de analisis.(
    datos,
    diccionario,
    columna_codigo = "cie10",
    columnas_resultado
) {

  diccionario_especifico <- diccionario |>
    filter(
      str_detect(.data[[columna_codigo]], "\\.")
    ) |>
    rename(
      cie10_4 = all_of(columna_codigo)
    )

  diccionario_general <- diccionario |>
    filter(
      !str_detect(.data[[columna_codigo]], "\\.")
    ) |>
    rename(
      cie10_3 = all_of(columna_codigo)
    )

  nombres_especificos <- paste0(
    columnas_resultado,
    "_especifico"
  )

  nombres_generales <- paste0(
    columnas_resultado,
    "_general"
  )

  diccionario_especifico <- diccionario_especifico |>
    rename_with(
      .fn = ~ nombres_especificos,
      .cols = all_of(columnas_resultado)
    )

  diccionario_general <- diccionario_general |>
    rename_with(
      .fn = ~ nombres_generales,
      .cols = all_of(columnas_resultado)
    )

  resultado <- datos |>
    left_join(
      diccionario_especifico,
      by = "cie10_4"
    ) |>
    left_join(
      diccionario_general,
      by = "cie10_3"
    )

  for (i in seq_along(columnas_resultado)) {

    nombre_final <- columnas_resultado[i]
    nombre_especifico <- nombres_especificos[i]
    nombre_general <- nombres_generales[i]

    resultado[[nombre_final]] <- coalesce(
      resultado[[nombre_especifico]],
      resultado[[nombre_general]]
    )
  }

  resultado |>
    select(
      -all_of(nombres_especificos),
      -all_of(nombres_generales)
    )
}



# ==============================================================================
# 15. CLASIFICACION CIE SEGUN EVIDENCIA DE DI
# ==============================================================================

cie_long_di <- clasificar_jerarquico(
  datos = cie_long_base,
  diccionario = diccionario_di,
  columna_codigo = "cie10",
  columnas_resultado = c(
    "descripcion_di",
    "tipo_evidencia_di",
    "nivel_di"
  )
) |>
  mutate(
    codigo_diccionario_di = case_when(
      !is.na(nivel_di) &
        cie10_4 %in% diccionario_di$cie10 ~ cie10_4,

      !is.na(nivel_di) ~ cie10_3,

      TRUE ~ NA_character_
    )
  )


# ==============================================================================
# 16. CLASIFICACION CIE SEGUN INDICIOS DE APOYO
# ==============================================================================

cie_long_apoyos <- clasificar_jerarquico(
  datos = cie_long_base,
  diccionario = diccionario_apoyos,
  columna_codigo = "cie10",
  columnas_resultado = c(
    "descripcion_apoyo",
    "dominio_apoyo",
    "peso_apoyo"
  )
) |>
  mutate(
    codigo_diccionario_apoyo = case_when(
      !is.na(peso_apoyo) &
        cie10_4 %in% diccionario_apoyos$cie10 ~ cie10_4,

      !is.na(peso_apoyo) ~ cie10_3,

      TRUE ~ NA_character_
    )
  )


# ==============================================================================
# 17. CLASIFICACION DE DOMINIOS COMPLEMENTARIOS
# ==============================================================================

cie_long_complementario <- clasificar_jerarquico(
  datos = cie_long_base,
  diccionario = diccionario_complementario,
  columna_codigo = "cie10",
  columnas_resultado = c(
    "descripcion_complementaria",
    "dominio_complementario"
  )
) |>
  mutate(
    codigo_diccionario_complementario = case_when(
      !is.na(dominio_complementario) &
        cie10_4 %in% diccionario_complementario$cie10 ~ cie10_4,

      !is.na(dominio_complementario) ~ cie10_3,

      TRUE ~ NA_character_
    )
  )


# ==============================================================================
# 18. INDICADORES DIAGNOSTICOS DE DI A NIVEL PERSONA
# ==============================================================================

# Se elimina la repeticion del mismo codigo dentro de la misma persona.
#
# Una persona puede tener el mismo diagnostico cargado en mas de un campo CIE.
# Esa repeticion no debe aumentar artificialmente la evidencia.

indicadores_di_cie <- cie_long_di |>
  filter(
    !is.na(nivel_di)
  ) |>
  distinct(
    id_analisis,
    codigo_diccionario_di,
    descripcion_di,
    tipo_evidencia_di,
    nivel_di
  ) |>
  group_by(
    id_analisis
  ) |>
  summarise(
    nivel_di_cie = maximo_seguro(nivel_di),

    tiene_di_directa_cie = any(
      tipo_evidencia_di %in% c(
        "directa",
        "directa_especifica"
      )
    ),

    tiene_di_asociada_cie = any(
      tipo_evidencia_di == "asociada"
    ),

    cantidad_codigos_di = n_distinct_no_na(
      codigo_diccionario_di
    ),

    codigos_di_detectados = paste(
      sort(unique(codigo_diccionario_di)),
      collapse = "; "
    ),

    descripciones_di = paste(
      sort(unique(descripcion_di)),
      collapse = "; "
    ),

    .groups = "drop"
  )


# ==============================================================================
# 19. INDICADORES ADMINISTRATIVOS DE DISCAPACIDAD INTELECTUAL
# ==============================================================================

# Se utilizan las variables:
#
# - tipo_de_deficiencia;
# - tipo_de_deficiencia_simple_multiple.
#
# La busqueda textual debe revisarse con las categorias reales de la base.
#
# "intelect" permite detectar expresiones como:
#
# - intelectual;
# - deficiencia intelectual;
# - discapacidad intelectual.
#
# La deficiencia multiple no prueba DI por si sola.
# Solo se considera corroboracion cuando aparece un componente intelectual
# explicito en el tipo de deficiencia.

variable_tipo_deficiencia <- obtener_variable(
  base,
  "tipo_de_deficiencia"
)

variable_simple_multiple <- obtener_variable(
  base,
  "tipo_de_deficiencia_simple_multiple"
)

indicadores_di_administrativos <- base |>
  transmute(
    id_analisis,

    texto_tipo_deficiencia = texto_seguro(
      variable_tipo_deficiencia
    ),

    texto_simple_multiple = texto_seguro(
      variable_simple_multiple
    ),

    ind_deficiencia_intelectual = as.integer(
      str_detect(
        texto_tipo_deficiencia,
        "intelect"
      )
    ),

    ind_deficiencia_multiple = as.integer(
      str_detect(
        texto_simple_multiple,
        "multiple|múltiple"
      )
    ),

    ind_multiple_con_componente_intelectual = as.integer(
      ind_deficiencia_multiple == 1 &
        ind_deficiencia_intelectual == 1
    )
  )


# ==============================================================================
# 20. NIVEL INTEGRADO DE EVIDENCIA DE DISCAPACIDAD INTELECTUAL
# ==============================================================================

# CLASIFICACION:
#
# 1_DIRECTA
#
# Existe:
#
# - un diagnostico F70-F79;
# - F84.2 o F84.4;
# - o tipo de deficiencia intelectual explicito.
#
# 2_FUERTE_ASOCIADA
#
# Existe:
#
# - una condicion genetica asociada;
# - y ademas aparece deficiencia multiple o algun componente intelectual.
#
# 3_ASOCIADA_NO_CONFIRMADA
#
# Existe un codigo genetico asociado, como Q90, Q91 o Q93.x, pero no se observa
# una corroboracion adicional en las variables tabulares utilizadas.
#
# 4_SIN_INDICIOS_SUFICIENTES
#
# No se detectaron indicadores suficientes de DI mediante las reglas actuales.
#
# UNIVERSO PRINCIPAL:
#
# - 1_DIRECTA
# - 2_FUERTE_ASOCIADA
#
# UNIVERSO EXPLORATORIO:
#
# - 3_ASOCIADA_NO_CONFIRMADA
#
# Los casos asociados no confirmados pueden ser relevantes para una submuestra
# documental, pero no deben contabilizarse como DI confirmada.

universo_di <- base |>
  select(
    id_analisis
  ) |>
  left_join(
    indicadores_di_cie,
    by = "id_analisis"
  ) |>
  left_join(
    indicadores_di_administrativos,
    by = "id_analisis"
  ) |>
  mutate(
    across(
      c(
        nivel_di_cie,
        cantidad_codigos_di,
        ind_deficiencia_intelectual,
        ind_deficiencia_multiple,
        ind_multiple_con_componente_intelectual
      ),
      ~ replace_na(.x, 0)
    ),

    tiene_di_directa_cie = replace_na(
      tiene_di_directa_cie,
      FALSE
    ),

    tiene_di_asociada_cie = replace_na(
      tiene_di_asociada_cie,
      FALSE
    ),

    evidencia_di_directa =
      tiene_di_directa_cie |
      ind_deficiencia_intelectual == 1,

    evidencia_di_asociada_fuerte =
      !evidencia_di_directa &
      tiene_di_asociada_cie &
      (
        ind_multiple_con_componente_intelectual == 1 |
        ind_deficiencia_multiple == 1
      ),

    evidencia_di_asociada_no_confirmada =
      !evidencia_di_directa &
      !evidencia_di_asociada_fuerte &
      tiene_di_asociada_cie,

    nivel_evidencia_di = case_when(
      evidencia_di_directa ~
        "1_DIRECTA",

      evidencia_di_asociada_fuerte ~
        "2_FUERTE_ASOCIADA",

      evidencia_di_asociada_no_confirmada ~
        "3_ASOCIADA_NO_CONFIRMADA",

      TRUE ~
        "4_SIN_INDICIOS_SUFICIENTES"
    ),

    integra_universo_di_principal =
      nivel_evidencia_di %in% c(
        "1_DIRECTA",
        "2_FUERTE_ASOCIADA"
      ),

    integra_universo_di_ampliado =
      nivel_evidencia_di %in% c(
        "1_DIRECTA",
        "2_FUERTE_ASOCIADA",
        "3_ASOCIADA_NO_CONFIRMADA"
      )
  )


# ==============================================================================
# 21. INDICADORES DIAGNOSTICOS DE APOYO A NIVEL PERSONA
# ==============================================================================

# Para evitar inflar el puntaje:
#
# - se elimina el diagnostico repetido;
# - se conserva el maximo peso dentro de cada dominio;
# - se calcula el maximo general;
# - se suma solamente un peso por dominio.
#
# Esto evita que una persona con varios codigos similares dentro del mismo
# dominio reciba un puntaje artificialmente alto.

apoyos_por_dominio <- cie_long_apoyos |>
  filter(
    !is.na(dominio_apoyo),
    !is.na(peso_apoyo)
  ) |>
  distinct(
    id_analisis,
    codigo_diccionario_apoyo,
    dominio_apoyo,
    peso_apoyo
  ) |>
  group_by(
    id_analisis,
    dominio_apoyo
  ) |>
  summarise(
    peso_dominio = maximo_seguro(peso_apoyo),
    cantidad_codigos_dominio = n_distinct_no_na(
      codigo_diccionario_apoyo
    ),
    .groups = "drop"
  )

indicadores_apoyo_cie <- apoyos_por_dominio |>
  group_by(
    id_analisis
  ) |>
  summarise(
    peso_maximo_apoyo_cie = maximo_seguro(
      peso_dominio
    ),

    suma_pesos_por_dominio = sum(
      peso_dominio,
      na.rm = TRUE
    ),

    cantidad_dominios_apoyo = n_distinct_no_na(
      dominio_apoyo
    ),

    tiene_apoyo_muy_fuerte_cie = any(
      peso_dominio >= 4
    ),

    tiene_apoyo_fuerte_cie = any(
      peso_dominio >= 3
    ),

    dominios_apoyo_detectados = paste(
      sort(unique(dominio_apoyo)),
      collapse = "; "
    ),

    .groups = "drop"
  )


# ==============================================================================
# 22. PRESENCIA DE APOYO HUMANO DIRECTO
# ==============================================================================

# Los codigos Z74.1, Z74.2 y Z74.3 se tratan por separado porque se aproximan
# de manera mas directa a:
#
# - ayuda para cuidado personal;
# - asistencia domiciliaria;
# - supervision continua.
#
# Estos codigos tienen mayor cercania conceptual con altas necesidades de
# apoyo que un diagnostico medico aislado.


apoyo_humano_directo <- cie_long_apoyos |>
  group_by(
    id_analisis
  ) |>
  summarise(
    ind_ayuda_cuidado_personal = as.integer(
      any(cie10_4 == "Z74.1", na.rm = TRUE)
    ),

    ind_asistencia_domiciliaria = as.integer(
      any(cie10_4 == "Z74.2", na.rm = TRUE)
    ),

    ind_supervision_continua = as.integer(
      any(cie10_4 == "Z74.3", na.rm = TRUE)
    ),

    ind_apoyo_humano_directo = as.integer(
      ind_ayuda_cuidado_personal == 1 |
        ind_asistencia_domiciliaria == 1 |
        ind_supervision_continua == 1
    ),

    .groups = "drop"
  )


# ==============================================================================
# 23. COMPLEJIDAD MULTIDOMINIO
# ==============================================================================

indicadores_complementarios <- cie_long_complementario |>
  filter(
    !is.na(dominio_complementario)
  ) |>
  distinct(
    id_analisis,
    codigo_diccionario_complementario,
    dominio_complementario
  ) |>
  group_by(
    id_analisis
  ) |>
  summarise(
    ind_visual = as.integer(
      any(dominio_complementario == "visual")
    ),

    ind_auditivo = as.integer(
      any(dominio_complementario == "auditivo")
    ),

    ind_apoyo_auditivo = as.integer(
      any(dominio_complementario == "apoyo_auditivo")
    ),

    ind_comunicacion = as.integer(
      any(dominio_complementario == "comunicacion")
    ),

    ind_alimentacion = as.integer(
      any(dominio_complementario == "alimentacion")
    ),

    ind_movilidad = as.integer(
      any(dominio_complementario == "movilidad")
    ),

    ind_autocuidado = as.integer(
      any(dominio_complementario == "autocuidado")
    ),

    cantidad_dominios_complementarios = n_distinct(
      dominio_complementario[
        dominio_complementario != "apoyo_auditivo"
      ]
    ),

    dominios_complementarios = paste(
      sort(unique(dominio_complementario)),
      collapse = "; "
    ),

    .groups = "drop"
  )


# ==============================================================================
# 24. INDICADORES ADMINISTRATIVOS DE POSIBLES APOYOS
# ==============================================================================

variable_ley_acompanante <- obtener_variable(
  base,
  "ley_de_acompanante"
)

variable_vivienda <- obtener_variable(
  base,
  "vivienda_particular_o_colectiva"
)

variable_equipamiento_1 <- obtener_variable(
  base,
  "equipamiento_1"
)

indicadores_administrativos <- base |>
  transmute(
    id_analisis,

    texto_ley_acompanante = texto_seguro(
      variable_ley_acompanante
    ),

    texto_vivienda = texto_seguro(
      variable_vivienda
    ),

    texto_equipamiento_1 = texto_seguro(
      variable_equipamiento_1
    ),

    ind_ley_acompanante = as.integer(
      normalizar_si(variable_ley_acompanante) |
        str_detect(
          texto_ley_acompanante,
          "acompan|acompañ"
        )
    ),

    ind_vivienda_colectiva = as.integer(
      str_detect(
        texto_vivienda,
        "colect"
      )
    ),

    ind_equipamiento = as.integer(
      texto_equipamiento_1 != "" &
        !texto_equipamiento_1 %in% c(
          "no",
          "ninguno",
          "ninguna",
          "sin equipamiento",
          "no requiere"
        )
    )
  ) |>
  left_join(
    indicadores_di_administrativos |>
      select(
        id_analisis,
        ind_deficiencia_multiple
      ),
    by = "id_analisis"
  ) |>
  mutate(
    ind_deficiencia_multiple = replace_na(
      ind_deficiencia_multiple,
      0
    ),

    # Puntaje administrativo exploratorio.
    #
    # Ley de acompanante recibe mayor peso porque se aproxima a una necesidad
    # reconocida de asistencia.
    #
    # Vivienda colectiva y deficiencia multiple se consideran proxies.
    #
    # Equipamiento indica presencia de apoyos tecnicos, pero no necesariamente
    # dependencia humana intensa.

    puntaje_administrativo =
      3 * ind_ley_acompanante +
      2 * ind_vivienda_colectiva +
      2 * ind_deficiencia_multiple +
      1 * ind_equipamiento
  )


# ==============================================================================
# 25. CONSTRUCCION DE LA BASE INTEGRADA DE PRIORIZACION
# ==============================================================================

priorizacion <- base |>
  left_join(
    universo_di |>
      select(
        id_analisis,
        nivel_di_cie,
        tiene_di_directa_cie,
        tiene_di_asociada_cie,
        ind_deficiencia_intelectual,
        ind_deficiencia_multiple,
        ind_multiple_con_componente_intelectual,
        cantidad_codigos_di,
        codigos_di_detectados,
        descripciones_di,
        nivel_evidencia_di,
        integra_universo_di_principal,
        integra_universo_di_ampliado
      ),
    by = "id_analisis"
  ) |>
  left_join(
    indicadores_apoyo_cie,
    by = "id_analisis"
  ) |>
  left_join(
    apoyo_humano_directo,
    by = "id_analisis"
  ) |>
  left_join(
    indicadores_complementarios,
    by = "id_analisis"
  ) |>
  left_join(
    indicadores_administrativos |>
      select(
        id_analisis,
        ind_ley_acompanante,
        ind_vivienda_colectiva,
        ind_equipamiento,
        puntaje_administrativo
      ),
    by = "id_analisis"
  ) |>
  mutate(
    # Reemplazar faltantes numericos por cero.

    across(
      c(
        nivel_di_cie,
        cantidad_codigos_di,
        peso_maximo_apoyo_cie,
        suma_pesos_por_dominio,
        cantidad_dominios_apoyo,
        cantidad_dominios_complementarios,
        ind_ley_acompanante,
        ind_vivienda_colectiva,
        ind_equipamiento,
        puntaje_administrativo,
        ind_ayuda_cuidado_personal,
        ind_asistencia_domiciliaria,
        ind_supervision_continua,
        ind_apoyo_humano_directo,
        ind_visual,
        ind_auditivo,
        ind_apoyo_auditivo,
        ind_comunicacion,
        ind_alimentacion,
        ind_movilidad,
        ind_autocuidado
      ),
      ~ replace_na(.x, 0)# ==============================================================================
# BECA: DISCAPACIDAD INTELECTUAL Y ALTAS NECESIDADES DE APOYO
# CIUDAD AUTONOMA DE BUENOS AIRES
# ==============================================================================
#
# SCRIPT:
# Identificacion del universo con indicios de discapacidad intelectual
# y priorizacion de casos para la segunda etapa de revision documental.
#
# AUTOR:
# Marcos Andres May
#
# VERSION:
# Septiembre de 2026
#
# ==============================================================================
# 1. OBJETIVO GENERAL
# ==============================================================================
#
# La poblacion objetivo de la investigacion esta constituida por:
#
#   PERSONAS CON DISCAPACIDAD INTELECTUAL
#           +
#   POSIBLES ALTAS NECESIDADES DE APOYO
#
# Estas dos condiciones no deben confundirse.
#
# El procedimiento se organiza en dos etapas sucesivas:
#
# ETAPA A:
# Identificar registros con evidencia directa o indicios consistentes de
# discapacidad intelectual.
#
# ETAPA B:
# Dentro del universo anterior, identificar y ordenar registros con posibles
# altas necesidades de apoyo.
#
# El indice resultante NO:
#
# - diagnostica discapacidad intelectual;
# - determina de manera definitiva altas necesidades de apoyo;
# - reemplaza una evaluacion clinica o funcional;
# - mide prevalencia poblacional;
# - establece elegibilidad para prestaciones;
# - debe utilizarse para excluir derechos o beneficios.
#
# El indice SI:
#
# - organiza la seleccion de casos para la segunda etapa de la beca;
# - permite construir estratos de prioridad para revision documental;
# - combina informacion diagnostica, funcional y administrativa;
# - permite contrastar la base tabular con certificados o legajos;
# - ayuda a identificar perfiles que requieren validacion documental.
#
# ==============================================================================
# 2. PRINCIPIOS METODOLOGICOS
# ==============================================================================
#
# 2.1. PUERTA DE ENTRADA
#
# La discapacidad intelectual constituye la puerta de entrada al universo
# principal. Una persona con alta dependencia motora, sensorial o respiratoria,
# pero sin indicios de discapacidad intelectual, no integra automaticamente
# la poblacion objetivo principal de esta investigacion.
#
# 2.2. PRIORIZACION POSTERIOR
#
# Los indicadores de dependencia, asistencia humana, supervision, movilidad,
# alimentacion, comunicacion, dispositivos y complejidad multidominio se aplican
# despues de identificar indicios de discapacidad intelectual.
#
# 2.3. NIVELES DE INFERENCIA
#
# El script diferencia:
#
# a) Evidencia directa de discapacidad intelectual:
#    diagnosticos F70-F79, tipo de deficiencia intelectual y codigos
#    especificamente asociados con discapacidad intelectual grave.
#
# b) Evidencia asociada:
#    sindromes geneticos frecuentemente asociados con discapacidad intelectual,
#    que requieren corroboracion mediante otras variables o documentos.
#
# c) Aproximaciones funcionales:
#    diagnosticos o registros relacionados con autocuidado, movilidad,
#    alimentacion, comunicacion, supervision o apoyo vital.
#
# d) Proxies administrativos (revisar esto):
#    ley de acompanante, vivienda colectiva, equipamiento, deficiencia multiple
#    y otros campos administrativos que pueden aproximar necesidades de apoyo.
#
# e) Validacion documental:
#    revision de certificados o legajos para observar intensidad, frecuencia,
#    permanencia y dominios concretos de los apoyos requeridos.
#
# 2.4. UNIDAD DE ANALISIS
#
# La unidad de analisis utilizada por este script es la persona o registro
# individual de la base.
#
#  (ver esto para ver ids, legajos)
# La variable "id_analisis" se genera con row_number(). Si la base contiene
# un identificador anonimizado estable de persona, conviene reemplazar
# "id_analisis" por ese identificador.
#
# 2.5. CARACTER EXPLORATORIO
#
# Los pesos y puntos de corte son operativos, exploratorios y perfectibles.
# Deben revisarse mediante:
#
# - analisis de distribucion;
# - revision de casos reales;
# - consulta con especialistas;
# - contraste con evidencia documental;
# - analisis de falsos positivos y falsos negativos.
#
# ==============================================================================


{library(httr)
library(jsonlite)
library(tidyverse)
library(stringr)
library(tictoc)
library(googledrive)
library(here)
library(googlesheets4)
library(openxlsx)
library(janitor)
library(readxl)}


# ==============================================================================
# 4. CARPETAS DE TRABAJO
# ==============================================================================

dir.create(
  path = "data",
  showWarnings = FALSE,
  recursive = TRUE
)

dir.create(
  path = "resultados",
  showWarnings = FALSE,
  recursive = TRUE
)


# ==============================================================================
# 5. DESCARGA Y LECTURA DE LA BASE
# ==============================================================================

# Identificador del archivo de Google Drive.
# Se utiliza el ID y no el enlace HTML completo.

#id_archivo_drive <- "1sAfzu82spdX3bNjg7vS0wRQrnoIIuAOh" #es la base que me paso r 
#https://docs.google.com/spreadsheets/d/1sAfzu82spdX3bNjg7vS0wRQrnoIIuAOh/edit?usp=drive_link&ouid=118184938313502858180&rtpof=true&sd=true
archivo_base <- file.path(
  "data",
  "CUD vigentes residentes en CABA anonimizada 1-10-2025.xlsx"
)

# Descargar el archivo.
#
# Si el archivo ya existe y no se desea descargar nuevamente,
# comentar este bloque.

#drive_download(
#  file = as_id(id_archivo_drive),
#  path = archivo_base,
#  overwrite = TRUE
#)

# Leer la base.
#
# show_col_types = FALSE evita imprimir todos los tipos de columna.
# guess_max elevado mejora la inferencia cuando la base es grande.

base <- read.xlsx(archivo_base)

# Normalizar nombres de variables.

base <-
  base |>
  clean_names()

# Crear identificador interno de analisis.
    ),

    tiene_apoyo_muy_fuerte_cie = replace_na(
      tiene_apoyo_muy_fuerte_cie,
      FALSE
    ),

    tiene_apoyo_fuerte_cie = replace_na(
      tiene_apoyo_fuerte_cie,
      FALSE
    ),

    # Cantidad integrada de dominios.
    #
    # Se toma el maximo entre los dominios reconocidos por el diccionario de
    # apoyos y los dominios complementarios. No se suman directamente porque
    # algunos dominios pueden aparecer en ambos diccionarios.

    cantidad_dominios_integrados = pmax(
      cantidad_dominios_apoyo,
      cantidad_dominios_complementarios,
      na.rm = TRUE
    ),

    # Puntaje de priorizacion.
    #
    # Este puntaje solo se interpreta dentro del universo con indicios de DI.
    #
    # Componentes:
    #
    # - maximo peso diagnostico o funcional;
    # - cantidad de dominios, limitada a tres puntos;
    # - proxies administrativos.
    #
    # La limitacion evita que una gran cantidad de diagnosticos leves produzca
    # un puntaje desproporcionado.

    puntaje_priorizacion =
      peso_maximo_apoyo_cie +
      pmin(cantidad_dominios_integrados, 3) +
      puntaje_administrativo,

    # Variable que resume existencia de indicios importantes de apoyo.
# ==============================================================================
# BECA: DISCAPACIDAD INTELECTUAL Y ALTAS NECESIDADES DE APOYO
# CIUDAD AUTONOMA DE BUENOS AIRES
# ==============================================================================
#
# SCRIPT:
# Identificacion del universo con indicios de discapacidad intelectual
# y priorizacion de casos para la segunda etapa de revision documental.
#
# AUTOR:
# Marcos Andres May
#
# VERSION:
# Septiembre de 2026
#
# ==============================================================================
# 1. OBJETIVO GENERAL
# ==============================================================================
#
# La poblacion objetivo de la investigacion esta constituida por:
#
#   PERSONAS CON DISCAPACIDAD INTELECTUAL
#           +
#   POSIBLES ALTAS NECESIDADES DE APOYO
#
# Estas dos condiciones no deben confundirse.
#
# El procedimiento se organiza en dos etapas sucesivas:
#
# ETAPA A:
# Identificar registros con evidencia directa o indicios consistentes de
# discapacidad intelectual.
#
# ETAPA B:
# Dentro del universo anterior, identificar y ordenar registros con posibles
# altas necesidades de apoyo.
#
# El indice resultante NO:
#
# - diagnostica discapacidad intelectual;
# - determina de manera definitiva altas necesidades de apoyo;
# - reemplaza una evaluacion clinica o funcional;
# - mide prevalencia poblacional;
# - establece elegibilidad para prestaciones;
# - debe utilizarse para excluir derechos o beneficios.
#
# El indice SI:
#
# - organiza la seleccion de casos para la segunda etapa de la beca;
# - permite construir estratos de prioridad para revision documental;
# - combina informacion diagnostica, funcional y administrativa;
# - permite contrastar la base tabular con certificados o legajos;
# - ayuda a identificar perfiles que requieren validacion documental.
#
# ==============================================================================
# 2. PRINCIPIOS METODOLOGICOS
# ==============================================================================
#
# 2.1. PUERTA DE ENTRADA
#
# La discapacidad intelectual constituye la puerta de entrada al universo
# principal. Una persona con alta dependencia motora, sensorial o respiratoria,
# pero sin indicios de discapacidad intelectual, no integra automaticamente
# la poblacion objetivo principal de esta investigacion.
#
# 2.2. PRIORIZACION POSTERIOR
#
# Los indicadores de dependencia, asistencia humana, supervision, movilidad,
# alimentacion, comunicacion, dispositivos y complejidad multidominio se aplican
# despues de identificar indicios de discapacidad intelectual.
#
# 2.3. NIVELES DE INFERENCIA
#
# El script diferencia:
#
# a) Evidencia directa de discapacidad intelectual:
#    diagnosticos F70-F79, tipo de deficiencia intelectual y codigos
#    especificamente asociados con discapacidad intelectual grave.
#
# b) Evidencia asociada:
#    sindromes geneticos frecuentemente asociados con discapacidad intelectual,
#    que requieren corroboracion mediante otras variables o documentos.
#
# c) Aproximaciones funcionales:
#    diagnosticos o registros relacionados con autocuidado, movilidad,
#    alimentacion, comunicacion, supervision o apoyo vital.
#
# d) Proxies administrativos (revisar esto):
#    ley de acompanante, vivienda colectiva, equipamiento, deficiencia multiple
#    y otros campos administrativos que pueden aproximar necesidades de apoyo.
#
# e) Validacion documental:
#    revision de certificados o legajos para observar intensidad, frecuencia,
#    permanencia y dominios concretos de los apoyos requeridos.
#
# 2.4. UNIDAD DE ANALISIS
#
# La unidad de analisis utilizada por este script es la persona o registro
# individual de la base.
#
#  (ver esto para ver ids, legajos)
# La variable "id_analisis" se genera con row_number(). Si la base contiene
# un identificador anonimizado estable de persona, conviene reemplazar
# "id_analisis" por ese identificador.
#
# 2.5. CARACTER EXPLORATORIO
#
# Los pesos y puntos de corte son operativos, exploratorios y perfectibles.
# Deben revisarse mediante:
#
# - analisis de distribucion;
# - revision de casos reales;
# - consulta con especialistas;
# - contraste con evidencia documental;
# - analisis de falsos positivos y falsos negativos.
#
# ==============================================================================


{library(httr)
library(jsonlite)
library(tidyverse)
library(stringr)
library(tictoc)
library(googledrive)
library(here)
library(googlesheets4)
library(openxlsx)
library(janitor)
library(readxl)}


# ==============================================================================
# 4. CARPETAS DE TRABAJO
# ==============================================================================

dir.create(
  path = "data",
  showWarnings = FALSE,
  recursive = TRUE
)

dir.create(
  path = "resultados",
  showWarnings = FALSE,
  recursive = TRUE
)


# ==============================================================================
# 5. DESCARGA Y LECTURA DE LA BASE
# ==============================================================================

# Identificador del archivo de Google Drive.
# Se utiliza el ID y no el enlace HTML completo.

#id_archivo_drive <- "1sAfzu82spdX3bNjg7vS0wRQrnoIIuAOh" #es la base que me paso r 
#https://docs.google.com/spreadsheets/d/1sAfzu82spdX3bNjg7vS0wRQrnoIIuAOh/edit?usp=drive_link&ouid=118184938313502858180&rtpof=true&sd=true
archivo_base <- file.path(
  "data",
  "CUD vigentes residentes en CABA anonimizada 1-10-2025.xlsx"
)

# Descargar el archivo.
#
# Si el archivo ya existe y no se desea descargar nuevamente,
# comentar este bloque.

#drive_download(
#  file = as_id(id_archivo_drive),
#  path = archivo_base,
#  overwrite = TRUE
#)

# Leer la base.
#
# show_col_types = FALSE evita imprimir todos los tipos de columna.
# guess_max elevado mejora la inferencia cuando la base es grande.

base <- read.xlsx(archivo_base)

# Normalizar nombres de variables.

base <-
  base |>
  clean_names()

# Crear identificador interno de analisis.
    indicio_alto_apoyo =
      ind_apoyo_humano_directo == 1 |
      peso_maximo_apoyo_cie >= 4 |
      puntaje_administrativo >= 5,

    indicio_multidominio =
      cantidad_dominios_integrados >= 2,

    # -------------------------------------------------------------------------
    # ESTRATOS DE PRIORIDAD PARA LA SEGUNDA ETAPA
    # -------------------------------------------------------------------------
    #
    # A1:
    # Evidencia directa de DI y apoyo humano directo.
    #
    # A2:
    # Evidencia directa de DI y un indicador de apoyo de peso 4.
    #
    # A3:
    # Evidencia directa de DI y afectacion de al menos dos dominios.
    #
    # B1:
    # Evidencia asociada fuerte de DI y apoyo humano directo.
    #
    # B2:
    # Evidencia asociada fuerte de DI y complejidad multidominio.
    #
    # C1:
    # Evidencia directa de DI sin indicadores altos en la base tabular.
    # Es un estrato necesario para detectar posibles falsos negativos.
    #
    # C2:
    # Evidencia asociada fuerte sin indicadores altos.
    #
    # D:
    # Condicion asociada con DI no corroborada en la base.
    # Se reserva como estrato exploratorio.
    #
    # FUERA:
    # Sin indicios suficientes de DI. Puede presentar necesidades importantes
    # de apoyo, pero no integra la poblacion objetivo principal de este estudio.

    prioridad_segunda_etapa = case_when(

      nivel_evidencia_di == "1_DIRECTA" &
        ind_apoyo_humano_directo == 1 ~
        "A1_DI_DIRECTA_APOYO_HUMANO",

      nivel_evidencia_di == "1_DIRECTA" &
        peso_maximo_apoyo_cie >= 4 ~
        "A2_DI_DIRECTA_INDICIO_MUY_ALTO",

      nivel_evidencia_di == "1_DIRECTA" &
        cantidad_dominios_integrados >= 2 ~
        "A3_DI_DIRECTA_MULTIDOMINIO",

      nivel_evidencia_di == "2_FUERTE_ASOCIADA" &
        ind_apoyo_humano_directo == 1 ~
        "B1_DI_ASOCIADA_APOYO_HUMANO",

      nivel_evidencia_di == "2_FUERTE_ASOCIADA" &
        cantidad_dominios_integrados >= 2 ~
        "B2_DI_ASOCIADA_MULTIDOMINIO",

      nivel_evidencia_di == "1_DIRECTA" ~
        "C1_DI_DIRECTA_SIN_INDICIOS_ALTOS",

      nivel_evidencia_di == "2_FUERTE_ASOCIADA" ~
        "C2_DI_ASOCIADA_SIN_INDICIOS_ALTOS",

      nivel_evidencia_di == "3_ASOCIADA_NO_CONFIRMADA" ~
        "D_DI_ASOCIADA_NO_CONFIRMADA",

      TRUE ~
        "FUERA_UNIVERSO_PRINCIPAL"
    ),

    # Orden numerico para ordenar tablas.

    orden_prioridad = case_when(
      prioridad_segunda_etapa ==
        "A1_DI_DIRECTA_APOYO_HUMANO" ~ 1,

      prioridad_segunda_etapa ==
        "A2_DI_DIRECTA_INDICIO_MUY_ALTO" ~ 2,

      prioridad_segunda_etapa ==
        "A3_DI_DIRECTA_MULTIDOMINIO" ~ 3,

      prioridad_segunda_etapa ==
        "B1_DI_ASOCIADA_APOYO_HUMANO" ~ 4,

      prioridad_segunda_etapa ==
        "B2_DI_ASOCIADA_MULTIDOMINIO" ~ 5,

      prioridad_segunda_etapa ==
        "C1_DI_DIRECTA_SIN_INDICIOS_ALTOS" ~ 6,

      prioridad_segunda_etapa ==
        "C2_DI_ASOCIADA_SIN_INDICIOS_ALTOS" ~ 7,

      prioridad_segunda_etapa ==
        "D_DI_ASOCIADA_NO_CONFIRMADA" ~ 8,

      TRUE ~ 9
    )
  )


# ==============================================================================
# 26. UNIVERSOS ANALITICOS
# ==============================================================================

# Universo principal:
#
# Incluye evidencia directa y evidencia asociada fuerte de DI.

poblacion_di_principal <- priorizacion |>
  filter(
    nivel_evidencia_di %in% c(
      "1_DIRECTA",
      "2_FUERTE_ASOCIADA"
    )
  )

# Universo ampliado:
#
# Agrega condiciones asociadas no confirmadas.
# Se recomienda utilizarlo para analisis de sensibilidad y para seleccionar
# algunos casos exploratorios.

poblacion_di_ampliada <- priorizacion |>
  filter(
    nivel_evidencia_di %in% c(
      "1_DIRECTA",
      "2_FUERTE_ASOCIADA",
      "3_ASOCIADA_NO_CONFIRMADA"
    )
  )

# Candidatos prioritarios para revision documental.

candidatos_prioritarios <- priorizacion |>
  filter(
    prioridad_segunda_etapa %in% c(
      "A1_DI_DIRECTA_APOYO_HUMANO",
      "A2_DI_DIRECTA_INDICIO_MUY_ALTO",
      "A3_DI_DIRECTA_MULTIDOMINIO",
      "B1_DI_ASOCIADA_APOYO_HUMANO",
      "B2_DI_ASOCIADA_MULTIDOMINIO"
    )
  ) |>
  arrange(
    orden_prioridad,
    desc(puntaje_priorizacion),
    desc(peso_maximo_apoyo_cie)
  )

# Casos de contraste:
#
# Personas con evidencia directa o asociada fuerte de DI, pero sin indicadores
# altos de apoyo en la base.
#
# Estos casos son importantes para detectar si el indice deja afuera personas
# con altas necesidades de apoyo no registradas tabularmente.

casos_contraste <- priorizacion |>
  filter(
    prioridad_segunda_etapa %in% c(
      "C1_DI_DIRECTA_SIN_INDICIOS_ALTOS",
      "C2_DI_ASOCIADA_SIN_INDICIOS_ALTOS"
    )
  ) |>
  arrange(
    orden_prioridad,
    desc(puntaje_priorizacion)
  )

# Casos asociados no confirmados:
#
# Pueden seleccionarse algunos registros para comprobar si las variables
# tabulares subregistran la discapacidad intelectual.

casos_asociados_exploratorios <- priorizacion |>
  filter(
    prioridad_segunda_etapa ==
      "D_DI_ASOCIADA_NO_CONFIRMADA"
  ) |>
  arrange(
    desc(puntaje_priorizacion)
  )


# ==============================================================================
# 27. TABLAS DE RESULTADOS
# ==============================================================================

# ------------------------------------------------------------------------------
# 27.1. Distribucion por nivel de evidencia de DI
# ------------------------------------------------------------------------------

tabla_nivel_evidencia_di <- priorizacion |>
  count(
    nivel_evidencia_di,
    name = "cantidad"
  ) |>
  mutate(
    porcentaje = round(
      100 * cantidad / sum(cantidad),
      2
    )
  ) |>
  arrange(
    nivel_evidencia_di
  )

cat("\n")
cat("============================================================\n")
cat("NIVEL DE EVIDENCIA DE DISCAPACIDAD INTELECTUAL\n")
cat("============================================================\n")

print(
  tabla_nivel_evidencia_di,
  n = Inf
)


# ------------------------------------------------------------------------------
# 27.2. Distribucion de prioridades
# ------------------------------------------------------------------------------

tabla_prioridades <- priorizacion |>
  count(
    orden_prioridad,
    prioridad_segunda_etapa,
    name = "cantidad"
  ) |>
  mutate(
    porcentaje_total = round(
      100 * cantidad / sum(cantidad),
      2
    )
  ) |>
  arrange(
    orden_prioridad
  )

cat("\n")
cat("============================================================\n")
cat("PRIORIDAD PARA LA SEGUNDA ETAPA\n")
cat("============================================================\n")

print(
  tabla_prioridades,
  n = Inf
)


# ------------------------------------------------------------------------------
# 27.3. Prioridades dentro del universo principal de DI
# ------------------------------------------------------------------------------

tabla_prioridades_universo_di <- poblacion_di_principal |>
  count(
    orden_prioridad,
    prioridad_segunda_etapa,
    name = "cantidad"
  ) |>
  mutate(
    porcentaje_universo_di = round(
      100 * cantidad / sum(cantidad),
      2
    )
  ) |>
  arrange(
    orden_prioridad
  )

cat("\n")
cat("============================================================\n")
cat("PRIORIDADES DENTRO DEL UNIVERSO PRINCIPAL DE DI\n")
cat("============================================================\n")

print(
  tabla_prioridades_universo_di,
  n = Inf
)


# ------------------------------------------------------------------------------
# 27.4. Cruce entre evidencia de DI y nivel de apoyo
# ------------------------------------------------------------------------------

tabla_di_apoyos <- priorizacion |>
  mutate(
    nivel_indicios_apoyo = case_when(
      ind_apoyo_humano_directo == 1 ~
        "1_APOYO_HUMANO_DIRECTO",

      peso_maximo_apoyo_cie >= 4 ~
        "2_INDICIO_MUY_ALTO",

      peso_maximo_apoyo_cie >= 3 |
        puntaje_administrativo >= 3 ~
        "3_INDICIO_ALTO",

      cantidad_dominios_integrados >= 2 |
        peso_maximo_apoyo_cie >= 2 ~
        "4_INDICIO_INTERMEDIO",

      TRUE ~
        "5_INDICIO_BAJO_O_NO_REGISTRADO"
    )
  ) |>
  count(
    nivel_evidencia_di,
    nivel_indicios_apoyo,
    name = "cantidad"
  ) |>
  group_by(
    nivel_evidencia_di
  ) |>
  mutate(
    porcentaje_fila = round(
      100 * cantidad / sum(cantidad),
      2
    )
  ) |>
  ungroup() |>
  arrange(
    nivel_evidencia_di,
    nivel_indicios_apoyo
  )

cat("\n")
cat("============================================================\n")
cat("CRUCE ENTRE EVIDENCIA DE DI E INDICIOS DE APOYO\n")
cat("============================================================\n")

print(
  tabla_di_apoyos,
  n = Inf
)


# ------------------------------------------------------------------------------
# 27.5. Codigos de DI identificados
# ------------------------------------------------------------------------------

tabla_codigos_di <- cie_long_di |>
  filter(
    !is.na(nivel_di)
  ) |>
  distinct(
    id_analisis,
    cie10_original,
    codigo_diccionario_di,
    descripcion_di,
    tipo_evidencia_di,
    nivel_di
  ) |>
  count(
    codigo_diccionario_di,
    descripcion_di,
    tipo_evidencia_di,
    nivel_di,
    sort = TRUE,
    name = "personas"
  )

cat("\n")
cat("============================================================\n")
cat("CODIGOS UTILIZADOS COMO EVIDENCIA DE DI\n")
cat("============================================================\n")

print(
  tabla_codigos_di,
  n = Inf
)


# ------------------------------------------------------------------------------
# 27.6. Indicadores de apoyo encontrados
# ------------------------------------------------------------------------------

tabla_codigos_apoyo <- cie_long_apoyos |>
  filter(
    !is.na(peso_apoyo)
  ) |>
  distinct(
    id_analisis,
    codigo_diccionario_apoyo,
    descripcion_apoyo,
    dominio_apoyo,
    peso_apoyo
  ) |>
  count(
    codigo_diccionario_apoyo,
    descripcion_apoyo,
    dominio_apoyo,
    peso_apoyo,
    sort = TRUE,
    name = "personas"
  )

cat("\n")
cat("============================================================\n")
cat("CODIGOS UTILIZADOS COMO INDICIOS DE APOYO\n")
cat("============================================================\n")

print(
  tabla_codigos_apoyo,
  n = Inf
)


# ==============================================================================
# 28. CODIGOS NO CLASIFICADOS
# ==============================================================================

# Un codigo no clasificado no es necesariamente irrelevante.
#
# La ausencia puede significar:
#
# - que no pertenece al objetivo conceptual;
# - que es demasiado inespecifico;
# - que requiere otro diccionario;
# - que puede ser relevante como comorbilidad;
# - que debe revisarse en futuras iteraciones.
#
# La frecuencia no debe utilizarse como unico criterio de inclusion.

no_clasificados_di <- cie_long_di |>
  filter(
    is.na(nivel_di)
  ) |>
  count(
    cie10_original,
    cie10_4,
    cie10_3,
    sort = TRUE,
    name = "cantidad"
  )

cat("\n")
cat("============================================================\n")
cat("40 CODIGOS NO CLASIFICADOS COMO EVIDENCIA DE DI\n")
cat("============================================================\n")

print(
  no_clasificados_di,
  n = 40
)

no_clasificados_apoyo <- cie_long_apoyos |>
  filter(
    is.na(peso_apoyo)
  ) |>
  count(
    cie10_original,
    cie10_4,
    cie10_3,
    sort = TRUE,
    name = "cantidad"
  )

cat("\n")
cat("============================================================\n")
cat("40 CODIGOS NO CLASIFICADOS COMO INDICIOS DE APOYO\n")
cat("============================================================\n")

print(
  no_clasificados_apoyo,
  n = 40
)


# ==============================================================================
# 29. CONTROLES DE CONSISTENCIA
# ==============================================================================

# ------------------------------------------------------------------------------
# 29.1. Ningun caso sin DI debe quedar en las prioridades principales
# ------------------------------------------------------------------------------

control_fuera_universo <- priorizacion |>
  filter(
    nivel_evidencia_di == "4_SIN_INDICIOS_SUFICIENTES",
    prioridad_segunda_etapa != "FUERA_UNIVERSO_PRINCIPAL"
  )

if (nrow(control_fuera_universo) > 0) {

  warning(
    paste(
      "Se encontraron",
      nrow(control_fuera_universo),
      "casos sin evidencia suficiente de DI dentro de prioridades principales."
    )
  )

} else {

  cat("\n")
  cat(
    "CONTROL OK: ningún caso sin indicios suficientes de DI",
    "ingreso en las prioridades principales.\n"
  )
}


# ------------------------------------------------------------------------------
# 29.2. Comprobar duplicacion del identificador
# ------------------------------------------------------------------------------

control_duplicados_id <- priorizacion |>
  count(
    id_analisis
  ) |>
  filter(
    n > 1
  )

if (nrow(control_duplicados_id) > 0) {

  warning(
    "Existen identificadores repetidos en la base final de priorizacion."
  )

} else {

  cat(
    "CONTROL OK: la base final tiene una fila por id_analisis.\n"
  )
}


# ------------------------------------------------------------------------------
# 29.3. Comprobar que todos los registros tienen categoria de prioridad
# ------------------------------------------------------------------------------

control_prioridad_faltante <- priorizacion |>
  filter(
    is.na(prioridad_segunda_etapa)
  )

if (nrow(control_prioridad_faltante) > 0) {

  warning(
    "Existen registros sin categoria de prioridad."
  )

} else {

  cat(
    "CONTROL OK: todos los registros tienen categoria de prioridad.\n"
  )
}


# ------------------------------------------------------------------------------
# 29.4. Comprobar que el universo principal es subconjunto del ampliado
# ------------------------------------------------------------------------------

ids_principal <- poblacion_di_principal$id_analisis
ids_ampliado <- poblacion_di_ampliada$id_analisis

if (all(ids_principal %in% ids_ampliado)) {

  cat(
    "CONTROL OK: el universo principal esta incluido en el universo ampliado.\n"
  )

} else {

  warning(
    "El universo principal no es subconjunto del universo ampliado."
  )
}


# ==============================================================================
# 30. RESUMEN GENERAL
# ==============================================================================

resumen_general <- tibble(
  indicador = c(
    "Registros totales de la base",
    "Universo principal con indicios de DI",
    "Universo ampliado con indicios de DI",
    "Candidatos prioritarios para revision",
    "Casos de contraste",
    "Casos asociados exploratorios"
  ),

  cantidad = c(
    nrow(priorizacion),
    nrow(poblacion_di_principal),
    nrow(poblacion_di_ampliada),
    nrow(candidatos_prioritarios),
    nrow(casos_contraste),
    nrow(casos_asociados_exploratorios)
  )
) |>
  mutate(
    porcentaje_sobre_base = round(
      100 * cantidad / nrow(priorizacion),
      2
    )
  )

cat("\n")
cat("============================================================\n")
cat("RESUMEN GENERAL\n")
cat("============================================================\n")

print(
  resumen_general,
  n = Inf
)


# ==============================================================================
# 31. PROPUESTA DE MUESTREO PARA LA SEGUNDA ETAPA
# ==============================================================================

# No se recomienda revisar solamente los casos con puntaje mas alto.
#
# Una muestra metodologicamente informativa debe contener:
#
# 1. Casos con evidencia directa de DI y apoyo humano directo.
# 2. Casos con evidencia directa de DI e indicadores funcionales fuertes.
# 3. Casos con DI y complejidad multidominio.
# 4. Casos con condiciones asociadas y fuertes indicios de apoyo.
# 5. Casos con DI directa, pero sin indicadores altos en la base.
# 6. Algunos casos asociados no confirmados.
#
# Los estratos C1 y C2 sirven para explorar falsos negativos:
# personas cuyas altas necesidades de apoyo pueden no estar visibles en la
# base tabular.
#
# El estrato D permite estudiar si las condiciones geneticas asociadas presentan
# discapacidad intelectual no registrada en las variables disponibles.
#
# La cantidad por estrato depende de:
#
# - recursos disponibles;
# - accesibilidad de los legajos;
# - calidad de digitalizacion;
# - resguardos institucionales;
# - heterogeneidad interna;
# - cantidad total de casos en cada estrato.
#
# A continuacion se construye un ejemplo reproducible.
#
# Modificar "n_objetivo_por_estrato" segun la capacidad real de revision.

n_objetivo_por_estrato <- 15

set.seed(1234)

muestra_piloto <- priorizacion |>
  filter(
    prioridad_segunda_etapa !=
      "FUERA_UNIVERSO_PRINCIPAL"
  ) |>
  group_by(
    prioridad_segunda_etapa
  ) |>
  slice_sample(n=n_objetivo_por_estrato) |>
  ungroup() |>
  arrange(
    orden_prioridad,
    desc(puntaje_priorizacion)
  )

tabla_muestra_piloto <- muestra_piloto |>
  count(
    orden_prioridad,
    prioridad_segunda_etapa,
    name = "cantidad_seleccionada"
  ) |>
  arrange(
    orden_prioridad
  )

cat("\n")
cat("============================================================\n")
cat("MUESTRA PILOTO PROPUESTA\n")
cat("============================================================\n")

print(
  tabla_muestra_piloto,
  n = Inf
)


# ==============================================================================
# 32. MATRIZ MINIMA PARA LA REVISION DOCUMENTAL
# ==============================================================================

# Esta matriz se genera vacia para registrar la informacion obtenida de los
# certificados o legajos.
#
# No debe contener nombres, DNI, domicilios ni otros identificadores directos.
#
# El id_analisis funciona como identificador interno.
#
# Los campos deben completarse mediante criterios previamente acordados.
#
# ESCALA PROPUESTA PARA INTENSIDAD:
#
# 0 = no consta o no requiere apoyo;
# 1 = apoyo ocasional;
# 2 = apoyo frecuente;
# 3 = apoyo diario extenso;
# 4 = apoyo permanente o supervision continua.
#
# Debe distinguirse entre:
#
# - "no consta";
# - "consta que no necesita";
# - "informacion insuficiente".
#
# No conviene convertir automaticamente la ausencia de informacion en ausencia
# de necesidad.

matriz_revision_documental <- muestra_piloto |>
  transmute(
    id_analisis,
    nivel_evidencia_di_base = nivel_evidencia_di,
    prioridad_base = prioridad_segunda_etapa,
    puntaje_priorizacion_base = puntaje_priorizacion,

    documento_disponible = NA_character_,
    calidad_documental = NA_character_,

    di_mencionada_documentalmente = NA_character_,
    tipo_evidencia_di_documental = NA_character_,

    apoyo_autocuidado = NA_integer_,
    apoyo_alimentacion = NA_integer_,
    apoyo_movilidad = NA_integer_,
    apoyo_comunicacion = NA_integer_,
    apoyo_toma_decisiones = NA_integer_,
    apoyo_vida_domestica = NA_integer_,
    apoyo_participacion_comunitaria = NA_integer_,
    apoyo_regulacion_conductual = NA_integer_,
    apoyo_salud_y_seguridad = NA_integer_,
    supervision_continua = NA_integer_,

    frecuencia_apoyo = NA_character_,
    intensidad_apoyo = NA_integer_,
    permanencia_apoyo = NA_character_,
    apoyo_humano_principal = NA_character_,
    cantidad_personas_apoyo = NA_integer_,

    evidencia_ana_documental = NA_character_,
    criterio_evidencia_ana = NA_character_,
    observaciones_anonimizadas = NA_character_,

    revisor = NA_character_,
    fecha_revision = as.Date(NA)
  )


# ==============================================================================
# 33. EXPORTACION DE RESULTADOS
# ==============================================================================

# ------------------------------------------------------------------------------
# 33.1. Archivos CSV
# ------------------------------------------------------------------------------

write_csv(
  tabla_frecuencias_cie,
  file.path(
    "resultados",
    "01_frecuencias_cie10.csv"
  )
)

write_csv(
  tabla_nivel_evidencia_di,
  file.path(
    "resultados",
    "02_nivel_evidencia_di.csv"
  )
)

write_csv(
  tabla_prioridades,
  file.path(
    "resultados",
    "03_prioridades_segunda_etapa.csv"
  )
)

write_csv(
  tabla_prioridades_universo_di,
  file.path(
    "resultados",
    "04_prioridades_universo_di.csv"
  )
)

write_csv(
  tabla_di_apoyos,
  file.path(
    "resultados",
    "05_cruce_di_apoyos.csv"
  )
)

write_csv(
  tabla_codigos_di,
  file.path(
    "resultados",
    "06_codigos_evidencia_di.csv"
  )
)

write_csv(
  tabla_codigos_apoyo,
  file.path(
    "resultados",
    "07_codigos_indicios_apoyo.csv"
  )
)

write_csv(
  no_clasificados_di,
  file.path(
    "resultados",
    "08_codigos_no_clasificados_di.csv"
  )
)

write_csv(
  no_clasificados_apoyo,
  file.path(
    "resultados",
    "09_codigos_no_clasificados_apoyo.csv"
  )
)

write_csv(
  resumen_general,
  file.path(
    "resultados",
    "10_resumen_general.csv"
  )
)

write_csv(
  candidatos_prioritarios,
  file.path(
    "resultados",
    "11_candidatos_prioritarios.csv"
  )
)

write_csv(
  casos_contraste,
  file.path(
    "resultados",
    "12_casos_contraste.csv"
  )
)

write_csv(
  casos_asociados_exploratorios,
  file.path(
    "resultados",
    "13_casos_asociados_exploratorios.csv"
  )
)

write_csv(
  muestra_piloto,
  file.path(
    "resultados",
    "14_muestra_piloto.csv"
  )
)

write_csv(
  matriz_revision_documental,
  file.path(
    "resultados",
    "15_matriz_revision_documental.csv"
  )
)


# ------------------------------------------------------------------------------
# 33.2. Libro Excel con resultados principales
# ------------------------------------------------------------------------------

resultados_excel <- list(
  resumen_general = resumen_general,
  evidencia_di = tabla_nivel_evidencia_di,
  prioridades = tabla_prioridades,
  prioridades_universo_di = tabla_prioridades_universo_di,
  cruce_di_apoyos = tabla_di_apoyos,
  codigos_di = tabla_codigos_di,
  codigos_apoyo = tabla_codigos_apoyo,
  no_clasificados_di = no_clasificados_di,
  no_clasificados_apoyo = no_clasificados_apoyo,
  muestra_piloto = muestra_piloto,
  matriz_revision = matriz_revision_documental
)

write.xlsx(
  x = resultados_excel,
  file = file.path(
    "resultados",
    "resultados_priorizacion_segunda_etapa.xlsx"
  ),
  overwrite = TRUE
)


# ==============================================================================
# 34. EXPORTACION DE DICCIONARIOS
# ==============================================================================

write_csv(
  diccionario_di,
  file.path(
    "resultados",
    "diccionario_discapacidad_intelectual.csv"
  )
)

write_csv(
  diccionario_apoyos,
  file.path(
    "resultados",
    "diccionario_posibles_apoyos.csv"
  )
)

write_csv(
  diccionario_complementario,
  file.path(
    "resultados",
    "diccionario_dominios_complementarios.csv"
  )
)


# ==============================================================================
# 35. MENSAJE FINAL
# ==============================================================================

cat("\n")
cat("============================================================\n")
cat("PROCESAMIENTO FINALIZADO\n")
cat("============================================================\n")

cat(
  "Los resultados se guardaron en la carpeta 'resultados'.\n"
)

cat(
  "Universo principal con indicios de DI:",
  nrow(poblacion_di_principal),
  "\n"
)

cat(
  "Universo ampliado con indicios de DI:",
  nrow(poblacion_di_ampliada),
  "\n"
)

cat(
  "Candidatos prioritarios para revision documental:",
  nrow(candidatos_prioritarios),
  "\n"
)

cat(
  "Casos de contraste:",
  nrow(casos_contraste),
  "\n"
)

cat(
  "Casos asociados exploratorios:",
  nrow(casos_asociados_exploratorios),
  "\n"
)


# ==============================================================================
# 36. INTERPRETACION METODOLOGICA PARA EL INFORME
# ==============================================================================
#
# La poblacion objetivo de la investigacion esta constituida por personas con
# discapacidad intelectual y altas necesidades de apoyo. Debido a que la base
# administrativa no contiene informacion sistematica y suficiente sobre la
# intensidad, frecuencia, duracion y dominios de los apoyos requeridos, el
# procedimiento desarrollado no pretende identificar de manera definitiva a
# dicha poblacion.
#
# La estrategia se estructura en dos componentes sucesivos. En primer lugar, se
# identifica un universo de registros con evidencia directa o indicios
# consistentes de discapacidad intelectual. Para ello se combinan diagnosticos
# CIE-10 seleccionados, el tipo de deficiencia consignado y la presencia de
# condiciones geneticas o del neurodesarrollo asociadas.
#
# En segundo lugar, dentro de ese universo, se aplican criterios de priorizacion
# vinculados con dependencia funcional, necesidad de asistencia humana,
# supervision, uso de dispositivos, movilidad, alimentacion, comunicacion,
# autocuidado, complejidad multidominio y proxies administrativos.
#
# Los diagnosticos motores, sensoriales, neurologicos o clinicos no permiten por
# si solos el ingreso a la poblacion objetivo. Sin embargo, pueden contribuir a
# la priorizacion cuando coexisten con evidencia de discapacidad intelectual.
#
# La clasificacion resultante constituye un procedimiento de seleccion para la
# segunda etapa de revision documental. No representa una clasificacion clinica,
# una medicion validada de necesidades de apoyo ni una estimacion de prevalencia.
#
# La revision documental debera buscar evidencia directa sobre:
#
# - asistencia en actividades de la vida diaria;
# - apoyo para alimentacion;
# - apoyo para movilidad;
# - apoyo para comunicacion;
# - apoyo para toma de decisiones;
# - supervision para salud y seguridad;
# - frecuencia de los apoyos;
# - intensidad de los apoyos;
# - permanencia de los apoyos;
# - cantidad y tipo de personas que brindan apoyo.
#
# Asimismo, la segunda etapa debe incluir casos con alta prioridad, casos con
# evidencia directa de discapacidad intelectual pero pocos indicadores
# tabulares de apoyo y casos con condiciones asociadas no confirmadas. Esta
# estrategia permite estudiar tanto la capacidad de deteccion del indice como
# sus posibles falsos positivos y falsos negativos.
#
# La hipotesis metodologica central es que las altas necesidades de apoyo no
# pueden inferirse a partir de un unico diagnostico. Su aproximacion requiere
# combinar informacion diagnostica, funcional, administrativa y documental.
#
# ==============================================================================


# ==============================================================================
# 37. LIMITACIONES QUE DEBEN CONSIGNARSE
# ==============================================================================
#
# 1. La base corresponde a registros administrativos de CUD y no a una encuesta
#    representativa de toda la poblacion con discapacidad de CABA.
#
# 2. La ausencia de un codigo o variable no demuestra ausencia de una condicion
#    o necesidad de apoyo.
#
# 3. La cantidad de diagnosticos puede depender de practicas de registro,
#    completitud de los campos y criterios de las juntas evaluadoras.
#
# 4. Los codigos CIE-10 describen condiciones de salud, pero no informan de forma
#    suficiente el funcionamiento cotidiano ni la intensidad de apoyos.
#
# 5. Los sindromes geneticos presentan heterogeneidad interna y no prueban
#    automaticamente discapacidad intelectual o altas necesidades de apoyo en
#    cada persona.
#
# 6. La deficiencia multiple no implica necesariamente discapacidad intelectual.
#    Debe comprobarse que exista un componente intelectual.
#
# 7. La presencia de equipamiento no equivale automaticamente a dependencia
#    personal o apoyo humano intenso.
#
# 8. La ley de acompanante y la vivienda colectiva son proxies administrativos,
#    no medidas directas de intensidad de apoyo.
#
# 9. Los pesos y puntos de corte son decisiones operativas exploratorias.
#
# 10. La validez del procedimiento debe evaluarse mediante la revision
#     documental de casos y, si fuera posible, mediante revision por expertos.
#
# 11. Los resultados no deben interpretarse como prevalencia de discapacidad
#     intelectual con altas necesidades de apoyo en la Ciudad de Buenos Aires.
#
# 12. Toda revision documental debe respetar minimizacion de datos,
#     anonimización, acceso restringido y justificacion institucional.
#
# ==============================================================================



#1. Nueva distribución de puntajes
#Dimensión	Puntaje máximo	Peso
#Diagnóstica y funcional (CIE-10)	6	60 %
#Complejidad multidominio	2	20 %
#Indicadores administrativos	2	20 %
#Total	10	100 %


#buscar bibliografia
