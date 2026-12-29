library(tidyverse)
library(readxl)
library(janitor)

tanda1 <- readxl::read_xlsx('/home/marcos/Documentos/discapacidad_caba/data/digitalizacion/DGINC-DA-SECLYT-TANDA_1.xlsx',
sheet = 'SECLYT' )

tanda2 <- readxl::read_xlsx('/home/marcos/Documentos/discapacidad_caba/data/digitalizacion/DGINCD-DA-SECLYT-TANDA_2.xlsx',
sheet = 'SECLYT' )

leg <- bind_rows(tanda1,tanda2) |> clean_names()

#Hay sesgo? cual es el orden de carga de los legajos?
leg |> count(estado_cruce_cud)

(leg[,6:36] )


######veo cantidad de apariciones de tipo de deficiencia
codigos_b <- leg |>
  select(origen_funciones_corporales) |>
  separate_rows(
    origen_funciones_corporales,
    sep = "\\s+"
  ) |>
  filter(
    !is.na(origen_funciones_corporales),
    origen_funciones_corporales != ""
  ) |>
  mutate(
    codigo = str_extract(
      origen_funciones_corporales,
      "^[Bb][0-9]+"
    ),
    calificador = str_extract(
      origen_funciones_corporales,
      "(?<=\\.)[0-9]+"
    )
  ) |>
  count(codigo, calificador, sort = TRUE)

print(codigos_b, n = 100)



########identifico discapacidad intelectual 3(grave) o 4 (completa)

leg <- leg |>
  mutate(
    b117_grave = str_detect(
      coalesce(origen_funciones_corporales, ""),
      regex("\\bB117\\.[34]\\b", ignore_case = TRUE)
    )
  )

leg |>
  count(b117_grave)


leg |>
  filter(b117_grave) |>
  count(origen_diagnostico, sort = TRUE) |>
  print(n = 100, width = Inf)


leg |>
  mutate(anio_emision = year(dmy(origen_fecha_emision))) |>
  count(anio_emision, sort = FALSE)

###TODO:

# TODO: Análisis de registros CUD - Discapacidad intelectual y altas necesidades de apoyo

# 1. Recuperar los códigos CIE-10 mediante join con la base correspondiente.
# 2. Identificar registros con diagnósticos de discapacidad intelectual (F70-F79).
# 3. Cruzar diagnósticos CIE-10 con funciones intelectuales CIF (B117).
# 4. Explorar otros códigos CIF asociados al funcionamiento cognitivo y adaptativo.
# 5. Analizar limitaciones en actividades y participación (autocuidado,
#    comunicación, rutinas diarias, toma de decisiones), considerando calificadores.
# 6. Explorar factores ambientales vinculados con apoyos (familia, cuidadores, servicios).
# 7. Analizar variables administrativas: acompañante y orientación prestacional.
# 8. Construir indicadores exploratorios de posibles altas necesidades de apoyo.
# 9. Identificar y caracterizar subgrupos de casos para revisión documental.
# 10. Evaluar consistencia, faltantes y limitaciones de los registros.
#
# IMPORTANTE: Distinguir identificación diagnóstica, limitaciones funcionales
# y necesidades de apoyo. Los indicadores CIF y administrativos son aproximaciones,
# no mediciones directas de la intensidad de los apoyos requeridos.