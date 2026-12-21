library(sf)
library(tidyverse)

df <- st_read('app_puntos_domicilios/data/andis_marzo_usig.gpkg')

names(df)
df |> st_drop_geometry() |> 
  count(tipo_de_deficiencia_simple_multiple)


df <- df |> 
  #st_drop_geometry() |> 
  select(comuna,
  vivienda_particular_o_colectiva,
  tipo_de_deficiencia_simple_multiple)

st_crs(df)


st_write(df, 'data/domicilios_cud.gpkg')
