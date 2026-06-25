# Preprocesamiento de datos de movimiento de jaguar (Panthera onca)
# Dryad: doi:10.5061/dryad.2dh0223 (Morato et al. 2018)
#
# Objetivo: 1) Calcular la longitud de la trayectoria (distancia recorrida) y
#              la extensión espacial (área del polígono convexo, MCP) de cada
#              individuo a partir de las localizaciones GPS.
#           2) Cruzar esos resultados con el dataframe de información de los
#              individuos (sexo, edad, peso, etc.) para tener todo en un solo
#              dataframe listo para el análisis exploratorio.

# 1. Paquetes
# install.packages(c("dplyr","readr","lubridate","geosphere","sf","readxl","stringr"))
library(dplyr)
library(readr)
library(lubridate)
library(geosphere)   
library(sf)          
library(readxl)      
library(stringr)

# 2. Cargar datos de movimiento (localizaciones GPS) 
mov <- read_csv("jaguar_movement_data.csv", show_col_types = FALSE)

mov <- mov %>%
  rename(
    id        = `individual.local.identifier (ID)`,
    longitud  = location.long,
    latitud   = location.lat
  ) %>%
  mutate(timestamp = mdy_hm(timestamp)) %>%        # "6/15/10 22:43" -> POSIXct
  filter(!is.na(timestamp), !is.na(longitud), !is.na(latitud)) %>%
  arrange(id, timestamp)

# 3. Calcular distancia entre puntos consecutivos por individuo
# distHaversine() calcula la distancia geodésica (en metros) entre dos
# coordenadas lon/lat, que es lo correcto para datos GPS en grados decimales.
mov <- mov %>%
  group_by(id) %>%
  mutate(
    longitud_prev = lag(longitud),
    latitud_prev  = lag(latitud),
    paso_dist_m   = if_else(
      row_number() == 1,
      0,
      distHaversine(cbind(longitud_prev, latitud_prev), cbind(longitud, latitud))
    )
  ) %>%
  ungroup()

# 4. Resumen de la trayectoria por individuo: distancia recorrida
resumen_trayectoria <- mov %>%
  group_by(id) %>%
  summarise(
    pais                    = first(country),
    estudio                 = first(study.name),
    n_localizaciones        = n(),
    fecha_inicio            = min(timestamp),
    fecha_fin               = max(timestamp),
    duracion_dias           = as.numeric(difftime(fecha_fin, fecha_inicio, units = "days")),
    distancia_total_km      = sum(paso_dist_m, na.rm = TRUE) / 1000,
    desplazamiento_neto_km  = distHaversine(
      c(longitud[1], latitud[1]),
      c(longitud[n()], latitud[n()])
    ) / 1000,
    .groups = "drop"
  )

# 5. Extensión espacial de la trayectoria: área del polígono convexo (MCP) 
# Se necesitan al menos 3 puntos no colineales para construir un polígono.

calcular_area_mcp <- function(df_id) {
  pts  <- st_as_sf(df_id, coords = c("longitud", "latitud"), crs = 4326)
  hull <- st_convex_hull(st_union(pts))
  # st_area() sobre geometría geográfica (lon/lat) usa s2 y devuelve el área
  # geodésica correcta en m2, sin necesidad de reproyectar.
  as.numeric(st_area(hull)) / 1e6   # m2 -> km2
}

area_mcp <- mov %>%
  group_by(id) %>%
  filter(n() >= 3) %>%
  group_modify(~ tibble(area_mcp_km2 = calcular_area_mcp(.x))) %>%
  ungroup()

# 6. Unir distancia recorrida + extensión espacial 
trayectorias_jaguar <- resumen_trayectoria %>%
  left_join(area_mcp, by = "id")

# 7. Cargar datos de información de los individuos

info_individuos <- read_csv("Jaguar_info_real.csv")

# Limpieza: "Estimated Age" y "Weight" llegan como texto porque algunos
# valores usan coma decimal (ej. "3,5" en vez de "3.5"). Además "Collar Type"
# tiene inconsistencias de mayúsculas (ej. "GPS Iridium" vs "GPS IRIDIUM").

info_individuos <- info_individuos %>%
  rename(id = ID) %>%
  mutate(
    Estimated_Age = as.numeric(str_replace(as.character(`Estimated Age`), ",", ".")),
    Weight        = as.numeric(str_replace(as.character(Weight), ",", ".")),
    Collar_Type   = str_replace(str_to_title(`Collar Type`), "^Gps", "GPS"),
    Sex           = factor(Sex)
  ) %>%
  select(id, Sex, Estimated_Age, Weight, Collar_Type)

# 8. Cruce final: trayectorias + datos del individuo 
datos_completos <- trayectorias_jaguar %>%
  left_join(info_individuos, by = "id")

# Verificar que el cruce no dejó individuos sin pareja (NA inesperados)
cat("Individuos en trayectorias sin info de captura:",
    sum(is.na(datos_completos$Sex)), "\n")

# 9. Exportar el dataframe final 
write_csv(datos_completos, "jaguar_datos_completos.csv")

# 10. Vista rápida y exploración relacionada con la pregunta de investigación
glimpse(datos_completos)

# Distancia recorrida y extensión espacial según sexo (variación entre grupos)
datos_completos %>%
  group_by(Sex) %>%
  summarise(
    n = n(),
    distancia_media_km = mean(distancia_total_km, na.rm = TRUE),
    distancia_sd_km    = sd(distancia_total_km, na.rm = TRUE),
    area_media_km2     = mean(area_mcp_km2, na.rm = TRUE),
    area_sd_km2        = sd(area_mcp_km2, na.rm = TRUE)
  )

# Distancia y extensión espacial por país (puede reflejar el contexto de
# disturbio antropogénico de cada estudio)
datos_completos %>%
  group_by(pais) %>%
  summarise(
    n = n(),
    distancia_media_km = mean(distancia_total_km, na.rm = TRUE),
    area_media_km2     = mean(area_mcp_km2, na.rm = TRUE)
  )

