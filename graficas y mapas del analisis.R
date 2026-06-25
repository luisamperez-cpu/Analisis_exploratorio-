# =============================================================================
# Análisis exploratorio - Gráficas y tablas
# =============================================================================
library(dplyr)
library(readr)
library(ggplot2)
library(scales)
library(maps)
library(lubridate)


datos_completos <- read_csv("jaguar_datos_completos.csv", show_col_types = FALSE) %>%
  mutate(Sex = factor(Sex, levels = c("Female","Male"), labels = c("Hembra","Macho")))

theme_set(theme_minimal(base_size = 13) +
            theme(panel.grid.minor = element_blank(),
                  plot.title = element_text(face = "bold", size = 14)))

paleta <- c("Hembra" = "#D55E00", "Macho" = "#0072B2")

# ---- Tabla 1: resumen general -----------------------------------------------
tabla_general <- datos_completos %>%
  summarise(
    n = n(),
    `Distancia total (km)` = sprintf("%.1f ± %.1f", mean(distancia_total_km), sd(distancia_total_km)),
    `Desplazamiento neto (km)` = sprintf("%.1f ± %.1f", mean(desplazamiento_neto_km, na.rm=TRUE), sd(desplazamiento_neto_km, na.rm=TRUE)),
    `Área MCP (km²)` = sprintf("%.1f ± %.1f", mean(area_mcp_km2, na.rm=TRUE), sd(area_mcp_km2, na.rm=TRUE)),
    `Duración monitoreo (días)` = sprintf("%.1f ± %.1f", mean(duracion_dias), sd(duracion_dias))
  )
print(tabla_general)
write_csv(tabla_general, "tabla1_resumen_general.csv")

# ---- Tabla 2: resumen por sexo -----------------------------------------------
tabla_sexo <- datos_completos %>%
  group_by(Sexo = Sex) %>%
  summarise(
    n = n(),
    `Distancia media (km)` = round(mean(distancia_total_km), 1),
    `DE distancia` = round(sd(distancia_total_km), 1),
    `Área MCP media (km²)` = round(mean(area_mcp_km2, na.rm=TRUE), 1),
    `DE área` = round(sd(area_mcp_km2, na.rm=TRUE), 1),
    `Duración media (días)` = round(mean(duracion_dias), 1)
  )
print(tabla_sexo)
write_csv(tabla_sexo, "tabla2_resumen_sexo.csv")

# ---- Tabla 3: resumen por país ------------------------------------------------
tabla_pais <- datos_completos %>%
  group_by(País = pais) %>%
  summarise(
    n = n(),
    `Distancia media (km)` = round(mean(distancia_total_km), 1),
    `Área MCP media (km²)` = round(mean(area_mcp_km2, na.rm=TRUE), 1)
  ) %>%
  arrange(desc(n))
print(tabla_pais)
write_csv(tabla_pais, "tabla3_resumen_pais.csv")

# ---- Gráfica 1: Boxplot distancia total por sexo ------------------------------
g1 <- ggplot(datos_completos, aes(Sex, distancia_total_km, fill = Sex)) +
  geom_boxplot(width = 0.5, outlier.shape = NA, alpha = 0.85) +
  geom_jitter(width = 0.12, alpha = 0.5, size = 1.8, color = "grey20") +
  scale_fill_manual(values = paleta, guide = "none") +
  scale_y_continuous(labels = comma) +
  labs(title = "Distancia total recorrida según sexo",
       x = NULL, y = "Distancia total (km)")
ggsave("fig1_distancia_por_sexo.png", g1, width = 6, height = 4.5, dpi = 200)

# ---- Gráfica 2: Boxplot área MCP por sexo -------------------------------------
g2 <- ggplot(datos_completos, aes(Sex, area_mcp_km2, fill = Sex)) +
  geom_boxplot(width = 0.5, outlier.shape = NA, alpha = 0.85) +
  geom_jitter(width = 0.12, alpha = 0.5, size = 1.8, color = "grey20") +
  scale_fill_manual(values = paleta, guide = "none") +
  scale_y_continuous(labels = comma) +
  labs(title = "Extensión espacial (área MCP) según sexo",
       x = NULL, y = "Área MCP (km²)")
ggsave("fig2_area_por_sexo.png", g2, width = 6, height = 4.5, dpi = 200)

# ---- Gráfica 3: Boxplot distancia total por país ------------------------------
g3 <- ggplot(datos_completos, aes(reorder(pais, distancia_total_km, median), distancia_total_km)) +
  geom_boxplot(fill = "#56B4E9", alpha = 0.85, outlier.shape = NA) +
  geom_jitter(width = 0.12, alpha = 0.5, size = 1.6, color = "grey20") +
  scale_y_continuous(labels = comma) +
  labs(title = "Distancia total recorrida según país de monitoreo",
       x = NULL, y = "Distancia total (km)") +
  coord_flip()
ggsave("fig3_distancia_por_pais.png", g3, width = 6.5, height = 4.5, dpi = 200)

# ---- Gráfica 4: Relación distancia vs. área (extensión espacial) -------------
g4 <- ggplot(datos_completos, aes(distancia_total_km, area_mcp_km2, color = Sex)) +
  geom_point(size = 2.4, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 0.8, color = "grey30", linetype = "dashed") +
  scale_color_manual(values = paleta, name = "Sexo") +
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = comma) +
  labs(title = "Relación entre distancia recorrida\ny extensión espacial",
       x = "Distancia total (km)", y = "Área MCP (km²)")
ggsave("fig4_distancia_vs_area.png", g4, width = 6.5, height = 4.5, dpi = 200)

# ---- Gráfica 5: Duración del monitoreo (variable de control) -----------------
g5 <- ggplot(datos_completos, aes(duracion_dias)) +
  geom_histogram(bins = 25, fill = "#999999", color = "white") +
  labs(title = "Duración del periodo de monitoreo por individuo",
       x = "Duración (días)", y = "N° de individuos")
ggsave("fig5_duracion_monitoreo.png", g5, width = 6, height = 4.2, dpi = 200)

cat("Listo: tablas y figuras generadas.\n")




# =============================================================================
# Visualización espacial (mapas) de las trayectorias de jaguar
# =============================================================================

# 1. Paquetes -------------------------------------------------------------
# install.packages(c("dplyr","readr","lubridate","ggplot2","sf","maps","scales"))
library(dplyr)
library(readr)
library(lubridate)
library(ggplot2)
library(sf)
library(maps)     
library(scales)

# 2. Cargar datos -----------------------------------------------------------
# Localizaciones GPS crudas (para dibujar las trayectorias punto a punto)
mov <- read_csv("jaguar_movement_data.csv", show_col_types = FALSE) %>%
  rename(
    id       = `individual.local.identifier (ID)`,
    longitud = location.long,
    latitud  = location.lat
  ) %>%
  mutate(timestamp = mdy_hm(timestamp)) %>%
  filter(!is.na(timestamp), !is.na(longitud), !is.na(latitud)) %>%
  arrange(id, timestamp)

# Dataframe ya cruzado (sexo, área MCP, etc.) del script 01
datos_completos <- read_csv("jaguar_datos_completos.csv", show_col_types = FALSE)

mov <- mov %>% left_join(datos_completos %>% select(id, Sex), by = "id")

# 3. Mapa base de los países donde hay jaguares monitoreados ----------------
paises_jaguar <- c("Brazil", "Paraguay", "Argentina", "Mexico", "Costa Rica")
mapa_base     <- map_data("world", region = paises_jaguar) %>%
  rename(country = region)

# 4. Mapa 1: todas las localizaciones GPS, coloreadas por país --------------
mapa1 <- ggplot() +
  geom_polygon(data = mapa_base, aes(long, lat, group = group),
               fill = "grey95", color = "grey70", linewidth = 0.2) +
  geom_point(data = mov, aes(longitud, latitud, color = country),
             size = 0.4, alpha = 0.45) +
  coord_quickmap() +
  labs(title = "Localizaciones GPS de jaguares monitoreados",
       x = NULL, y = NULL, color = "País") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "right")

print(mapa1)
ggsave("mapa1_localizaciones_gps.png", mapa1, width = 8, height = 7, dpi = 150)

# 5. Mapa 2: trayectorias (líneas) de cada individuo, separadas por país ----
# Cada línea conecta los puntos GPS consecutivos de un mismo individuo.
# El color por id solo ayuda a distinguir trayectorias que se cruzan, no
# representa una variable con significado biológico.
mapa2 <- ggplot() +
  geom_polygon(data = mapa_base, aes(long, lat, group = group),
               fill = "grey95", color = "grey70", linewidth = 0.2) +
  geom_path(data = mov, aes(longitud, latitud, group = id, color = factor(id)),
            linewidth = 0.3, alpha = 0.7) +
  facet_wrap(~country, scales = "free") +
  labs(title = "Trayectorias GPS de jaguares por país de monitoreo",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none",
        strip.text = element_text(face = "bold"))

print(mapa2)
ggsave("mapa2_trayectorias_por_pais.png", mapa2, width = 10, height = 7, dpi = 150)

# 6. Mapa 3: ejemplo de un individuo, con su trayectoria y su extensión -----
#    espacial (área MCP) -- conecta visualmente la pregunta de
#    investigación (distancia recorrida + extensión espacial) con un caso
#    concreto. Se elige el individuo con mayor área MCP del dataset.
ejemplo_id <- datos_completos %>%
  filter(area_mcp_km2 == max(area_mcp_km2, na.rm = TRUE)) %>%
  pull(id)

ejemplo <- mov %>% filter(id == ejemplo_id)

pts_sf  <- st_as_sf(ejemplo, coords = c("longitud", "latitud"), crs = 4326)
hull_sf <- st_convex_hull(st_union(pts_sf))

info_ejemplo <- datos_completos %>% filter(id == ejemplo_id)

mapa3 <- ggplot() +
  geom_sf(data = hull_sf, fill = "#0072B2", alpha = 0.15,
          color = "#0072B2", linewidth = 0.6) +
  geom_path(data = ejemplo, aes(longitud, latitud),
            color = "#D55E00", linewidth = 0.4, alpha = 0.8) +
  geom_point(data = ejemplo, aes(longitud, latitud),
             color = "#D55E00", size = 0.8, alpha = 0.6) +
  labs(
    title    = paste("Trayectoria y extensión espacial \u2014 Jaguar ID", ejemplo_id),
    subtitle = sprintf("País: %s | Distancia total: %.0f km | Área MCP: %.0f km²",
                       info_ejemplo$pais, info_ejemplo$distancia_total_km,
                       info_ejemplo$area_mcp_km2),
    x = NULL, y = NULL
  ) +
  coord_sf() +
  theme_minimal(base_size = 12)

print(mapa3)
ggsave("mapa3_ejemplo_individuo.png", mapa3, width = 8, height = 7, dpi = 150)

# 7. Vista rápida en consola --------------------------------------------------
cat("Individuo usado como ejemplo en el mapa 3: ID", ejemplo_id,
    "-", info_ejemplo$pais, "\n")
