## MapBiomas Download
## Fabio Castro - Llanos  // Un Geógrafo en YouTube
## 13 de septiembre de 2025
# ---------------------------------------------------------------
# Cargar librerías (pacman facilita instalar/cargar en un solo paso)
require(pacman)                                                          # Carga el paquete pacman (si no está instalado, instálalo antes)
pacman::p_load(terra, fs, sf, tidyverse, ggspatial, RColorBrewer, gtools, glue, geodata)
# ^ Instala/carga, en caso necesario, todos los paquetes listados.

g <- gc(reset = TRUE)                                                    # Limpia/compacta memoria (garbage collector) y devuelve info
rm(list = ls())                                                          # Vacía el entorno de objetos en memoria
options(scipen = 999, warn = -1)                                         # Evita notación científica y suprime mensajes de warning
# ---------------------------------------------------------------
# URL base (una por cada año). glue inserta los años en el patrón de texto.

urls <- glue(
  'https://storage.googleapis.com/mapbiomas-public/initiatives/peru/collection_3/LULC/peru_collection3_integration_v1-classification_{1985:2024}.tif'
) |> as.character()                                                      # Convierte el vector glue a character

## Seleccionar algunos años
year <- seq(2004, 2024, 4)                                               # Vector: 2000, 2005, 2010, 2015, 2020
urls <- urls[grep(paste0(year, collapse = '|'), urls, value = FALSE)]    # Filtra las URLs que contienen esos años
basename(urls)                                                           # Muestra solo el nombre de archivo (sin ruta), a modo de chequeo

# Descargar ------------------------------------------------------
map(.x = 1:length(urls), .f = function(i){                               # Recorre cada índice de URL con purrr::map
  
  ## Construir la URL y la ruta de salida
  cat('Descargando: ', basename(urls[i]), '\n')                          # Mensaje en consola con el nombre del archivo
  urle <- urls[i]                                                         # URL específica para el índice i
  dout <- glue('./tif/mapbiomas_per-raw')                                # Carpeta de salida para los .tif
  dir_create(dout)                                                       # Crea la carpeta si no existe (fs::dir_create)
  dnme <- basename(urle)                                                 # Nombre del archivo .tif
  fout <- paste0(dout, '/', dnme)                                        # Ruta completa de salida
  
  ## (Re)crear el directorio por seguridad
  dir_create(dout)                                                       # Idempotente: no falla si ya existe
  
  ## Descargar si no existe
  if(!file.exists(fout)){                                                # Solo descarga si el archivo no está ya en disco
    cat('-> Bajando archivo...\n')
    download.file(url = urle, destfile = fout, mode = 'wb')              # Descarga binaria (wb) para archivos .tif
  } else {
    cat('-> Ya existe. Saltando.\n')                                     # Mensaje si ya estaba descargado
  }
  
  ## Cierre/limpieza por iteración
  rm(urle, dout, dnme, fout)                                             # Libera variables temporales
  gc(reset = TRUE)                                                       # Limpia memoria nuevamente
  cat('Listo!\n')                                                        # Mensaje de fin de iteración
})

# Descarga límites administrativos de PERU (GADM)
col1 <- geodata::gadm(country = 'PER', level = 1, path = './tmpr')       # Nivel 1 (departamentos) en carpeta ./tmpr
col2 <- geodata::gadm(country = 'PER', level = 2, path = './tmpr')       # Nivel 2 (municipios)
col3 <- geodata::gadm(country = 'PER', level = 3, path = './tmpr')       # Nivel 2 (municipios)

## Seleccionar Laberinto
Laberin <- col3[col3$NAME_3 == 'Laberinto', ]                        # Filtra el polígono correspondiente a Cali

## Leer los ráster descargados
fles <- dir_ls('./tif/mapbiomas_per-raw')                                # Lista de archivos .tif en la carpeta
rstr <- rast(fles)                                                       # Crea un SpatRaster multi-capa con terra::rast

## Recortar / enmascarar al límite de Laberin
rstr <- terra::crop(rstr, Laberin)                                          # Recorta el ráster al bounding box de Cali
rstr <- terra::mask(rstr, Laberin)                                          # Enmascara (deja NA fuera del polígono de Cali)

names(rstr) <- glue('landcover_{seq(2004, 2024, 4)}')                    # Nombra las capas por año (2000..2020 cada 5)

## Vista rápida
plot(rstr)                                                               # Dibuja un plot simple de todas las capas

## Guardar el ráster resultante
dir_create('./tif/mapbiomas_Tamb-raw')                                   # Asegura la carpeta de salida
terra::writeRaster(
  x = rstr,
  filename = './tif/mapbiomas_Tamb-raw/landcover_2004-2024.tif',
  overwrite = FALSE                                                      # No sobreescribir si ya existe
)

# Ráster a tabla -----------------------------------------------------------
vles <- terra::as.data.frame(rstr, xy = TRUE)                            # Convierte a data.frame incluyendo columnas x,y
vles <- vles |> gather(var, value, -c(x, y))                             # Pivota de ancho a largo: var = capa (año), value = código
vles <- as_tibble(vles)                                                  # Convierte al tibble (impresión más amigable)
unique(vles$value)                                                       # Inspecciona los códigos de clase presentes

## Leyenda de MapBiomas Perú - Colección 3
## Basado en los códigos presentes en el ráster
## Fuente: https://peru.mapbiomas.org/wp-content/uploads/sites/14/2024/11/Codigo-de-la-Leyenda-Coleccion3_Peru.pdf

library(tibble)
library(dplyr)

library(dplyr)
library(tibble)
library(ggplot2)
library(readr)  # parse_number

## 1) Leyenda completa (Perú, Colección 3)
lgnd_all <- tribble(
  ~value, ~class,                                        ~color,
  1,    "Formación boscosa",                            "#1f8d49",
  3,    "Bosque",                                       "#1f8d49",
  4,    "Bosque seco",                                  "#7dc975",
  5,    "Manglar",                                      "#04381d",
  6,    "Bosque inundable",                             "#026975",
  10,    "Formación natural no boscosa",                 "#d6bc74",
  11,    "Zona pantanosa o pastizal inundable",          "#519799",
  12,    "Pastizal / herbazal",                          "#d6bc74",
  29,    "Afloramiento rocoso",                          "#ffaa5f",
  66,    "Matorral",                                     "#a89358",
  70,    "Loma costera",                                 "#be9e00",
  13,    "Otra formación no boscosa",                    "#d89f5c",
  14,    "Área agropecuaria",                            "#ffefc3",
  15,    "Pasto",                                        "#edde8e",
  18,    "Agricultura",                                  "#e974ed",
  35,    "Palma aceitera",                               "#9065d0",
  40,    "Arroz",                                        "#c71585",
  72,    "Otros cultivos",                               "#910046",
  9,    "Plantación forestal",                          "#7a5900",
  21,    "Mosaico agropecuario",                         "#ffefc3",
  22,    "Área sin vegetación",                          "#d4271e",
  23,    "Playa",                                        "#ffa07a",
  24,    "Infraestructura urbana",                       "#d4271e",
  30,    "Minería",                                      "#9c0027",
  32,    "Salina costera",                               "#fc8114",
  61,    "Salar",                                        "#f5d5d5",
  68,    "Otra área natural sin vegetación",             "#E97A7A",
  25,    "Otra área sin vegetación",                     "#db4d4f",
  26,    "Cuerpo de agua",                               "#2532e4",
  33,    "Río",                                          "#2532e4",  #, lago u océano
  31,    "Acuicultura",                                  "#091077",
  34,    "Glaciar",                                      "#93dfe6",
  27,    "No observado",                                 "#ffffff"
)

## 2) Filtrar la leyenda solo a los códigos presentes en tu ráster
vals_present <- sort(unique(vles$value))  # tu salida: 33 23 25 21 11 6 3 30 24 15
lgnd <- lgnd_all %>%
  semi_join(tibble(value = vals_present), by = "value") %>%
  arrange(value)

## 3) Preparar 'vles' limpio y unir (garantizando columna 'class')
vles_clean <- vles %>%
  select(x, y, var, value) %>%                  # asegura columnas base
  mutate(year = parse_number(var)) %>%          # año numérico desde el nombre de capa
  left_join(lgnd, by = "value", suffix = c("", ".lgnd"))  # añade class y color SIN cambiar nombres

# Verificación rápida (debe existir 'class')
stopifnot("class" %in% names(vles_clean))

## 4) Vector de colores con nombres (clase -> color)
clrs <- setNames(lgnd$color, lgnd$class)

## 5) Graficar
gmap <- ggplot() +
  geom_tile(data = vles_clean, aes(x = x, y = y, fill = class)) +
  scale_fill_manual(values = clrs, drop = FALSE) +
  facet_wrap(~factor(year, levels = sort(unique(vles_clean$year)))) +
  labs(x = NULL, y = NULL, fill = "Cobertura", caption = "Info de MapBiomas \n Desarrollado en R y elaborado por GflorezC") +
  coord_equal() +                                    # para ráster: mantiene la relación de aspecto
  theme_minimal() +
  theme(
    legend.position = "bottom",
    legend.title.position = "top",
    axis.text.y = element_text(angle = 90, hjust = 0.5, size = 6),
    axis.text    = element_text(size = 6),
    legend.title = element_text(face = "bold", hjust = 0.5)
  )


# Exportar el mapa en JPG a carpeta ./png (creándola si no existe)
ggsave(
  plot = gmap,
  filename = './png/mapa_coberturas.jpg',                         # Ruta/salida
  units = 'in', width = 9, height = 7, dpi = 300,                        # Tamaño y resolución para publicación
  create.dir = TRUE                                                      # Crea la carpeta ./png si no existe
)



vles_clean


library(dplyr)
library(ggplot2)
library(scales)
library(tidyr)

# 1) Área por clase y año (en hectáreas)
#    - Filtramos NAs por seguridad
#    - 1 píxel = 30 m x 30 m = 900 m² = 0.09 ha
# Cada píxel representa 30 m x 30 m = 900 m² = 0.09 hectáreas
px_ha <- 0.09

ha_by_year_class <- vles_clean %>%
  filter(!is.na(class), !is.na(year)) %>%          # elimina valores vacíos
  group_by(year, class, color) %>%                 # agrupa por año, clase y color
  summarise(pixels = n(), .groups = "drop") %>%    # cuenta píxeles
  mutate(ha = pixels * px_ha)                      # convierte a hectáreas

# Asegurar que todas las combinaciones año–clase existan (rellenar con 0 ha si falta)
ha_by_year_class <- ha_by_year_class %>%
  complete(year, class, fill = list(pixels = 0, ha = 0)) %>%
  group_by(year, class) %>%
  mutate(color = first(na.omit(color))) %>%        # rellena color si falta
  ungroup()



# ===============================================================
# COBERTURA MAPBIOMAS (píxel 30×30 m)
# Gráfico de barras con eje en hectáreas y etiquetas en km² centradas
# ===============================================================

# --- Librerías necesarias ---
library(dplyr)
library(ggplot2)
library(scales)
library(forcats)
library(ggbreak)

# --------- Ordenar los datos ----------
ha_plot <- ha_by_year_class %>%
  arrange(year, desc(ha)) %>%
  mutate(
    year  = factor(year, levels = sort(unique(year))),   # orden cronológico
    class = fct_reorder(class, ha, .desc = TRUE)         # ordenar clases por área
  )

# --------- Definir el “gap” o corte visual en el eje Y ----------
#gap <- c(other_max * 1.05, bosque_min * 0.95)
gap <- c(70000, 180000)

# --------- Etiquetas en km² (1 km² = 100 ha) ----------
lab_fun_km2 <- function(ha) {
  km2 <- ha / 100
  paste0(format(round(km2, 1), big.mark = ",", nsmall = 1), " km²")
}

# --------- Paleta de colores ----------
clrs <- ha_plot %>% distinct(class, color) %>% deframe()

# --------- Gráfico mejorado ----------
ggrapi = ggplot(ha_plot, aes(x = year, y = ha, fill = class)) +
  geom_col(
    position = position_dodge2(width = 0.8, preserve = "single"),
    width = 0.8, colour = "grey15", linewidth = 0.2
  ) +
  
  # Etiquetas centradas y encima de cada barra en km² (sin filtro por tamaño)
  geom_text(
    aes(label = lab_fun_km2(ha)),
    position = position_dodge2(width = 0.8, preserve = "single"),
    vjust = 0.5,              # ligeramente encima
    hjust = -0.1,               # centrado horizontalmente
    size = 2.1,
    colour = "black",
    #fontface = "bold",
    angle = 90
  ) +
  
  # Escala de colores según clase
  scale_fill_manual(values = clrs, drop = FALSE) +
  
  # Escala del eje Y (en hectáreas)
  scale_y_continuous(
    labels = label_number(big.mark = ","),
    expand = expansion(mult = c(0, 0.05)),
    sec.axis = dup_axis(name = NULL, labels = label_number(big.mark = ","))
  ) +
  
  # Corte visual entre coberturas grandes y pequeñas
  scale_y_break(gap, space = 0.03) +
  
  # Títulos y etiquetas
  labs(
    x = "Año",
    y = "Área (hectáreas)",
    fill = "Cobertura",
    title = "Cobertura por clase y año",
    caption = "Generado en R con ggplot2\n Desarrollado en R y elaborado por GflorezC"
  ) +
  
  # Tema visual
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "bottom",
    legend.title.position = "top",
    legend.text = element_text(size = 8),
    axis.text.x = element_text(size = 9),
    plot.title  = element_text(face = "bold", hjust = 0.5),
    legend.box = "vertical"
  ) +
  guides(fill = guide_legend(nrow = 2))+
  ylim(0, 260000)

ggrapi 

ggsave(
  plot = ggrapi,
  filename = './png/grafi_coberturas.jpg',                         # Ruta/salida
  units = 'in', width = 9, height = 7, dpi = 500,                        # Tamaño y resolución para publicación
  create.dir = TRUE                                                      # Crea la carpeta ./png si no existe
)

