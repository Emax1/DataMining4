library(sf)
library(dplyr)
library(ggplot2)
library(patchwork)
library(stringdist)

# --- 1. Geometría ---
gadm    <- st_read("gadm41_PER_3.json", quiet = TRUE)
lima_sf <- gadm %>% filter(NAME_1 %in% c("LimaProvince", "Callao"))

# --- 2. Normalizar ---
limpiar <- function(x) {
  x <- as.character(x)
  x <- toupper(trimws(x))
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- gsub("[^A-Z]", "", x)
  x
}
lima_sf$distrito_key <- limpiar(lima_sf$NAME_3)

# --- 3. Tu data.frame: crear 'distrito' desde rownames ---
distritos$distrito     <- trimws(rownames(distritos))
distritos$distrito_key <- limpiar(distritos$distrito)

# --- 4. Correcciones ---
correcciones <- c(
  "AGUSTINO"          = "ELAGUSTINO",
  "SURCO"             = "SANTIAGODESURCO",
  "LURIGANCHOCHOSICA" = "LURIGANCHO"
)
idx <- match(distritos$distrito_key, names(correcciones))
distritos$distrito_key[!is.na(idx)] <- correcciones[idx[!is.na(idx)]]

# --- 5. Matching difuso ---
faltan <- setdiff(distritos$distrito_key, lima_sf$distrito_key)
for (d in faltan) {
  i <- amatch(d, lima_sf$distrito_key, maxDist = 6)
  if (!is.na(i)) distritos$distrito_key[distritos$distrito_key == d] <- lima_sf$distrito_key[i]
}

# --- 6. JOIN ---
mapa_data <- lima_sf %>% inner_join(distritos, by = "distrito_key")
nrow(mapa_data)

# --- 7. Mapas de calor ---
vars <- c("ocu_vivi","pobpjov","sinelect","sinagua","pea1619","pocprin","peam15")
etiquetas <- c(
  ocu_vivi = "Hogares por vivienda",
  pobpjov  = "% Pueblos jóvenes",
  sinelect = "% Sin electricidad",
  sinagua  = "% Sin agua",
  pea1619  = "PEA 16-19 años",
  pocprin  = "% Población ocupada principal",
  peam15   = "PEA menores de 15"
)

hacer_mapa <- function(var) {
  ggplot(mapa_data) +
    geom_sf(aes(fill = .data[[var]]), color = "white", linewidth = 0.25) +
    scale_fill_viridis_c(option = "inferno", name = NULL, na.value = "grey85") +
    labs(title = etiquetas[[var]]) +
    theme_void(base_size = 10) +
    theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 11),
          legend.position = "right",
          legend.key.height = unit(1.2, "cm"),
          legend.key.width  = unit(0.35, "cm"),
          legend.text = element_text(size = 7))
}

figura <- wrap_plots(lapply(vars, hacer_mapa), ncol = 3) +
  plot_annotation(
    title    = "Distribución espacial de indicadores por distrito — Lima + Callao",
    subtitle = "Fuente: distritos.sav + GADM 4.1 nivel 3",
    theme    = theme(plot.title    = element_text(face = "bold", size = 15, hjust = 0.5),
                     plot.subtitle = element_text(size = 10, hjust = 0.5, color = "grey40"))
  )

print(figura)
ggsave("mapas_calor_lima.png", figura, width = 14, height = 12, dpi = 300, bg = "white")

