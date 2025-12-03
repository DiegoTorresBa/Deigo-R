library(svDialogs)
library(wordcloud)
library(RColorBrewer)

# ------------------------------------------------------------
# 1. Ventana emergente para pedir palabras
# ------------------------------------------------------------
respuesta <- dlg_input(
  "Ingresa palabras separadas por espacios o comas.\n(No se repetirán en la nube):",
  default = ""
)$res

if (is.null(respuesta) || respuesta == "") {
  stop("No ingresaste palabras.")
}

# ------------------------------------------------------------
# 2. Procesar palabras (sin repetir)
# ------------------------------------------------------------
# Reemplazar comas por espacios
texto <- gsub(",", " ", respuesta)

# Dividir y limpiar
palabras <- unlist(strsplit(texto, "\\s+"))
palabras <- palabras[palabras != ""]      # quitar vacías
palabras <- unique(palabras)              # quitar duplicadas

# Todas con frecuencia 1 para que NO se repitan visualmente
freq <- rep(1, length(palabras))

# ------------------------------------------------------------
# 3. Abrir una ventana GRANDE para la nube de palabras
# ------------------------------------------------------------
sys <- Sys.info()[["sysname"]]

if (sys == "Windows") {
  windows(width = 14, height = 7)   # Ventana grande horizontal
} else if (sys == "Darwin") {       # macOS
  quartz(width = 14, height = 7)
} else {                            # Linux / Ubuntu
  x11(width = 14, height = 7)
}

par(bg = "white", mar = c(0, 0, 0, 0))  # Sin márgenes

# ------------------------------------------------------------
# 4. Generar la nube de palabras BONITA
# ------------------------------------------------------------
set.seed(123)

# Paleta bonita estilo "infografía"
paleta <- colorRampPalette(
  c("#3288bd", "#66c2a5", "#abdda4",
    "#fee08b", "#f46d43", "#d53e4f")
)(10)

wordcloud(
  words        = palabras,
  freq         = freq,
  scale        = c(6, 1.2),   # tamaño máximo y mínimo
  random.order = FALSE,
  random.color = TRUE,
  rot.per      = 0.15,        # rotación ligera
  colors       = paleta
)

