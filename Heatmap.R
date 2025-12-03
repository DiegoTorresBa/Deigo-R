# Instala los paquetes solo una vez si no los tienes
# install.packages(c("readxl", "dplyr", "stringr", "corrplot"))

library(readxl)
library(dplyr)
library(stringr)
library(corrplot)

# 1. Seleccionar el archivo desde una ventana
ruta_archivo <- file.choose()   # Seleccionar el archivo, ejemplo -> HEATMAP.xlsx

# 2. Leer la hoja (Seleccionar la hoja de la que se quiere realizar el Heatmap)
df <- read_excel(ruta_archivo, sheet = "Hoja1")

# 3. Quedarnos solo con las variables de periodos, ejemplo:
vars_periodos <- names(df)[str_detect(
  names(df),
  "^(EPD|Didáctica|Evaluación|Actitudes|Validación|Promedio)"
)]

num_df <- df %>%
  select(all_of(vars_periodos)) %>%
  select(where(is.numeric))

# 4. Matriz de correlación
corr_mat <- cor(num_df, use = "pairwise.complete.obs")

# 5. Abrir una ventana de gráfico grande según el sistema operativo
sys <- Sys.info()[["sysname"]]

if (sys == "Windows") {
  windows(width = 16, height = 9)   # tamaño aprox. 16:9
} else if (sys == "Darwin") {       # macOS
  quartz(width = 16, height = 9)
} else {                            # Linux
  x11(width = 16, height = 9)
}

# 6. Dibujar el heatmap de correlaciones con números
corrplot(
  corr_mat,
  method       = "color",                               # bloques de color
  type         = "full",
  col          = colorRampPalette(c("#2166ac","white","#b2182b"))(200),
  addCoef.col  = "black",                              # números en negro
  number.cex   = 0.6,                                  # tamaño de los números
  tl.cex       = 0.7,                                  # tamaño etiquetas ejes
  tl.col       = "black",
  tl.srt       = 45,                                   # rotación de etiquetas x
  mar          = c(1, 1, 3, 1),                        # márgenes
  title        = "Matriz de Correlación entre Periodos"
)


