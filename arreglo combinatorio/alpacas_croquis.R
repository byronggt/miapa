# Dr. Byron González
# http://byrong.cc

# Croquis de campo: experimento factorial 2 x 2 x 3 en arreglo combinatorio,
# diseño completamente al azar (dieta de alpacas)

if(!require(agricolae)) install.packages("agricolae")
if(!require(desplot)) install.packages("desplot")

library(agricolae)
library(desplot)

crear_croquis_combinatorio <- function(raza, ambiente, alimentacion, n_rep,
                                       n_columnas = 9, semilla = 123,
                                       nombre_archivo = "croquis_alpacas.png") {

  # 1. Aleatorizar las combinaciones de los tres factores sobre las unidades
  dis <- design.ab(trt = c(length(raza), length(ambiente), length(alimentacion)),
                   r = n_rep, design = "crd", serie = 2, seed = semilla)
  df <- dis$book

  # 2. Sustituir los códigos de agricolae por los nombres de los niveles
  df$raza <- factor(df$A, levels = seq_along(raza), labels = raza)
  df$ambiente <- factor(df$B, levels = seq_along(ambiente), labels = ambiente)
  df$alimentacion <- factor(df$C, levels = seq_along(alimentacion), labels = alimentacion)
  df <- df[, c("plots", "r", "raza", "ambiente", "alimentacion")]
  names(df)[1:2] <- c("unidad", "repeticion")

  # 3. Ubicar las unidades experimentales en una cuadrícula (sin bloques)
  posicion <- seq_len(nrow(df)) - 1
  df$col <- posicion %% n_columnas + 1
  df$row <- posicion %/% n_columnas + 1
  df$etiqueta <- paste(df$unidad, df$raza, df$ambiente, df$alimentacion, sep = "\n")
  df$borde <- factor(df$unidad)

  # 4. Crear la figura: el color identifica la alimentación
  colores <- hcl.colors(length(alimentacion), "Pastel 1")
  p <- desplot(df, alimentacion ~ col + row,
               flip = TRUE,                          # la primera unidad queda arriba
               out1 = borde,                         # un borde por unidad experimental
               out1.gpar = list(col = "black", lwd = 1.5),
               col.regions = colores,
               text = etiqueta,
               shorten = "no",
               cex = 0.8,
               main = "Croquis de campo: factorial en arreglo combinatorio (dieta de alpacas)",
               xlab = "", ylab = "",
               show.key = FALSE)

  # sub y key se agregan con update(): en desplot(), "sub" se confunde con "subset"
  p <- update(p,
              sub = paste0("Diseño completamente al azar | ", length(raza), " x ",
                           length(ambiente), " x ", length(alimentacion),
                           " | ", n_rep, " repeticiones | ", nrow(df),
                           " unidades experimentales | semilla: ", semilla),
              key = list(space = "top", columns = length(alimentacion),
                         title = "Alimentación", cex.title = 1,
                         rectangles = list(col = colores),
                         text = list(alimentacion)))

  print(p)  # vista previa en el panel de gráficos

  # 5. Guardar el archivo en alta resolución
  png(nombre_archivo, width = 13, height = 10, units = "in", res = 300)
  print(p)
  dev.off()

  message("¡Archivo generado! Revisa: ", nombre_archivo)
  df$etiqueta <- df$borde <- NULL
  return(df)
}

# Detalles del experimento (mismos niveles que peso_alpacas.xlsx)
raza_niveles <- c("Suri", "Huacaya")
ambiente_niveles <- c("Libre", "Cobertizo")
alimentacion_niveles <- c("Pasto natural", "Concentrado proteico", "Maíz molido más leche")

# Llamada a la función
libro_campo <- crear_croquis_combinatorio(
  raza = raza_niveles,
  ambiente = ambiente_niveles,
  alimentacion = alimentacion_niveles,
  n_rep = 6
)

# Ver las primeras filas del libro de campo
head(libro_campo)

# Verificar que cada combinación tenga el mismo número de repeticiones
with(libro_campo, table(raza, ambiente, alimentacion))

# Exportar el libro de campo (se abre en Excel)
write.csv(libro_campo, "libro_campo_alpacas.csv", row.names = FALSE, fileEncoding = "latin1")
