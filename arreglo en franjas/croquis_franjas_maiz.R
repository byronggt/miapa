# Dr. Byron González
# http://byrong.cc

# Croquis de campo: experimento de maíz en arreglo en franjas (strip plot),
# en bloques completos al azar.
#
# - Franjas horizontales: dosis de nitrógeno (0, 50 y 100 kg N/ha)
# - Franjas verticales:   niveles de riego (bajo y alto)
# - Cada bloque tiene su propia aleatorización de ambos factores.

if(!require(agricolae)) install.packages("agricolae")
if(!require(desplot)) install.packages("desplot")
if(!require(lattice)) install.packages("lattice")

crear_croquis_franjas <- function(factor_horizontal, factor_vertical, n_bloques,
                                  semilla = NULL,
                                  nombre_archivo = "croquis_franjas.png") {
  library(agricolae)
  library(desplot)
  library(lattice)

  # 1. Aleatorización en franjas con agricolae
  if (is.null(semilla)) semilla <- sample.int(9999, 1)
  dis_franjas <- design.strip(factor_horizontal, factor_vertical, r = n_bloques,
                              serie = 2, seed = semilla)
  df <- dis_franjas$book
  names(df) <- c("parcela", "bloque", "Nitrogeno", "Riego")

  df$bloque    <- factor(paste("Bloque", df$bloque),
                         levels = paste("Bloque", seq_len(n_bloques)))
  df$Nitrogeno <- factor(df$Nitrogeno, levels = factor_horizontal)
  df$Riego     <- factor(df$Riego, levels = factor_vertical)

  # 2. Posición de cada parcela: dentro de un bloque, cada nivel de nitrógeno
  #    ocupa toda una fila y cada nivel de riego ocupa toda una columna
  posicion <- function(x) match(x, unique(x))
  df$row <- ave(as.integer(df$Nitrogeno), df$bloque, FUN = posicion)
  df$col <- ave(as.integer(df$Riego), df$bloque, FUN = posicion)

  df$etiqueta <- paste0(df$Nitrogeno, " - ", df$Riego, "\nParcela ", df$parcela)

  # 3. Croquis: un panel por bloque
  colores_nitrogeno <- setNames(
    colorRampPalette(c("#F0F9E8", "#A1D99B"))(length(factor_horizontal)),
    factor_horizontal)
  colores_riego <- setNames(
    rep(c("#A63603", "#08519C", "#54278F", "black"),
        length.out = length(factor_vertical)),
    factor_vertical)

  p <- desplot(df, Nitrogeno ~ col + row | bloque,
               col.regions = colores_nitrogeno,
               col = Riego,
               col.text = colores_riego,
               text = etiqueta,
               shorten = "no",
               cex = 0.9,
               out1 = Nitrogeno,                     # Límites de franjas horizontales
               out1.gpar = list(col = "black", lwd = 2),
               out2 = Riego,                         # Límites de franjas verticales
               out2.gpar = list(col = "#08519C", lwd = 5),
               flip = TRUE,                          # Fila 1 arriba
               show.key = FALSE,
               strip.cex = 1,
               main = "Croquis de campo: maíz en arreglo en franjas")

  # Rótulos propios de cada bloque, ya que el orden de las franjas cambia
  por_bloque <- split(df, df$bloque)
  rotulos <- function(posiciones, factor_trat, prefijo = "") {
    lapply(por_bloque, function(b) {
      paste0(prefijo, b[[factor_trat]][match(sort(unique(b[[posiciones]])), b[[posiciones]])])
    })
  }

  p <- update(p,
    sub = paste("Borde grueso: bloque | Línea azul: franjas de riego |",
                "Líneas negras: franjas de nitrógeno | Semilla:", semilla),
    layout = c(2, ceiling(n_bloques / 2)),
    aspect = 0.7,
    between = list(x = 1, y = 0.5),
    xlab = "Franjas verticales: niveles de riego",
    ylab = "Franjas horizontales: dosis de nitrógeno (kg N/ha)",
    scales = list(
      tck = 0,
      x = list(draw = TRUE, relation = "free",
               at = rep(list(seq_along(factor_vertical)), n_bloques),
               labels = rotulos("col", "Riego", "Riego ")),
      y = list(draw = TRUE, relation = "free",
               at = rep(list(seq_along(factor_horizontal)), n_bloques),
               labels = rotulos("row", "Nitrogeno"))),
    par.settings = list(
      axis.line = list(lwd = 3),                      # Borde de cada bloque
      clip = list(panel = "on"),
      layout.heights = list(strip = 1.4),
      par.sub.text = list(font = 1, cex = 0.9)),
    key = list(
      space = "bottom",
      columns = length(factor_horizontal) + length(factor_vertical),
      points = list(
        pch = c(rep(22, length(factor_horizontal)), rep(19, length(factor_vertical))),
        fill = c(colores_nitrogeno, rep(NA, length(factor_vertical))),
        col = c(rep("gray30", length(factor_horizontal)), colores_riego),
        cex = 1.6),
      text = list(c(paste("Nitrógeno", factor_horizontal),
                    paste("Riego", factor_vertical)))))

  print(p)  # vista previa en el panel de gráficos

  # 4. Guardar el archivo en alta resolución
  png(nombre_archivo, width = 11, height = 8, units = "in", res = 300)
  print(p)
  dev.off()

  message(paste("¡Archivo generado! Revisa:", nombre_archivo, "- semilla:", semilla))

  # 5. Libro de campo ordenado por número de parcela
  libro <- df[order(df$parcela),
              c("parcela", "bloque", "Nitrogeno", "Riego", "row", "col")]
  rownames(libro) <- NULL
  return(libro)
}

# Detalles del experimento
nitrogeno_niveles <- c("N0", "N50", "N100")   # franjas horizontales (kg N/ha)
riego_niveles <- c("Bajo", "Alto")            # franjas verticales

# Llamada a la función
libro_campo <- crear_croquis_franjas(
  factor_horizontal = nitrogeno_niveles,
  factor_vertical = riego_niveles,
  n_bloques = 4,
  semilla = 123,   # fija la aleatorización; use NULL para generar una nueva
  nombre_archivo = "croquis_franjas_maiz.png"
)

# Ver las primeras filas del libro de campo
head(libro_campo)

# Exportar a Excel
write.csv(libro_campo, "Franjas_libro_campo.csv", row.names = FALSE)