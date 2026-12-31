 Dr. Byron González
# http://byrong.cc

# Croquis de campo: experimento de soya en parcelas divididas (bloques al azar)
# Parcela principal: distancia entre surcos (esurcos)
# Subparcela: distancia entre semillas (dsem)

if(!require(readxl)) install.packages("readxl")
if(!require(agricolae)) install.packages("agricolae")
if(!require(desplot)) install.packages("desplot")

crear_croquis_split <- function(factor_principal, factor_secundario, n_bloques,
                                semilla = 123,
                                nombre_archivo = "croquis_soya.png") {

  # 1. Aleatorización del diseño
  dis_split <- design.split(factor_principal, factor_secundario, r = n_bloques,
                            serie = 2, seed = semilla)
  df <- dis_split$book
  names(df)[4:5] <- c("esurcos", "dsem")
  df$esurcos <- factor(df$esurcos, levels = factor_principal)
  df$dsem <- factor(df$dsem, levels = factor_secundario)

  # 2. Posición en el campo: cada fila es un bloque
  df$row <- as.numeric(as.character(df$block))
  df$col <- ave(df$row, df$row, FUN = seq_along)

  # Etiqueta de cada subparcela: distancia entre surcos - distancia entre semillas
  df$etiqueta <- paste0(df$esurcos, "-", df$dsem)

  # 3. Croquis
  colores <- hcl.colors(length(factor_secundario), "Pastel 1")
  # Los bordes de bloque van en out2 para que se dibujen encima de los de parcela
  p <- desplot(df, dsem ~ col + row,
               flip = TRUE,                         # Bloque 1 en la parte superior
               out1 = plots,                        # Borde de las parcelas principales
               out1.gpar = list(col = "gray40", lwd = 2),
               out2 = block,                        # Borde de los bloques
               out2.gpar = list(col = "black", lwd = 5),
               text = etiqueta,
               shorten = "none",
               cex = 0.8,
               col.regions = colores,
               ticks = TRUE,
               main = paste("Croquis de campo: soya en parcelas divididas",
                            "\nEtiqueta: esurcos-dsem | Color: dsem | Semilla:", semilla),
               xlab = "Subparcela dentro del bloque",
               ylab = "Bloque",
               show.key = FALSE)
  # Leyenda propia: solo los niveles de dsem
  p <- update(p, key = list(space = "bottom", columns = length(factor_secundario),
                            title = "dsem (subparcela)", cex.title = 1,
                            rectangles = list(col = colores),
                            text = list(as.character(factor_secundario))))
  print(p)

  # 4. Guardar el archivo en alta resolución
  png(nombre_archivo, width = 14, height = 8, units = "in", res = 300)
  print(p)
  dev.off()

  message(paste("¡Archivo generado! Revisa:", nombre_archivo))
  return(df)
}

# Detalles del experimento (niveles tomados de la tabla de datos)
pdsoya <- read_excel("soya_pardiv.xlsx")

libro_campo <- crear_croquis_split(
  factor_principal = sort(unique(pdsoya$esurcos)),
  factor_secundario = sort(unique(pdsoya$dsem)),
  n_bloques = length(unique(pdsoya$bloque))
)

# Ver las primeras filas del libro de campo
head(libro_campo)

# Exportar el libro de campo
write.csv(libro_campo, "libro_campo_soya.csv", row.names = FALSE)