# Dr. Byron González
# http://byrong.cc

# Croquis de campo del experimento en bloques completos al azar con
# arreglo en parcelas subdivididas (split-split-plot) en maíz
# Parcela grande:  labranza (Lab)
# Parcela mediana: variedad (Var)
# Parcela pequeña: fertilizante (Fer)

if(!require(agricolae)) install.packages("agricolae")
if(!require(desplot)) install.packages("desplot")
if(!require(lattice)) install.packages("lattice")

library(agricolae)
library(desplot)
library(lattice)

crear_croquis_splitsplit <- function(lab, var, fer, n_bloques, semilla = 123,
                                     nombre_archivo = "croquis_parsubdiv_maiz.png") {

  # 1. Aleatorización de parcelas grandes (lab) y medianas (var)
  diseno <- design.split(lab, var, r = n_bloques, design = "rcbd",
                         serie = 2, seed = semilla)
  medianas <- diseno$book

  # 2. Aleatorización de parcelas pequeñas (fer) dentro de cada parcela mediana
  libro <- do.call(rbind, lapply(seq_len(nrow(medianas)), function(i) {
    data.frame(medianas[rep(i, length(fer)), ],
               pos_fer = seq_along(fer),
               fer = sample(fer),
               row.names = NULL)
  }))
  names(libro)[names(libro) == "block"] <- "bloque"

  # 3. Posición en el campo: cada bloque es una franja horizontal
  n_var <- length(var)
  n_fer <- length(fer)
  pos_lab <- ave(as.numeric(as.character(libro$plots)), libro$bloque,
                 FUN = function(x) match(x, sort(unique(x))))
  pos_var <- as.numeric(as.character(libro$splots))

  libro$col <- (pos_lab - 1) * n_var * n_fer + (pos_var - 1) * n_fer + libro$pos_fer
  libro$row <- 1
  libro$lab <- factor(libro$lab, levels = lab)
  libro$var <- factor(libro$var, levels = var)
  libro$fer <- factor(libro$fer, levels = fer)
  libro$bloque <- factor(libro$bloque, labels = paste("Bloque", seq_len(n_bloques)))
  libro$parcela_mediana <- interaction(libro$plots, libro$splots, drop = TRUE)

  # 4. Croquis: color = variedad
  p <- desplot(libro, var ~ col + row | bloque,
               col.regions = c("#A6CEE3", "#B2DF8A", "#FDBF6F"),
               main = "Croquis de campo: parcelas subdivididas en maíz (DBA)",
               xlab = paste("Bordes gruesos: parcelas grandes (labranza) | Bordes delgados:",
                            "parcelas medianas (variedad) | Letras: parcelas pequeñas (fertilizante)"),
               ylab = "",
               ticks = FALSE,
               show.key = TRUE,
               layout = c(1, n_bloques),
               between = list(y = 0.8))

  # 5. Bordes y rótulos de los tres niveles de parcela dentro de cada bloque
  dibujar_fondo <- p$panel
  p$panel <- function(...) {
    dibujar_fondo(...)
    d <- libro[libro$bloque == levels(libro$bloque)[packet.number()], ]

    grandes <- aggregate(col ~ lab, data = d, FUN = mean)
    medianas <- aggregate(col ~ parcela_mediana + var, data = d, FUN = mean)
    mitad_grande <- n_var * n_fer / 2
    mitad_mediana <- n_fer / 2

    # Parcelas pequeñas
    panel.segments(d$col - 0.5, 0.5, d$col - 0.5, 0.9, col = "gray50", lty = 3)
    panel.text(d$col, 0.7, d$fer, cex = 0.9)

    # Parcelas medianas
    panel.rect(medianas$col - mitad_mediana, 0.5, medianas$col + mitad_mediana, 1.2,
               col = "transparent", border = "gray30", lwd = 1.5)
    panel.text(medianas$col, 1.03, medianas$var, font = 2)

    # Parcelas grandes
    panel.rect(grandes$col - mitad_grande, 1.2, grandes$col + mitad_grande, 1.5,
               col = "gray90", border = "gray30")
    panel.rect(grandes$col - mitad_grande, 0.5, grandes$col + mitad_grande, 1.5,
               col = "transparent", border = "black", lwd = 4)
    panel.text(grandes$col, 1.35, paste("Labranza", grandes$lab), font = 2, cex = 1.1)
  }

  # 6. Guardar el archivo en alta resolución
  png(nombre_archivo, width = 16, height = 9, units = "in", res = 300)
  print(p)
  dev.off()

  print(p)  # vista previa en el panel de gráficos

  message("Croquis guardado como: ", nombre_archivo)

  libro <- libro[order(libro$bloque, libro$col),
                 c("bloque", "plots", "splots", "pos_fer", "lab", "var", "fer", "col")]
  names(libro) <- c("bloque", "parcela_grande", "parcela_mediana", "parcela_pequena",
                    "lab", "var", "fer", "columna")
  rownames(libro) <- NULL
  libro
}

# Detalles del experimento
labranza_niveles <- c("Cero", "Mínima", "Convencional")
variedad_niveles <- c("v1", "v2", "v3")
fertilizante_niveles <- c("A", "B", "C", "D")

# Llamada a la función
libro_campo <- crear_croquis_splitsplit(
  lab = labranza_niveles,
  var = variedad_niveles,
  fer = fertilizante_niveles,
  n_bloques = 3,
  semilla = 123   # cambiar para obtener otra aleatorización
)

head(libro_campo, 12)

# Exportar el libro de campo
write.csv(libro_campo, "ParSubDiv_libro_campo.csv",
          row.names = FALSE, fileEncoding = "latin1")
