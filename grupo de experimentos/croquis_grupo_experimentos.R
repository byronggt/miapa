# Dr. Byron González
# http://byrong.cc

# Croquis de campo para un grupo de experimentos (multiambiente)
# Evaluación de 14 líneas de frijol Tepary en tres localidades de El Progreso
# Diseño en cada localidad: bloques completos al azar, 4 repeticiones

if(!require(agricolae)) install.packages("agricolae")
if(!require(desplot)) install.packages("desplot")
if(!require(lattice)) install.packages("lattice")
if(!require(readxl)) install.packages("readxl")

library(agricolae)
library(desplot)
library(lattice)
library(readxl)

# 1. Factores del experimento, tomados de "frijol.xlsx"
grupo <- read_excel("frijol.xlsx")

lineas   <- unique(grupo$Lin)             # el No. de tratamiento sigue este orden
n_trat   <- length(lineas)
n_bloque <- length(unique(grupo$Bloq))

localidades <- c("La Estancia", "El Jícaro", "El Rancho")

# Cada experimento tiene su propia aleatorización.
# Una semilla por localidad permite reproducir el mismo croquis.
semillas <- c(101, 202, 303)

# 2. Aleatorización de un DBA por localidad
aleatorizar_localidad <- function(localidad, semilla) {
  No_trat <- seq_len(n_trat)
  libro <- design.rcbd(No_trat, r = n_bloque, serie = 2, seed = semilla)$book
  data.frame(
    Localidad = localidad,
    Bloque    = as.integer(as.character(libro$block)),
    Parcela   = libro$plots,
    No_trat   = as.integer(as.character(libro$No_trat))
  )
}

libro_campo <- do.call(rbind, Map(aleatorizar_localidad, localidades, semillas))
rownames(libro_campo) <- NULL

libro_campo$Localidad <- factor(libro_campo$Localidad, levels = localidades)
libro_campo$Linea     <- lineas[libro_campo$No_trat]

# Posición en el campo: un bloque por fila, con una calle entre bloques
libro_campo$col <- ave(libro_campo$Parcela, libro_campo$Localidad,
                       libro_campo$Bloque, FUN = seq_along)
libro_campo$row <- 2 * libro_campo$Bloque - 1

# Comprobación: cada línea aparece una sola vez por bloque y localidad
stopifnot(with(libro_campo, table(Localidad, Bloque, Linea)) == 1)

# 3. Croquis de campo
# Las calles se agregan como filas sin tratamiento; se codifican con 0 para
# que desplot dibuje el borde entre cada calle y las parcelas vecinas
calles <- expand.grid(Localidad = factor(localidades, levels = localidades),
                      col = seq_len(n_trat),
                      row = 2 * seq_len(n_bloque - 1))
datos_figura <- merge(libro_campo, calles, all = TRUE)
datos_figura$etiqueta <- ifelse(is.na(datos_figura$Parcela), "",
                                paste0("P", datos_figura$Parcela,
                                       "\nT", datos_figura$No_trat,
                                       "\n", datos_figura$Linea))
datos_figura$Bloque[is.na(datos_figura$Bloque)]   <- 0
datos_figura$Parcela[is.na(datos_figura$Parcela)] <- 0
datos_figura$Bloque  <- factor(datos_figura$Bloque)
datos_figura$Parcela <- factor(datos_figura$Parcela)
datos_figura$Linea   <- factor(datos_figura$Linea, levels = lineas)

croquis <- desplot(datos_figura, Linea ~ col + row | Localidad,
                   col.regions = hcl.colors(n_trat, "Set 3"),
                   out1 = Bloque,                        # borde de cada bloque
                   out1.gpar = list(col = "black", lwd = 3),
                   out2 = Parcela,                       # borde de cada parcela
                   out2.gpar = list(col = "gray40", lwd = 1),
                   text = etiqueta,
                   shorten = "no",
                   cex = 0.7,
                   flip = TRUE,                          # Bloque I arriba
                   layout = c(1, length(localidades)),
                   strip.cex = 1.1,
                   main = "Croquis de campo: 14 líneas de frijol Tepary en tres localidades",
                   show.key = FALSE)

# Rótulos de los bloques
croquis <- update(croquis,
                  sub = "P = parcela | T = tratamiento (línea) | Bordes negros = bloques",
                  between = list(y = 1),                 # separación entre localidades
                  scales = list(
                    y = list(draw = TRUE, tck = 0,
                             at = seq(1, 2 * n_bloque - 1, by = 2),
                             labels = paste("Bloque", as.roman(seq_len(n_bloque))))),
                  par.settings = list(layout.heights = list(main = 1.5)))

print(croquis)  # vista previa en el panel de gráficos

# 4. Guardar la figura en alta resolución y el libro de campo
png("croquis_frijol_tepary.png", width = 14, height = 13, units = "in", res = 300)
print(croquis)
dev.off()

write.csv(libro_campo[, c("Localidad", "Bloque", "Parcela", "No_trat", "Linea")],
          "croquis_frijol_tepary.csv", row.names = FALSE, fileEncoding = "UTF-8")

head(libro_campo)
