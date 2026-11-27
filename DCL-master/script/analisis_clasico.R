
rm(list=ls(all=TRUE))

# Librerías
library(writexl)
library(emmeans)

# Crear carpetas de resultados
for (carpeta in c("graficos", "excel", "pdf", "html")) {
  dir.create(
    file.path(".", "salidas", carpeta),
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# 1. DATOS EXPERIMENTALES

datos <- data.frame(
  cuadrado = factor(rep(c("1", "1", "1", "2", "2", "2"), times = 3)),
  novilla = factor(rep(1:6, times = 3)),
  semana = factor(rep(1:3, each = 6)),
  tratamiento = factor(c(
    "1", "2", "3", "1", "2", "3",
    "2", "3", "1", "3", "1", "2",
    "3", "1", "2", "2", "3", "1"
  ), labels = c("Forraje_Alfalfa", "Maiz_Ensilado",
               "Pastillas_Pasto_Azul")),
  consumo = c(
    2.7, 2.6, 1.9, 3.3, 2.3, 0.1,
    2.1, 0.2, 2.3, 1.7, 2.8, 1.8,
    1.9, 2.1, 2.4, 2.1, 1.7, 2.7
  )
)

# 2. EXTRAER EL CUADRADO 1

datosc1 <- droplevels(datos[datos$cuadrado == "1", ])

# Guardar datos en Excel
write_xlsx(
  datosc1,
  file.path("salidas", "excel", "datos_cuadrado1.xlsx")
)

# 3. ANÁLISIS GRÁFICO

boxplot(
  consumo ~ tratamiento,
  data = datosc1,
  xlab = "Tipos de alimento",
  ylab = "Consumo",
  main = "Consumo por tratamiento - Cuadrado 1"
)

# 4. ANÁLISIS CLÁSICO

# Modelo del diseño en cuadrado latino
modelo <- consumo ~ novilla + semana + tratamiento

m <- lm(modelo, data = datosc1)

# ANOVA
anova_m <- anova(m)
anova_m

# Resumen del modelo
summary(m)

# 5. PRUEBA DE NORMALIDAD

sh <- shapiro.test(residuals(m))
sh

# 6. MEDIAS AJUSTADAS

media <- emmeans(m, ~ tratamiento)
media

# 7. COMPARACIONES MÚLTIPLES DE TUKEY

tukey <- pairs(media, adjust = "tukey")
tukey

# 8. EXPORTAR RESULTADOS A EXCEL

write_xlsx(
  list(
    Datos = datosc1,
    ANOVA = as.data.frame(anova_m),
    Medias = as.data.frame(media),
    Tukey = as.data.frame(tukey)
  ),
  file.path("salidas", "excel", "analisis_clasico_C1.xlsx")
)
jpeg(file.path("salidas", "graficos", "cajas_C1.jpg"),
     width = 1200, height = 900, res = 150)

boxplot(consumo ~ tratamiento,
        data = datosc1,
        xlab = "Tratamientos",
        ylab = "Consumo",
        main = "Consumo por tratamiento - Cuadrado 1")

dev.off()