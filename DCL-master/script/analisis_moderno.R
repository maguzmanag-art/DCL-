rm(list=ls(all=TRUE))

# Librerías
library(MCMCglmm)
library(coda)
library(writexl)

# 1. Datos experimentales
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

# 2. Extraer cuadrado 1
datosc1 <- droplevels(datos[datos$cuadrado == "1", ])
  

# 3. ANÁLISIS MODERNO

library(MCMCglmm)
library(coda)
library(writexl)

# Cargar las funciones de gráficas y estadística descriptiva
source(file.path("DCL-master", "code", "funciones.R"))

# Estadística descriptiva
descriptiva <- aggregate(consumo ~ tratamiento,
                         data = datosc1,
                         resumen)

descriptiva <- data.frame(
  tratamiento = descriptiva$tratamiento,
  descriptiva$consumo
)

# Modelo bayesiano
set.seed(458796)

prior1 <- list(
  R = list(V = 1, nu = 0.002),
  G = list(
    G1 = list(V = 1, nu = 0.002),
    G2 = list(V = 1, nu = 0.002)
  )
)

m <- MCMCglmm(
  consumo ~ tratamiento,
  random = ~ novilla + semana,
  rcov = ~ units,
  prior = prior1,
  data = datosc1,
  nitt = 1e6L,
  burnin = 10000L,
  thin = 100L,
  verbose = FALSE
)

# 4. RESUMEN BAYESIANO

tmp <- m[["X"]] %*% t(m[["Sol"]])

grupo <- datosc1[["tratamiento"]]
indices <- split(seq_len(nrow(tmp)), grupo)

MCMC_trt <- lapply(indices, function(i) {
  colMeans(tmp[i, , drop = FALSE])
})

resumenMCMC <- lapply(MCMC_trt, function(x) {
  c(mean(x), HPDinterval(as.mcmc(x), prob = 0.90))
})

resumenMCMC <- do.call(rbind, resumenMCMC)

colnames(resumenMCMC) <- c(
  "Est Bayes", "lower.HPD", "upper.HPD"
)

# Probabilidad de ser el mejor y el peor tratamiento
MatrixMCMC <- as.matrix(do.call(cbind, MCMC_trt))

rank_MatrixMCMC <- apply(MatrixMCMC, 1L, rank)

pbest <- rowSums(
  rank_MatrixMCMC == nlevels(grupo)
) / ncol(rank_MatrixMCMC)

pworst <- rowSums(
  rank_MatrixMCMC == 1
) / ncol(rank_MatrixMCMC)

complementos <- data.frame(
  tratamiento = rownames(resumenMCMC),
  resumenMCMC,
  pbest = round(pbest, 4),
  pworst = round(pworst, 4)
)

# 5. GRÁFICA DEL ANÁLISIS MODERNO

analisis_post_modelo <- merge(
  descriptiva,
  complementos,
  by = "tratamiento",
  all.x = TRUE
)

analisis_post_modelo[["E Bayes"]] <-
  analisis_post_modelo[["Est.Bayes"]]
graficos_personalizado(
  data_g = analisis_post_modelo,
  formula_g = tratamiento ~ `E Bayes` + Mediana +
    lower.HPD + upper.HPD,
  datos = datosc1,
  formula_m = consumo ~ tratamiento,
  typeplot = "lineas-violines",
  ordenar = "E Bayes",
  prefixjpg = "moderno_C1",
  xlab = "Tipos de alimento",
  ylab = "Consumo"
)

# 6. GUARDAR RESULTADOS

write_xlsx(
  list(modelo = analisis_post_modelo),
  path = file.path(
    ".", "salidas", "excel", "modelo_moderno_C1.xlsx"
  )
)

saveRDS(
  list(modelo = m, resultados = analisis_post_modelo),
  file = file.path(".", "salidas", "modelo_moderno_C1.rds"),
  compress = "xz"
)
