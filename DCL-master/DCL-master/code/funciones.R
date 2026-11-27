
# ============================================================
# FUNCIONES DE ESTADISTICA DESCRIPTIVA Y GRAFICOS
# ============================================================

# 1. Estadistica descriptiva
resumen <- function(x) {
  Media <- mean(x, na.rm = TRUE)
  Desviacion <- sd(x, na.rm = TRUE)
  n <- sum(!is.na(x))

  delta <- qt(0.025, n - 1L, lower.tail = FALSE) *
    Desviacion / sqrt(n)

  return(c(
    Media = Media,
    Ds = Desviacion,
    N = n,
    Inferior = Media - delta,
    Superior = Media + delta,
    Maximo = max(x, na.rm = TRUE),
    Minimo = min(x, na.rm = TRUE),
    Mediana = median(x, na.rm = TRUE)
  ))
}


# 2. Funcion de graficos personalizados
graficos_personalizado <- function(
    data_g,
    formula_g,
    datos,
    formula_m,
    prefixjpg = NULL,
    typeplot = "barras",
    ordenar = NULL,
    colores = list(
      color_barras = "#7BC96F",
      color_datos = "#2E7D32",
      color_Mediana = "#FF8C42",
      color_Media = "#E65100",
      color_error = "#1B5E20"
    ),
    add = NULL,
    ...
) {

  # Identificar variables
  variables_m <- all.vars(formula_m)
  v_resp <- variables_m[1L]
  v_clasif <- variables_m[2L]

  ydatos <- datos[[v_resp]]
  grupo_original <- datos[[v_clasif]]

  variables_g <- all.vars(formula_g)

  if (length(variables_g) != 5L) {
    stop("formula_g debe contener cinco variables.")
  }

  v_trat <- variables_g[1L]
  v_media <- variables_g[2L]
  v_mediana <- variables_g[3L]
  v_inferior <- variables_g[4L]
  v_superior <- variables_g[5L]

  columnas <- c(v_trat, v_media, v_mediana, v_inferior, v_superior)

  if (!all(columnas %in% names(data_g))) {
    stop("Faltan columnas requeridas en data_g.")
  }

  if (!typeplot %in% c("barras", "lineas", "lineas-violines", "boxplot")) {
    stop("Tipo de grafico no reconocido.")
  }

  # Ordenar tratamientos
  if (!is.null(ordenar)) {
    if (!ordenar %in% names(data_g)) {
      stop("La columna indicada en ordenar no existe.")
    }

    data_g <- data_g[
      order(data_g[[ordenar]], decreasing = TRUE),
      ,
      drop = FALSE
    ]
  }

  # Extraer estadisticas
  tratamiento <- as.character(data_g[[v_trat]])
  Media <- data_g[[v_media]]
  Mediana <- data_g[[v_mediana]]
  Inferior <- data_g[[v_inferior]]
  Superior <- data_g[[v_superior]]

  # Organizar observaciones
  grupo <- factor(
    as.character(grupo_original),
    levels = tratamiento
  )

  idx <- order(grupo)
  ydatos <- ydatos[idx]
  grupo <- grupo[idx]

  # Colores
  color_barras <- colores$color_barras
  color_datos <- colores$color_datos
  color_Mediana <- colores$color_Mediana
  color_Media <- colores$color_Media
  color_error <- colores$color_error

  # Argumentos del grafico
  args <- list(...)

  xlab <- if ("xlab" %in% names(args)) args$xlab else ""
  ylab <- if ("ylab" %in% names(args)) args$ylab else ""

  ylim <- if ("ylim" %in% names(args)) {
    args$ylim
  } else {
    rango <- range(c(Inferior, Superior, ydatos), finite = TRUE)
    margen <- diff(rango) * 0.10
    if (!is.finite(margen) || margen == 0) margen <- 1
    rango + c(-margen, margen)
  }

  args_plot <- args[
    !names(args) %in% c("xlab", "ylab", "ylim")
  ]

  # Crear carpeta de salida
  dir.create(
    file.path(".", "salidas", "graficos"),
    recursive = TRUE,
    showWarnings = FALSE
  )

  # Guardar grafico
  if (!is.null(prefixjpg)) {
    archivo <- file.path(
      ".", "salidas", "graficos",
      paste0(typeplot, "_", prefixjpg, ".jpg")
    )

    jpeg(
      filename = archivo,
      units = "cm",
      height = 15,
      width = ((1 + sqrt(5)) / 2) * 15,
      res = 600,
      quality = 100
    )

    on.exit(dev.off(), add = TRUE)
  }

  bp <- seq_along(Media)

  # Grafico de barras
  if (typeplot == "barras") {
    bp <- do.call(
      barplot,
      c(
        list(
          height = Media - min(ylim),
          offset = min(ylim),
          ylim = ylim,
          names.arg = tratamiento,
          col = adjustcolor(color_barras, alpha.f = 0.3),
          xlab = xlab,
          ylab = ylab,
          cex.axis = 0.7
        ),
        args_plot
      )
    )
  }

  # Graficos de lineas y violines
  if (typeplot %in% c("lineas", "lineas-violines")) {

    do.call(
      plot,
      c(
        list(
          x = bp,
          y = Media,
          type = "n",
          axes = FALSE,
          ylim = ylim,
          xlim = c(0.5, length(bp) + 0.5),
          xlab = xlab,
          ylab = ylab
        ),
        args_plot
      )
    )

    # Dibujar violines
    if (typeplot == "lineas-violines") {
      for (i in bp) {
        y <- ydatos[
          grupo == tratamiento[i] & is.finite(ydatos)
        ]

        if (length(y) < 2L || length(unique(y)) < 2L) next

        d <- density(y)
        ancho <- 0.35 * d$y / max(d$y)

        polygon(
          x = c(i - ancho, rev(i + ancho)),
          y = c(d$x, rev(d$x)),
          col = adjustcolor(color_barras, alpha.f = 0.25),
          border = color_barras
        )
      }
    }

    # Lineas de las medias
    lines(
      bp, Media,
      type = "b",
      lwd = 2,
      pch = NA,
      col = color_Media
    )

    axis(1, at = bp, labels = tratamiento, las = 1, cex.axis = 0.9, tick = FALSE)
    axis(2)
    box()
  }

  # Grafico de cajas
  if (typeplot == "boxplot") {
    boxplot(
      split(ydatos, grupo, drop = TRUE),
      names = tratamiento,
      col = adjustcolor(color_barras, alpha.f = 0.3),
      ylim = ylim,
      xlab = xlab,
      ylab = ylab,
      cex.axis = 0.7
    )
  }

  # Intervalos
  if (typeplot != "boxplot") {
    posiciones <- bp

    arrows(
      posiciones, Inferior,
      posiciones, Superior,
      col = color_error,
      length = 0.08,
      lwd = 1.5,
      angle = 90,
      code = 3
    )
  }

  # Medianas y medias
  if (typeplot != "boxplot") {
    points(
      posiciones, Mediana,
      pch = 18,
      cex = 0.9,
      col = color_Mediana
    )

    points(
      posiciones, Media,
      pch = 16,
      cex = 0.9,
      col = color_Media
    )
  }

  # Observaciones
  grupo_numerico <- as.numeric(grupo)
  validos <- is.finite(ydatos) & !is.na(grupo_numerico)

  points(
    jitter(grupo_numerico[validos], amount = 0.05),
    ydatos[validos],
    pch = 24,
    cex = 0.7,
    col = color_datos,
    bg = color_datos
  )

  # Leyenda
  legend(
    "topright",
    legend = c("Observaciones", v_media, "Mediana", "Intervalo"),
    pch = c(24, 16, 18, NA),
    lty = c(NA, NA, NA, 1),
    pt.bg = c(color_datos, NA, NA, NA),
    col = c(color_datos, color_Media, color_Mediana, color_error),
    pt.cex = c(0.8, 1, 1.2, 1),
    bty = "n",
    cex = 0.85
  )

  # Elementos adicionales
  if (is.function(add)) {
    add(c(data_g, list(bp = bp, grupo = grupo)))
  }

  invisible(data_g)
}

