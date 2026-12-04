# ==============================================================================
# R/helpers.R — Funciones estadísticas y gráficas para StatLab R
# ==============================================================================

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(scales)
})

# Paleta institucional IUNAV (Azul #2F547E, Vinotinto #7A0000 y tonos armónicos)
PALETA_STATLAB <- c(
  "#2F547E", "#7A0000", "#4A78A8", "#A52422",
  "#1B3554", "#C05621", "#5B6F84", "#991B1B"
)

# Tema unificado para todos los gráficos ggplot2
tema_statlab <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(
        face = "bold", color = "#1B3554", size = base_size + 2, margin = margin(b = 6)
      ),
      plot.subtitle = element_text(
        color = "#475569", size = base_size - 1, margin = margin(b = 12)
      ),
      plot.caption = element_text(
        color = "#64748B", size = base_size - 3, hjust = 1, margin = margin(t = 8)
      ),
      axis.title = element_text(face = "bold", color = "#1E293B", size = base_size - 0.5),
      axis.text = element_text(color = "#334155"),
      panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.45),
      panel.grid.minor = element_blank(),
      legend.position = "top",
      legend.title = element_text(face = "bold", color = "#1E293B"),
      plot.background = element_rect(fill = "#FFFFFF", color = NA),
      panel.background = element_rect(fill = "#FFFFFF", color = NA),
      plot.margin = margin(14, 16, 12, 14)
    )
}

# Calcular coeficiente de asimetría muestral (sin dependencias extra)
calc_asimetria <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 3 || sd(x) == 0) return(NA_real_)
  m <- mean(x)
  s <- sd(x)
  mean(((x - m) / s)^3)
}

# Resumen descriptivo completo de columnas numéricas
calcular_resumen_numerico <- function(df) {
  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  if (length(num_cols) == 0) {
    return(data.frame(Mensaje = "No existen variables numéricas en el conjunto de datos."))
  }

  filas <- lapply(num_cols, function(col) {
    x <- df[[col]]
    x_ok <- x[!is.na(x)]
    q <- quantile(x_ok, probs = c(0.25, 0.5, 0.75), names = FALSE)
    data.frame(
      Variable = col,
      N = length(x_ok),
      Media = round(mean(x_ok), 2),
      Mediana = round(q[2], 2),
      DE = round(sd(x_ok), 2),
      Min = round(min(x_ok), 2),
      Q1 = round(q[1], 2),
      Q3 = round(q[3], 2),
      Max = round(max(x_ok), 2),
      Asim = round(calc_asimetria(x_ok), 2),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, filas)
}

# Resumen de variables categóricas (excluye identificadores únicos)
calcular_resumen_categorico <- function(df) {
  cat_cols <- names(df)[vapply(df, function(v) is.character(v) || is.factor(v), logical(1))]
  cat_cols <- cat_cols[vapply(cat_cols, function(col) {
    u <- length(unique(na.omit(df[[col]])))
    u >= 2 && u <= 20
  }, logical(1))]
  if (length(cat_cols) == 0) {
    return(data.frame(Mensaje = "No existen variables categóricas relevantes."))
  }

  filas <- lapply(cat_cols, function(col) {
    vals <- as.character(df[[col]])
    vals_ok <- vals[!is.na(vals) & nzchar(vals)]
    tb <- sort(table(vals_ok), decreasing = TRUE)
    moda <- if (length(tb) > 0) names(tb)[1] else NA_character_
    freq_moda <- if (length(tb) > 0) as.integer(tb[1]) else 0L
    pct_moda <- if (length(vals_ok) > 0) round(100 * freq_moda / length(vals_ok), 1) else 0
    data.frame(
      Variable = col,
      Grupos = length(tb),
      Moda = moda,
      Frec = freq_moda,
      Porc = paste0(pct_moda, "%"),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, filas)
}

# Gráfica de distribución t de Student con región crítica y estadístico observado
graficar_distribucion_t <- function(t_obs, df_val, alpha = 0.05, alternativa = "two.sided", titulo = "Distribución t de Student") {
  lim <- max(4.2, abs(t_obs) + 0.9)
  xs <- seq(-lim, lim, length.out = 600)
  df_curva <- data.frame(x = xs, y = dt(xs, df = df_val))
  ymax <- max(df_curva$y)

  p <- ggplot(df_curva, aes(x = x, y = y)) +
    geom_line(color = "#2F547E", linewidth = 1.15)

  if (alternativa == "two.sided") {
    t_crit <- qt(1 - alpha / 2, df = df_val)
    p <- p +
      geom_area(data = subset(df_curva, x <= -t_crit), fill = "#7A0000", alpha = 0.34) +
      geom_area(data = subset(df_curva, x >= t_crit), fill = "#7A0000", alpha = 0.34) +
      geom_vline(xintercept = c(-t_crit, t_crit), linetype = "dashed", color = "#7A0000", linewidth = 0.85) +
      annotate("text", x = t_crit, y = ymax * 0.72, label = paste0("+t crítico = ", round(t_crit, 2)),
               color = "#7A0000", hjust = -0.08, fontface = "bold", size = 3.6) +
      annotate("text", x = -t_crit, y = ymax * 0.72, label = paste0("-t crítico = ", round(-t_crit, 2)),
               color = "#7A0000", hjust = 1.08, fontface = "bold", size = 3.6)
  } else if (alternativa == "less") {
    t_crit <- qt(alpha, df = df_val)
    p <- p +
      geom_area(data = subset(df_curva, x <= t_crit), fill = "#7A0000", alpha = 0.34) +
      geom_vline(xintercept = t_crit, linetype = "dashed", color = "#7A0000", linewidth = 0.85) +
      annotate("text", x = t_crit, y = ymax * 0.72, label = paste0("t crítico = ", round(t_crit, 2)),
               color = "#7A0000", hjust = 1.08, fontface = "bold", size = 3.6)
  } else {
    t_crit <- qt(1 - alpha, df = df_val)
    p <- p +
      geom_area(data = subset(df_curva, x >= t_crit), fill = "#7A0000", alpha = 0.34) +
      geom_vline(xintercept = t_crit, linetype = "dashed", color = "#7A0000", linewidth = 0.85) +
      annotate("text", x = t_crit, y = ymax * 0.72, label = paste0("t crítico = ", round(t_crit, 2)),
               color = "#7A0000", hjust = -0.08, fontface = "bold", size = 3.6)
  }

  hjust_obs <- if (t_obs >= 0) 1.08 else -0.08
  p +
    geom_vline(xintercept = t_obs, color = "#2F547E", linewidth = 1.25) +
    annotate(
      "label",
      x = t_obs,
      y = ymax * 0.92,
      label = paste0("t observado = ", round(t_obs, 3)),
      fill = "#2F547E",
      color = "#FFFFFF",
      fontface = "bold",
      size = 3.7,
      hjust = hjust_obs
    ) +
    labs(
      title = titulo,
      subtitle = sprintf("gl = %.1f | α = %.2f | Zona roja: región de rechazo", df_val, alpha),
      x = "Valor del estadístico t",
      y = "Densidad de probabilidad"
    ) +
    tema_statlab()
}

# Gráfica de distribución Chi-cuadrado
graficar_distribucion_chisq <- function(x_obs, df_val, alpha = 0.05) {
  x_crit <- qchisq(1 - alpha, df = df_val)
  lim_sup <- max(x_crit * 1.6, x_obs * 1.2, df_val + 4 * sqrt(2 * df_val), 10)
  xs <- seq(0.01, lim_sup, length.out = 600)
  df_curva <- data.frame(x = xs, y = dchisq(xs, df = df_val))
  ymax <- max(df_curva$y[is.finite(df_curva$y)])

  ggplot(df_curva, aes(x = x, y = y)) +
    geom_line(color = "#1B365D", linewidth = 1.1) +
    geom_area(data = subset(df_curva, x >= x_crit), fill = "#DC2626", alpha = 0.32) +
    geom_vline(xintercept = x_crit, linetype = "dashed", color = "#B91C1C", linewidth = 0.85) +
    geom_vline(xintercept = x_obs, color = "#0D9488", linewidth = 1.25) +
    annotate("text", x = x_crit, y = ymax * 0.72,
             label = paste0("χ² crítico = ", round(x_crit, 2)),
             color = "#B91C1C", hjust = -0.08, fontface = "bold", size = 3.6) +
    annotate("label", x = x_obs, y = ymax * 0.90,
             label = paste0("χ² obs = ", round(x_obs, 3)),
             fill = "#0D9488", color = "#FFFFFF", fontface = "bold", size = 3.7,
             hjust = if (x_obs > lim_sup * 0.75) 1.08 else -0.08) +
    labs(
      title = "Distribución Chi-Cuadrado (Independencia)",
      subtitle = sprintf("Grados de libertad (gl) = %d | α = %.2f | Zona roja: región de rechazo", df_val, alpha),
      x = "Estadístico χ²",
      y = "Densidad"
    ) +
    tema_statlab()
}

# Gráfico Q-Q Normal para prueba Shapiro-Wilk
graficar_qq_normal <- function(x, var_name) {
  df_qq <- data.frame(valor = x[!is.na(x)])
  ggplot(df_qq, aes(sample = valor)) +
    stat_qq(color = "#2F547E", alpha = 0.78, size = 2.3) +
    stat_qq_line(color = "#7A0000", linewidth = 1.15, linetype = "solid") +
    labs(
      title = paste0("Gráfico Q-Q Normal — ", var_name),
      subtitle = "Puntos cercanos a la recta vinotinto indican compatibilidad con normalidad",
      x = "Cuantiles teóricos (Normal Estándar)",
      y = paste0("Cuantiles muestrales (", var_name, ")")
    ) +
    tema_statlab()
}

# Formateo limpio de p-valor
fmt_pval <- function(p) {
  if (is.na(p)) return("NA")
  if (p < 0.0001) return("< 0.0001")
  formatC(p, digits = 4, format = "f")
}
