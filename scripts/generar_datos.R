# ==============================================================================
# scripts/generar_datos.R — Genera datasets reproducibles para StatLab R
# ==============================================================================

set.seed(2026)

dir.create("data", showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------------------------
# Dataset 1: Rendimiento Académico Universitario (180 estudiantes)
# ------------------------------------------------------------------------------
n1 <- 180
carreras <- sample(
  c("Informática", "Administración", "Contaduría", "Educación"),
  n1, replace = TRUE, prob = c(0.34, 0.24, 0.22, 0.20)
)
modalidad <- sample(c("Presencial", "Semipresencial"), n1, replace = TRUE, prob = c(0.58, 0.42))
horas_estudio <- round(pmin(pmax(rnorm(n1, mean = 14.0, sd = 3.8), 4.5), 25.0), 1)
asistencia_pct <- round(pmin(pmax(67 + 0.85 * horas_estudio + rnorm(n1, 0, 5.2), 55), 99.5), 1)
bonus_mod <- ifelse(modalidad == "Presencial", 1.25, 0.0)
bonus_car <- ifelse(carreras == "Informática", 0.35, 0.0)

promedio_notas <- round(
  pmin(pmax(6.4 + 0.34 * horas_estudio + 0.042 * asistencia_pct + bonus_mod + bonus_car + rnorm(n1, 0, 1.05), 8.5), 19.9),
  2
)
proyecto_final <- round(
  pmin(pmax(0.86 * promedio_notas + 1.8 + rnorm(n1, 0, 1.05), 9.0), 19.9),
  2
)
aprobado <- ifelse(promedio_notas >= 12, "Sí", "No")

df_academico <- data.frame(
  ID_Estudiante = sprintf("EST-%03d", seq_len(n1)),
  Carrera = carreras,
  Modalidad = modalidad,
  Horas_Estudio = horas_estudio,
  Asistencia_Pct = asistencia_pct,
  Promedio_Notas = promedio_notas,
  Proyecto_Final = proyecto_final,
  Aprobado = aprobado,
  stringsAsFactors = FALSE
)

write.csv(df_academico, "data/rendimiento_academico.csv", row.names = FALSE, fileEncoding = "UTF-8")

# ------------------------------------------------------------------------------
# Dataset 2: Ventas y Comercio Electrónico (200 registros)
# ------------------------------------------------------------------------------
n2 <- 200
region <- sample(c("Centro", "Occidente", "Oriente", "Andes"), n2, replace = TRUE, prob = c(0.32, 0.28, 0.22, 0.18))
categoria <- sample(c("Tecnología", "Hogar", "Accesorios", "Oficina"), n2, replace = TRUE)
canal <- sample(c("Web Directa", "Marketplace"), n2, replace = TRUE, prob = c(0.55, 0.45))

inversion_mkt <- round(pmax(rnorm(n2, mean = 1250, sd = 380), 300), 2)
visitas_web <- round(pmax(420 + 2.4 * inversion_mkt + rnorm(n2, 0, 320), 400))
efecto_canal <- ifelse(canal == "Web Directa", 950, 0)
efecto_cat <- ifelse(categoria == "Tecnología", 1100, ifelse(categoria == "Oficina", 350, 0))

ventas_usd <- round(
  pmax(1800 + 3.85 * inversion_mkt + 0.42 * visitas_web + efecto_canal + efecto_cat + rnorm(n2, 0, 720), 1500),
  2
)
satisfaccion <- round(
  pmin(pmax(3.5 + 0.00010 * ventas_usd + rnorm(n2, 0, 0.32), 2.5), 4.95),
  2
)

df_ventas <- data.frame(
  ID_Campana = sprintf("CMP-%03d", seq_len(n2)),
  Region = region,
  Categoria = categoria,
  Canal = canal,
  Inversion_Marketing = inversion_mkt,
  Visitas_Web = visitas_web,
  Ventas_USD = ventas_usd,
  Satisfaccion = satisfaccion,
  stringsAsFactors = FALSE
)

write.csv(df_ventas, "data/ventas_comercio.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("Datasets actualizados exitosamente en data/\n")
