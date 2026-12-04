# ==============================================================================
# deploy.R — Despliegue de StatLab R en shinyapps.io
# ==============================================================================

user_lib <- file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library", "4.6")
if (dir.exists(user_lib)) .libPaths(c(user_lib, .libPaths()))

library(rsconnect)

if (nrow(rsconnect::accounts()) == 0) {
  stop("Configura tu cuenta con rsconnect::setAccountInfo(...) antes de desplegar.")
}

rsconnect::deployApp(
  appDir = ".",
  appName = "statlab-r-analisis-estadistico",
  appTitle = "StatLab R - Analisis Estadistico de Datos Reales",
  appFiles = c(
    "app.R",
    "R/helpers.R",
    "data/banco_mundial_paises.csv",
    "data/latinoamerica_banco_mundial.csv",
    "www/styles.css",
    "www/logo_iunav.png"
  ),
  forceUpdate = TRUE
)
