# ==============================================================================
# deploy.R — Despliegue limpio de StatLab R en shinyapps.io
# ==============================================================================
# INSTRUCCIONES:
# 1. Crea una cuenta gratuita en https://www.shinyapps.io/
# 2. En el panel de shinyapps.io ve a: Account -> Tokens -> Show -> Show Secret
# 3. Copia tu name, token y secret abajo (o ejecuta rsconnect::setAccountInfo una vez)
# 4. Ejecuta este archivo en RStudio o con Rscript deploy.R
# ==============================================================================

user_lib <- file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library", "4.6")
if (dir.exists(user_lib)) .libPaths(c(user_lib, .libPaths()))

library(rsconnect)

# --- PASO 1: Descomenta y coloca tus credenciales de shinyapps.io ---
# rsconnect::setAccountInfo(
#   name   = "TU_USUARIO_SHINYAPPS",
#   token  = "TU_TOKEN",
#   secret = "TU_SECRET"
# )

# Verificar si ya existe una cuenta configurada
if (nrow(rsconnect::accounts()) == 0) {
  stop(
    "No hay ninguna cuenta configurada en rsconnect.\n",
    "Edita deploy.R con tus credenciales de https://www.shinyapps.io/ (Account -> Tokens) y vuelve a ejecutarlo."
  )
}

# --- PASO 2: Desplegar solo los archivos necesarios de la aplicación ---
rsconnect::deployApp(
  appDir = ".",
  appName = "statlab-r-analisis-estadistico",
  appTitle = "StatLab R - Analisis Estadistico e Inferencia",
  appFiles = c(
    "app.R",
    "R/helpers.R",
    "data/rendimiento_academico.csv",
    "data/ventas_comercio.csv",
    "www/styles.css",
    "www/logo_iunav.png"
  ),
  forceUpdate = TRUE
)
