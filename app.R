# ==============================================================================
# app.R — StatLab R: Análisis Estadístico de Datos Reales (.xlsx / .csv)
# Estudiante: Rafael Alejandro Castellano Infante — IUNAV (Informática)
# Datos públicos incluidos: Banco Mundial (World Bank Open Data, api.worldbank.org)
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(ggplot2)
  library(dplyr)
  library(DT)
  library(scales)
  library(readxl)
  library(writexl)
})

source("R/helpers.R", local = TRUE)

# Conjuntos de datos reales descargados de World Bank Open Data (api.worldbank.org)
DATA_MUNDO <- read.csv("data/banco_mundial_paises.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
DATA_LATAM <- read.csv("data/latinoamerica_banco_mundial.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")

# Columnas iniciales del dataset por defecto (renderizado inmediato)
INIT_NUMS <- names(DATA_MUNDO)[vapply(DATA_MUNDO, is.numeric, logical(1))]
INIT_CATS <- c("Region", "Nivel_Ingreso", "Grupo_Economico")
INIT_BINS <- c("Grupo_Economico")

# Tema Bootstrap 5 con colores institucionales del escudo IUNAV (#7A0000 y #2F547E)
tema_app <- bs_theme(
  version = 5,
  preset = "flatly",
  primary = "#2F547E",
  secondary = "#7A0000",
  bg = "#F5F7FA",
  fg = "#1E293B",
  base_font = font_collection("Segoe UI", "Roboto", "Helvetica Neue", "sans-serif")
)

# ==============================================================================
# INTERFAZ DE USUARIO (UI)
# ==============================================================================
ui <- page_navbar(
  title = tags$span(
    class = "d-inline-flex align-items-center gap-2",
    tags$img(src = "logo_iunav.png", class = "navbar-logo", alt = "Escudo IUNAV"),
    tags$span(
      tags$strong("StatLab R"),
      tags$span(" | Análisis de Datos Reales", style = "font-weight: 400; opacity: 0.88; font-size: 0.92rem;")
    )
  ),
  id = "nav_principal",
  theme = tema_app,
  fillable = FALSE,
  header = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    tags$link(rel = "icon", type = "image/png", href = "logo_iunav.png")
  ),

  sidebar = sidebar(
    width = 300,
    open = "desktop",
    div(
      class = "sidebar-brand-box",
      h6("1. Importar documento propio"),
      p("Sube cualquier archivo Excel (.xlsx) o CSV con datos reales para analizarlo en todas las pestañas.")
    ),
    fileInput(
      inputId = "archivo_usuario",
      label = NULL,
      accept = c(".xlsx", ".xls", ".csv", "text/csv"),
      buttonLabel = "Subir archivo...",
      placeholder = "Excel (.xlsx) o CSV"
    ),
    uiOutput("ui_opciones_archivo"),
    uiOutput("ui_btn_limpiar_archivo"),
    hr(),
    tags$div(
      style = "font-size:0.84rem; font-weight:700; color:#1B3554; margin-bottom:6px;",
      "2. Datos públicos reales (Banco Mundial)"
    ),
    selectInput(
      inputId = "fuente_publica",
      label = NULL,
      choices = c(
        "Indicadores por País (183 países)" = "mundo",
        "América Latina 2005–2023 (226 reg.)" = "latam"
      ),
      selected = "mundo"
    ),
    uiOutput("badge_fuente_activa"),
    hr(),
    div(
      class = "d-grid gap-2",
      downloadButton(
        "descargar_excel_ejemplo",
        "Descargar Excel real (.xlsx)",
        class = "btn-outline-primary btn-sm"
      ),
      downloadButton(
        "descargar_csv_activo",
        "Exportar datos activos (.csv)",
        class = "btn-outline-secondary btn-sm"
      )
    ),
    div(
      class = "sidebar-meta",
      tags$strong("Proyecto de Estadística en R"), tags$br(),
      "Rafael Alejandro Castellano Infante", tags$br(),
      "IUNAV — Carrera: Informática", tags$br(),
      "Fuente pública: World Bank Open Data"
    )
  ),

  # ----------------------------------------------------------------------------
  # PESTAÑA 1: RESUMEN
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "Resumen",
    value = "tab_inicio",
    div(
      class = "hero-banner",
      div(
        class = "hero-text",
        h2("StatLab R — Herramienta de Análisis Estadístico"),
        p("Aplicación en R Shiny para cargar documentos reales en formato Excel (.xlsx) o CSV, revisar estadísticos descriptivos, construir gráficos, aplicar pruebas de hipótesis y ajustar modelos de regresión lineal.")
      ),
      div(
        class = "hero-logo-box",
        tags$img(src = "logo_iunav.png", alt = "Escudo IUNAV")
      )
    ),
    layout_column_wrap(
      width = 1 / 4,
      value_box(
        title = "Registros (Filas)",
        value = textOutput("kpi_filas"),
        showcase = icon("database"),
        theme = value_box_theme(bg = "#7A0000", fg = "#FFFFFF")
      ),
      value_box(
        title = "Variables (Columnas)",
        value = textOutput("kpi_cols"),
        showcase = icon("table-columns"),
        theme = value_box_theme(bg = "#2F547E", fg = "#FFFFFF")
      ),
      value_box(
        title = "Numéricas / Categóricas",
        value = textOutput("kpi_tipos"),
        showcase = icon("chart-simple"),
        theme = value_box_theme(bg = "#1B3554", fg = "#FFFFFF")
      ),
      value_box(
        title = "Datos Completos",
        value = textOutput("kpi_completitud"),
        showcase = icon("circle-check"),
        theme = value_box_theme(bg = "#5C0A0E", fg = "#FFFFFF")
      )
    ),
    br(),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Origen de los Datos Activos"),
        card_body(
          uiOutput("info_dataset_activa"),
          hr(),
          tags$h6("Primeros registros del archivo:", style = "font-weight:700; color:#1B3554;"),
          div(style = "overflow-x: auto;", tableOutput("preview_inicio"))
        )
      ),
      card(
        card_header("¿Cómo utilizar la aplicación?"),
        card_body(
          tags$ul(
            class = "module-list",
            tags$li(tags$strong("Paso 1 — Cargar datos: "), "Sube tu propio archivo Excel (.xlsx) o CSV desde el panel izquierdo, o utiliza los registros oficiales del Banco Mundial."),
            tags$li(tags$strong("Paso 2 — Explorar: "), "En 'Datos y Estadísticos' puedes buscar, filtrar filas y consultar media, mediana, desviación estándar y cuartiles."),
            tags$li(tags$strong("Paso 3 — Graficar: "), "En 'Gráficos' construye histogramas, boxplots, dispersión o barras y descárgalos en PNG."),
            tags$li(tags$strong("Paso 4 — Inferir y modelar: "), "Usa 'Pruebas de Hipótesis' (t, Shapiro-Wilk, Chi-cuadrado) y 'Regresión Lineal' para evaluar relaciones y predecir valores.")
          )
        )
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # PESTAÑA 2: DATOS Y ESTADÍSTICOS
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "Datos y Estadísticos",
    value = "tab_explorador",
    card(
      card_header("Tabla Interactiva de Datos"),
      card_body(
        DTOutput("tabla_datos")
      )
    ),
    br(),
    layout_columns(
      col_widths = c(8, 4),
      card(
        card_header("Resumen Estadístico (Variables Numéricas)"),
        card_body(
          div(style = "overflow-x: auto;", tableOutput("tabla_resumen_num"))
        )
      ),
      card(
        card_header("Frecuencias (Variables Categóricas)"),
        card_body(
          div(style = "overflow-x: auto;", tableOutput("tabla_resumen_cat"))
        )
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # PESTAÑA 3: GRÁFICOS
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "Gráficos",
    value = "tab_visualizacion",
    card(
      card_header("Opciones del Gráfico"),
      card_body(
        layout_columns(
          col_widths = c(3, 3, 3, 3),
          selectInput(
            "tipo_grafico",
            "Tipo de gráfico:",
            choices = c(
              "Histograma y Densidad" = "hist",
              "Diagrama de Caja (Boxplot)" = "box",
              "Dispersión y Tendencia" = "scatter",
              "Gráfico de Barras" = "bar"
            ),
            selected = "hist"
          ),
          tagList(
            conditionalPanel(
              condition = "input.tipo_grafico == 'hist' || input.tipo_grafico == 'box'",
              selectInput("vis_num_x", "Variable numérica:", choices = INIT_NUMS, selected = "Esperanza_Vida")
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'scatter'",
              selectInput("vis_scatter_x", "Eje X (numérica):", choices = INIT_NUMS, selected = "Acceso_Internet_Pct")
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'bar'",
              selectInput("vis_cat_x", "Variable categórica:", choices = INIT_CATS, selected = "Region")
            )
          ),
          tagList(
            conditionalPanel(
              condition = "input.tipo_grafico == 'hist'",
              selectInput("vis_hist_grp", "Comparar por grupo:", choices = c("Sin agrupación" = "ninguno", INIT_CATS), selected = "ninguno")
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'box'",
              selectInput("vis_box_grp", "Agrupar por:", choices = INIT_CATS, selected = "Grupo_Economico")
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'scatter'",
              selectInput("vis_num_y", "Eje Y (numérica):", choices = INIT_NUMS, selected = "Esperanza_Vida")
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'bar'",
              selectInput("vis_bar_grp", "Subdividir por:", choices = c("Sin subdivisión" = "ninguno", INIT_CATS), selected = "ninguno")
            )
          ),
          tagList(
            conditionalPanel(
              condition = "input.tipo_grafico == 'hist'",
              sliderInput("vis_bins", "Intervalos (bins):", min = 8, max = 35, value = 16, step = 1)
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'box'",
              checkboxInput("vis_puntos", "Mostrar puntos individuales", value = TRUE)
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'scatter'",
              selectInput("vis_color_scatter", "Color por grupo:", choices = c("Ninguno" = "ninguno", INIT_CATS), selected = "Grupo_Economico"),
              checkboxInput("vis_tendencia", "Mostrar recta de tendencia", value = TRUE)
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'bar'",
              checkboxInput("vis_etiquetas", "Mostrar conteo en barras", value = TRUE)
            )
          )
        )
      )
    ),
    br(),
    card(
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Resultado Gráfico"),
        downloadButton("descargar_grafico", "Descargar PNG", class = "btn-sm btn-primary")
      ),
      card_body(
        plotOutput("grafico_principal", height = "450px"),
        uiOutput("nota_grafico")
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # PESTAÑA 4: PRUEBAS DE HIPÓTESIS
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "Pruebas de Hipótesis",
    value = "tab_hipotesis",
    card(
      card_header("Configuración de la Prueba"),
      card_body(
        layout_columns(
          col_widths = c(3, 3, 3, 3),
          selectInput(
            "tipo_prueba",
            "Tipo de prueba:",
            choices = c(
              "Prueba t de dos muestras (Welch)" = "t_dos",
              "Prueba t de una muestra" = "t_una",
              "Normalidad (Shapiro-Wilk)" = "shapiro",
              "Chi-cuadrado de independencia" = "chisq"
            ),
            selected = "t_dos"
          ),
          tagList(
            conditionalPanel(
              condition = "input.tipo_prueba != 'chisq'",
              selectInput("hip_num", "Variable numérica:", choices = INIT_NUMS, selected = "Esperanza_Vida")
            ),
            conditionalPanel(
              condition = "input.tipo_prueba == 'chisq'",
              selectInput("hip_cat1", "Primera variable categórica:", choices = INIT_CATS, selected = "Region")
            )
          ),
          tagList(
            conditionalPanel(
              condition = "input.tipo_prueba == 't_dos'",
              selectInput("hip_grupo", "Variable de agrupación (2 grupos):", choices = INIT_BINS, selected = "Grupo_Economico")
            ),
            conditionalPanel(
              condition = "input.tipo_prueba == 't_una'",
              numericInput("hip_mu0", "Media hipotética (μ₀):", value = 72.0, step = 1.0)
            ),
            conditionalPanel(
              condition = "input.tipo_prueba == 'chisq'",
              selectInput("hip_cat2", "Segunda variable categórica:", choices = INIT_CATS, selected = "Grupo_Economico")
            ),
            conditionalPanel(
              condition = "input.tipo_prueba == 'shapiro'",
              div(style = "padding-top: 28px; color:#475569; font-size:0.86rem;", "Evalúa H₀: la variable sigue una distribución normal.")
            )
          ),
          selectInput(
            "alpha_nivel",
            "Nivel de significancia (α):",
            choices = c("0.01 (99% confianza)" = "0.01", "0.05 (95% confianza)" = "0.05", "0.10 (90% confianza)" = "0.10"),
            selected = "0.05"
          )
        ),
        conditionalPanel(
          condition = "input.tipo_prueba == 't_una' || input.tipo_prueba == 't_dos'",
          radioButtons(
            "hip_alternativa",
            "Hipótesis alternativa (H₁):",
            choices = c(
              "Bilateral (≠)" = "two.sided",
              "Cola izquierda (<)" = "less",
              "Cola derecha (>)" = "greater"
            ),
            selected = "two.sided",
            inline = TRUE
          )
        )
      )
    ),
    br(),
    uiOutput("banner_decision_hip"),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Gráfica de Distribución y Región Crítica"),
        card_body(
          plotOutput("grafico_hipotesis", height = "400px")
        )
      ),
      card(
        card_header("Resultados Numéricos"),
        card_body(
          tableOutput("tabla_hipotesis"),
          uiOutput("nota_hipotesis")
        )
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # PESTAÑA 5: REGRESIÓN LINEAL
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "Regresión Lineal",
    value = "tab_regresion",
    card(
      card_header("Variables del Modelo Lineal y Predicción"),
      card_body(
        layout_columns(
          col_widths = c(4, 4, 4),
          selectInput("reg_y", "Variable dependiente (Y):", choices = INIT_NUMS, selected = "Esperanza_Vida"),
          selectInput("reg_x", "Variable predictora (X):", choices = INIT_NUMS, selected = "Acceso_Internet_Pct"),
          numericInput("reg_nuevo_x", "Valor de X para predecir Y:", value = 75.0, step = 5.0)
        ),
        uiOutput("caja_prediccion_live")
      )
    ),
    br(),
    layout_column_wrap(
      width = 1 / 4,
      value_box(
        title = "R² (Ajuste)",
        value = textOutput("kpi_r2"),
        showcase = icon("percent"),
        theme = value_box_theme(bg = "#7A0000", fg = "#FFFFFF")
      ),
      value_box(
        title = "Correlación (r)",
        value = textOutput("kpi_cor"),
        showcase = icon("arrow-trend-up"),
        theme = value_box_theme(bg = "#2F547E", fg = "#FFFFFF")
      ),
      value_box(
        title = "Error Típico (RMSE)",
        value = textOutput("kpi_rmse"),
        showcase = icon("bullseye"),
        theme = value_box_theme(bg = "#1B3554", fg = "#FFFFFF")
      ),
      value_box(
        title = "p-valor del Modelo",
        value = textOutput("kpi_fpval"),
        showcase = icon("scale-balanced"),
        theme = value_box_theme(bg = "#5C0A0E", fg = "#FFFFFF")
      )
    ),
    br(),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Recta de Regresión (IC 95%)"),
        card_body(plotOutput("grafico_regresion", height = "360px"))
      ),
      card(
        card_header("Residuos vs. Valores Ajustados"),
        card_body(plotOutput("grafico_residuos", height = "360px"))
      )
    ),
    br(),
    card(
      card_header("Ecuación y Coeficientes Estimados"),
      card_body(
        uiOutput("ecuacion_regresion"),
        tableOutput("tabla_coeficientes")
      )
    )
  )
)

# ==============================================================================
# LÓGICA DEL SERVIDOR (SERVER)
# ==============================================================================
server <- function(input, output, session) {

  # Estado del archivo importado por el usuario (permite limpiar/cambiar)
  archivo_cargado <- reactiveVal(NULL)

  observeEvent(input$archivo_usuario, {
    req(input$archivo_usuario)
    ext <- tolower(tools::file_ext(input$archivo_usuario$name))
    hojas <- if (ext %in% c("xlsx", "xls")) {
      tryCatch(readxl::excel_sheets(input$archivo_usuario$datapath), error = function(e) character(0))
    } else {
      character(0)
    }
    archivo_cargado(list(
      name = input$archivo_usuario$name,
      datapath = input$archivo_usuario$datapath,
      ext = ext,
      hojas = hojas
    ))
  })

  observeEvent(input$limpiar_archivo, {
    archivo_cargado(NULL)
  })

  output$ui_opciones_archivo <- renderUI({
    info <- archivo_cargado()
    req(!is.null(info))
    if (info$ext %in% c("xlsx", "xls")) {
      if (length(info$hojas) > 1) {
        selectInput("hoja_excel", "Hoja del libro Excel:", choices = info$hojas, selected = info$hojas[1])
      } else {
        tags$div(style = "font-size:0.8rem; color:#2F547E; margin-bottom:8px;", paste0("Hoja cargada: ", info$hojas[1]))
      }
    } else {
      radioButtons(
        "sep_csv",
        "Separador CSV:",
        choices = c("Coma (,)" = ",", "Punto y coma (;)" = ";", "Tab" = "\t"),
        selected = ",",
        inline = TRUE
      )
    }
  })

  output$ui_btn_limpiar_archivo <- renderUI({
    req(!is.null(archivo_cargado()))
    actionButton(
      "limpiar_archivo",
      "Quitar archivo cargado",
      icon = icon("rotate-left"),
      class = "btn-sm btn-outline-danger w-100 mt-1"
    )
  })

  # 1. Dataset reactivo activo (prioriza archivo importado por el usuario)
  datos_activos <- reactive({
    info <- archivo_cargado()
    if (!is.null(info)) {
      if (info$ext %in% c("xlsx", "xls")) {
        hoja <- if (!is.null(input$hoja_excel) && input$hoja_excel %in% info$hojas) input$hoja_excel else 1
        df <- tryCatch(
          as.data.frame(readxl::read_excel(info$datapath, sheet = hoja), stringsAsFactors = FALSE),
          error = function(e) NULL
        )
      } else {
        sep_val <- if (!is.null(input$sep_csv)) input$sep_csv else ","
        df <- tryCatch(
          read.csv(info$datapath, sep = sep_val, stringsAsFactors = FALSE, check.names = TRUE, fileEncoding = "UTF-8"),
          error = function(e) {
            tryCatch(read.csv(info$datapath, sep = sep_val, stringsAsFactors = FALSE, check.names = TRUE), error = function(e2) NULL)
          }
        )
      }
      validate(need(!is.null(df) && nrow(df) > 0 && ncol(df) > 0, "No se pudo leer el archivo. Verifica que sea un Excel (.xlsx) o CSV válido."))
      return(df)
    }

    if (input$fuente_publica == "latam") DATA_LATAM else DATA_MUNDO
  })

  cols_numericas <- reactive({
    df <- datos_activos()
    names(df)[vapply(df, is.numeric, logical(1))]
  })

  cols_categoricas <- reactive({
    df <- datos_activos()
    cats <- names(df)[vapply(df, function(v) is.character(v) || is.factor(v), logical(1))]
    cats[vapply(cats, function(col) {
      u <- length(unique(na.omit(df[[col]])))
      u >= 2 && u <= 15
    }, logical(1))]
  })

  cols_binarias <- reactive({
    df <- datos_activos()
    cats <- cols_categoricas()
    cats[vapply(cats, function(col) length(unique(na.omit(df[[col]]))) == 2, logical(1))]
  })

  # Sincronizar selectores al cambiar de archivo o dataset
  observeEvent(datos_activos(), {
    df <- datos_activos()
    nums <- cols_numericas()
    cats <- cols_categoricas()
    bins <- cols_binarias()

    def_y <- if ("Esperanza_Vida" %in% nums) "Esperanza_Vida" else if (length(nums) >= 1) nums[1] else character(0)
    def_x <- if ("Acceso_Internet_Pct" %in% nums) "Acceso_Internet_Pct" else if (length(nums) >= 2) nums[2] else def_y
    def_cat1 <- if ("Region" %in% cats) "Region" else if ("Pais" %in% cats) "Pais" else if (length(cats) > 0) cats[1] else character(0)
    def_cat2 <- if ("Grupo_Economico" %in% cats) "Grupo_Economico" else if ("Periodo" %in% cats) "Periodo" else if (length(cats) >= 2) cats[2] else def_cat1
    def_bin <- if ("Grupo_Economico" %in% bins) "Grupo_Economico" else if ("Periodo" %in% bins) "Periodo" else if (length(bins) > 0) bins[1] else character(0)

    updateSelectInput(session, "vis_num_x", choices = nums, selected = def_y)
    updateSelectInput(session, "vis_scatter_x", choices = nums, selected = def_x)
    updateSelectInput(session, "vis_num_y", choices = nums, selected = def_y)
    updateSelectInput(session, "vis_cat_x", choices = cats, selected = def_cat1)
    updateSelectInput(session, "vis_hist_grp", choices = c("Sin agrupación" = "ninguno", cats), selected = "ninguno")
    updateSelectInput(session, "vis_box_grp", choices = cats, selected = if (length(def_bin) > 0) def_bin else def_cat1)
    updateSelectInput(session, "vis_bar_grp", choices = c("Sin subdivisión" = "ninguno", cats), selected = "ninguno")
    updateSelectInput(session, "vis_color_scatter", choices = c("Ninguno" = "ninguno", cats), selected = if (length(def_bin) > 0) def_bin else "ninguno")

    updateSelectInput(session, "hip_num", choices = nums, selected = def_y)
    updateSelectInput(session, "hip_grupo", choices = bins, selected = def_bin)
    updateSelectInput(session, "hip_cat1", choices = cats, selected = def_cat1)
    updateSelectInput(session, "hip_cat2", choices = cats, selected = def_cat2)
    if (length(def_y) > 0 && def_y %in% names(df)) {
      mu_sug <- round(mean(df[[def_y]], na.rm = TRUE) - 1.5, 1)
      updateNumericInput(session, "hip_mu0", value = mu_sug)
    }

    updateSelectInput(session, "reg_y", choices = nums, selected = def_y)
    updateSelectInput(session, "reg_x", choices = nums, selected = def_x)
    if (length(def_x) > 0 && def_x %in% names(df)) {
      updateNumericInput(session, "reg_nuevo_x", value = round(mean(df[[def_x]], na.rm = TRUE), 1))
    }
  }, ignoreInit = TRUE)

  # Badge de fuente activa en sidebar
  output$badge_fuente_activa <- renderUI({
    df <- datos_activos()
    info <- archivo_cargado()
    if (!is.null(info)) {
      hoja_txt <- if (info$ext %in% c("xlsx", "xls") && !is.null(input$hoja_excel)) paste0(" · Hoja: ", input$hoja_excel) else ""
      div(
        style = "background:#FDF2F2; border:1px solid #F1C4C4; border-left:4px solid #7A0000; border-radius:8px; padding:9px 11px; font-size:0.82rem; color:#540000;",
        tags$strong("Documento importado:"), tags$br(),
        paste0(info$name, hoja_txt), tags$br(),
        tags$span(style = "color:#475569;", sprintf("%d filas × %d columnas", nrow(df), ncol(df)))
      )
    } else {
      nombre_pub <- if (input$fuente_publica == "latam") "Banco Mundial — América Latina" else "Banco Mundial — Países"
      div(
        style = "background:#EBF1F8; border:1px solid #C8D7EA; border-left:4px solid #2F547E; border-radius:8px; padding:9px 11px; font-size:0.82rem; color:#1B3554;",
        tags$strong("Datos públicos activos:"), tags$br(),
        nombre_pub, tags$br(),
        tags$span(style = "color:#475569;", sprintf("%d filas × %d columnas", nrow(df), ncol(df)))
      )
    }
  })

  # Descarga del Excel real de ejemplo (multi-hoja)
  output$descargar_excel_ejemplo <- downloadHandler(
    filename = function() "datos_reales_banco_mundial.xlsx",
    content = function(file) {
      writexl::write_xlsx(
        list(Paises_Mundo = DATA_MUNDO, Latinoamerica_2005_2023 = DATA_LATAM),
        path = file
      )
    }
  )

  # Exportar dataset activo en CSV
  output$descargar_csv_activo <- downloadHandler(
    filename = function() {
      paste0("datos_exportados_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(datos_activos(), file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  # ----------------------------------------------------------------------------
  # KPIs e Inicio
  # ----------------------------------------------------------------------------
  output$kpi_filas <- renderText(format(nrow(datos_activos()), big.mark = ","))
  output$kpi_cols <- renderText(as.character(ncol(datos_activos())))
  output$kpi_tipos <- renderText({
    df <- datos_activos()
    n_num <- sum(vapply(df, is.numeric, logical(1)))
    paste0(n_num, " / ", ncol(df) - n_num)
  })
  output$kpi_completitud <- renderText({
    df <- datos_activos()
    tot <- nrow(df) * ncol(df)
    pct <- if (tot > 0) 100 * (1 - sum(is.na(df)) / tot) else 100
    paste0(round(pct, 1), "%")
  })

  output$info_dataset_activa <- renderUI({
    info <- archivo_cargado()
    if (!is.null(info)) {
      hoja_txt <- if (info$ext %in% c("xlsx", "xls") && !is.null(input$hoja_excel)) paste0(" (hoja '", input$hoja_excel, "')") else ""
      tagList(
        tags$h5(paste0("Archivo cargado: ", info$name, hoja_txt), style = "color:#7A0000; font-weight:700; margin-bottom:6px;"),
        tags$p("Los datos fueron importados directamente desde tu equipo. Todas las pestañas (tabla, gráficos, pruebas de hipótesis y regresión lineal) ya trabajan sobre estas columnas.", style = "color:#334155; font-size:0.93rem;")
      )
    } else if (input$fuente_publica == "latam") {
      tagList(
        tags$h5("América Latina 2005–2023 — Banco Mundial (Datos Reales)", style = "color:#1B3554; font-weight:700; margin-bottom:6px;"),
        tags$p("Serie histórica oficial obtenida de la API pública World Bank Open Data (api.worldbank.org) para 12 países latinoamericanos (Venezuela, Colombia, Brasil, Argentina, Chile, México, Perú, Ecuador, Uruguay, Costa Rica, Panamá y República Dominicana). Incluye esperanza de vida, acceso a internet, mortalidad infantil, urbanización y acceso eléctrico.", style = "color:#334155; font-size:0.93rem;")
      )
    } else {
      tagList(
        tags$h5("Indicadores de Desarrollo Mundial — Banco Mundial (Datos Reales)", style = "color:#1B3554; font-weight:700; margin-bottom:6px;"),
        tags$p("Datos reales verificables de 183 países obtenidos directamente de World Bank Open Data (api.worldbank.org). Contiene región, clasificación de ingreso, esperanza de vida al nacer (años), PIB per cápita (USD), porcentaje de acceso a internet, mortalidad infantil (por cada 1.000 nacidos), población urbana (%) y población total (millones).", style = "color:#334155; font-size:0.93rem;")
      )
    }
  })

  output$preview_inicio <- renderTable({
    head(datos_activos(), 7)
  }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "xs", width = "100%")

  # ----------------------------------------------------------------------------
  # Datos y Estadísticos
  # ----------------------------------------------------------------------------
  output$tabla_datos <- renderDT({
    datatable(
      datos_activos(),
      filter = "top",
      rownames = FALSE,
      options = list(
        pageLength = 8,
        lengthMenu = c(8, 15, 30, 50),
        scrollX = TRUE,
        language = list(
          search = "Buscar:",
          lengthMenu = "Mostrar _MENU_ registros",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    )
  })

  output$tabla_resumen_num <- renderTable({
    calcular_resumen_numerico(datos_activos())
  }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "s", width = "100%")

  output$tabla_resumen_cat <- renderTable({
    calcular_resumen_categorico(datos_activos())
  }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "s", width = "100%")

  # ----------------------------------------------------------------------------
  # Gráficos
  # ----------------------------------------------------------------------------
  objeto_grafico_vis <- reactive({
    df <- datos_activos()
    tipo <- input$tipo_grafico

    if (tipo == "hist") {
      req(input$vis_num_x, input$vis_num_x %in% names(df), is.numeric(df[[input$vis_num_x]]))
      bins <- input$vis_bins
      grp <- input$vis_hist_grp

      if (!is.null(grp) && grp != "ninguno" && grp %in% names(df)) {
        ggplot(df, aes(x = .data[[input$vis_num_x]], fill = .data[[grp]])) +
          geom_histogram(aes(y = after_stat(density)), bins = bins, alpha = 0.45, position = "identity", color = "#FFFFFF") +
          geom_density(aes(color = .data[[grp]]), linewidth = 1.15, fill = NA) +
          scale_fill_manual(values = PALETA_STATLAB) +
          scale_color_manual(values = PALETA_STATLAB) +
          labs(
            title = paste0("Distribución de ", input$vis_num_x, " según ", grp),
            subtitle = paste0("Histograma de densidad (", bins, " intervalos) y curvas por grupo"),
            x = input$vis_num_x, y = "Densidad", fill = grp, color = grp
          ) +
          tema_statlab()
      } else {
        m_val <- mean(df[[input$vis_num_x]], na.rm = TRUE)
        med_val <- median(df[[input$vis_num_x]], na.rm = TRUE)
        ggplot(df, aes(x = .data[[input$vis_num_x]])) +
          geom_histogram(aes(y = after_stat(density)), bins = bins, fill = "#2F547E", color = "#FFFFFF", alpha = 0.84) +
          geom_density(color = "#7A0000", linewidth = 1.25) +
          geom_vline(xintercept = m_val, color = "#7A0000", linetype = "dashed", linewidth = 1) +
          geom_vline(xintercept = med_val, color = "#1B3554", linetype = "dotted", linewidth = 1) +
          labs(
            title = paste0("Distribución de ", input$vis_num_x),
            subtitle = sprintf("Media = %.2f (línea vinotinto) | Mediana = %.2f (línea punteada)", m_val, med_val),
            x = input$vis_num_x, y = "Densidad"
          ) +
          tema_statlab()
      }

    } else if (tipo == "box") {
      req(input$vis_num_x, input$vis_box_grp, input$vis_num_x %in% names(df), input$vis_box_grp %in% names(df))
      p <- ggplot(df, aes(x = factor(.data[[input$vis_box_grp]]), y = .data[[input$vis_num_x]], fill = factor(.data[[input$vis_box_grp]]))) +
        geom_boxplot(alpha = 0.80, outlier.color = "#7A0000", outlier.size = 2.2, width = 0.52) +
        scale_fill_manual(values = PALETA_STATLAB) +
        labs(
          title = paste0("Comparación de ", input$vis_num_x, " por ", input$vis_box_grp),
          subtitle = "Mediana, cuartiles (Q1–Q3) y valores atípicos",
          x = input$vis_box_grp, y = input$vis_num_x
        ) +
        tema_statlab() +
        theme(legend.position = "none", axis.text.x = element_text(angle = if (length(unique(df[[input$vis_box_grp]])) > 4) 18 else 0, hjust = if (length(unique(df[[input$vis_box_grp]])) > 4) 1 else 0.5))

      if (isTRUE(input$vis_puntos)) {
        p <- p + geom_jitter(width = 0.14, alpha = 0.35, color = "#0F172A", size = 1.6)
      }
      p

    } else if (tipo == "scatter") {
      req(input$vis_scatter_x, input$vis_num_y, input$vis_scatter_x %in% names(df), input$vis_num_y %in% names(df))
      cgrp <- input$vis_color_scatter
      r_val <- cor(df[[input$vis_scatter_x]], df[[input$vis_num_y]], use = "complete.obs")

      if (!is.null(cgrp) && cgrp != "ninguno" && cgrp %in% names(df)) {
        p <- ggplot(df, aes(x = .data[[input$vis_scatter_x]], y = .data[[input$vis_num_y]], color = .data[[cgrp]])) +
          geom_point(alpha = 0.78, size = 2.6) +
          scale_color_manual(values = PALETA_STATLAB) +
          labs(color = cgrp)
      } else {
        p <- ggplot(df, aes(x = .data[[input$vis_scatter_x]], y = .data[[input$vis_num_y]])) +
          geom_point(color = "#2F547E", alpha = 0.76, size = 2.6)
      }

      if (isTRUE(input$vis_tendencia)) {
        p <- p + geom_smooth(
          method = "lm", formula = y ~ x, se = TRUE,
          color = "#7A0000", fill = "#F5D0D0", linewidth = 1.15,
          inherit.aes = FALSE,
          mapping = aes(x = .data[[input$vis_scatter_x]], y = .data[[input$vis_num_y]])
        )
      }

      p +
        labs(
          title = paste0(input$vis_num_y, " vs. ", input$vis_scatter_x),
          subtitle = sprintf("Correlación de Pearson r = %.3f (R² = %.1f%%)", r_val, 100 * r_val^2),
          x = input$vis_scatter_x, y = input$vis_num_y
        ) +
        tema_statlab()

    } else {
      req(input$vis_cat_x, input$vis_cat_x %in% names(df))
      sub_grp <- input$vis_bar_grp
      if (!is.null(sub_grp) && sub_grp != "ninguno" && sub_grp %in% names(df) && sub_grp != input$vis_cat_x) {
        ggplot(df, aes(x = .data[[input$vis_cat_x]], fill = .data[[sub_grp]])) +
          geom_bar(position = "dodge", alpha = 0.90) +
          scale_fill_manual(values = PALETA_STATLAB) +
          labs(
            title = paste0("Frecuencia de ", input$vis_cat_x, " por ", sub_grp),
            x = input$vis_cat_x, y = "Cantidad", fill = sub_grp
          ) +
          tema_statlab() +
          theme(axis.text.x = element_text(angle = 18, hjust = 1))
      } else {
        df_cnt <- df %>% count(.data[[input$vis_cat_x]], name = "Conteo")
        names(df_cnt)[1] <- "Cat"
        p <- ggplot(df_cnt, aes(x = reorder(Cat, -Conteo), y = Conteo, fill = Cat)) +
          geom_col(width = 0.60, alpha = 0.92) +
          scale_fill_manual(values = PALETA_STATLAB) +
          labs(
            title = paste0("Conteo por categoría — ", input$vis_cat_x),
            subtitle = paste0("Observaciones válidas: ", sum(df_cnt$Conteo)),
            x = input$vis_cat_x, y = "Cantidad"
          ) +
          tema_statlab() +
          theme(legend.position = "none", axis.text.x = element_text(angle = if (nrow(df_cnt) > 4) 18 else 0, hjust = if (nrow(df_cnt) > 4) 1 else 0.5))
        if (isTRUE(input$vis_etiquetas)) {
          p <- p + geom_text(aes(label = Conteo), vjust = -0.45, fontface = "bold", color = "#1E293B", size = 4) +
            expand_limits(y = max(df_cnt$Conteo) * 1.12)
        }
        p
      }
    }
  })

  output$grafico_principal <- renderPlot({
    objeto_grafico_vis()
  }, res = 110)

  output$nota_grafico <- renderUI({
    df <- datos_activos()
    tipo <- input$tipo_grafico
    texto <- ""
    if (tipo == "hist" && !is.null(input$vis_num_x) && input$vis_num_x %in% names(df)) {
      x <- na.omit(df[[input$vis_num_x]])
      texto <- sprintf("Resumen: Media = %.2f | Mediana = %.2f | DE = %.2f | Rango = [%.2f, %.2f] (n = %d).", mean(x), median(x), sd(x), min(x), max(x), length(x))
    } else if (tipo == "scatter" && !is.null(input$vis_scatter_x) && !is.null(input$vis_num_y) &&
               input$vis_scatter_x %in% names(df) && input$vis_num_y %in% names(df)) {
      r_val <- cor(df[[input$vis_scatter_x]], df[[input$vis_num_y]], use = "complete.obs")
      texto <- sprintf("Correlación lineal de Pearson entre %s y %s: r = %.3f (R² = %.1f%%).", input$vis_scatter_x, input$vis_num_y, r_val, 100 * r_val^2)
    } else if (tipo == "box" && !is.null(input$vis_num_x) && !is.null(input$vis_box_grp) &&
               input$vis_num_x %in% names(df) && input$vis_box_grp %in% names(df)) {
      res <- df %>%
        group_by(.data[[input$vis_box_grp]]) %>%
        summarise(media = mean(.data[[input$vis_num_x]], na.rm = TRUE), .groups = "drop") %>%
        arrange(desc(media))
      texto <- sprintf("Media más alta: %s (%.2f) | Media más baja: %s (%.2f).", res[[1]][1], res$media[1], res[[1]][nrow(res)], res$media[nrow(res)])
    } else if (tipo == "bar" && !is.null(input$vis_cat_x) && input$vis_cat_x %in% names(df)) {
      tb <- sort(table(df[[input$vis_cat_x]]), decreasing = TRUE)
      texto <- sprintf("Categoría más frecuente: %s con %d registros (%.1f%%).", names(tb)[1], as.integer(tb[1]), 100 * as.integer(tb[1]) / sum(tb))
    }
    if (nzchar(texto)) div(class = "insight-note", texto)
  })

  output$descargar_grafico <- downloadHandler(
    filename = function() paste0("grafico_", input$tipo_grafico, "_", Sys.Date(), ".png"),
    content = function(file) ggsave(file, plot = objeto_grafico_vis(), width = 10, height = 6, dpi = 180, bg = "#FFFFFF")
  )

  # ----------------------------------------------------------------------------
  # Pruebas de Hipótesis
  # ----------------------------------------------------------------------------
  resultado_hipotesis <- reactive({
    df <- datos_activos()
    alpha <- as.numeric(input$alpha_nivel)
    tipo <- input$tipo_prueba

    if (tipo == "t_una") {
      req(input$hip_num, input$hip_num %in% names(df), !is.null(input$hip_mu0), is.finite(input$hip_mu0))
      alt <- input$hip_alternativa
      x <- na.omit(df[[input$hip_num]])
      tst <- t.test(x, mu = input$hip_mu0, alternative = alt, conf.level = 1 - alpha)
      simb <- switch(alt, two.sided = "≠", less = "<", greater = ">")
      rechaza <- tst$p.value < alpha
      list(
        tipo = tipo, rechaza = rechaza,
        h0 = sprintf("H₀: μ = %.2f", input$hip_mu0),
        h1 = sprintf("H₁: μ %s %.2f", simb, input$hip_mu0),
        estadistico = unname(tst$statistic), df_val = unname(tst$parameter),
        pval = tst$p.value, alpha = alpha, alt = alt,
        resumen = data.frame(
          Indicador = c("Variable", "Tamaño muestral (n)", "Media muestral", "Valor μ₀", "Estadístico t", "Grados de libertad", "p-valor", paste0("IC ", round((1 - alpha) * 100), "%")),
          Valor = c(input$hip_num, as.character(length(x)), sprintf("%.3f", mean(x)), sprintf("%.3f", input$hip_mu0), sprintf("%.4f", unname(tst$statistic)), sprintf("%.1f", unname(tst$parameter)), fmt_pval(tst$p.value), sprintf("[%.3f, %.3f]", tst$conf.int[1], tst$conf.int[2])),
          stringsAsFactors = FALSE
        ),
        conclusion = if (rechaza) {
          sprintf("Con α = %.2f (p = %s), se rechaza H₀: la media de '%s' (%.2f) difiere significativamente de %.2f.", alpha, fmt_pval(tst$p.value), input$hip_num, mean(x), input$hip_mu0)
        } else {
          sprintf("Con α = %.2f (p = %s), no se rechaza H₀: la media observada (%.2f) no difiere significativamente de %.2f.", alpha, fmt_pval(tst$p.value), mean(x), input$hip_mu0)
        }
      )

    } else if (tipo == "t_dos") {
      req(input$hip_num, input$hip_grupo, input$hip_num %in% names(df), input$hip_grupo %in% names(df))
      alt <- input$hip_alternativa
      sub_df <- df[!is.na(df[[input$hip_num]]) & !is.na(df[[input$hip_grupo]]), ]
      grupos <- unique(sub_df[[input$hip_grupo]])
      validate(need(length(grupos) == 2, "La variable de agrupación debe tener exactamente 2 grupos."))
      f_test <- as.formula(paste0("`", input$hip_num, "` ~ `", input$hip_grupo, "`"))
      tst <- t.test(f_test, data = sub_df, alternative = alt, conf.level = 1 - alpha)
      simb <- switch(alt, two.sided = "≠", less = "<", greater = ">")
      rechaza <- tst$p.value < alpha
      g_names <- sub("mean in group ", "", names(tst$estimate))
      list(
        tipo = tipo, rechaza = rechaza,
        h0 = sprintf("H₀: μ(%s) = μ(%s)", g_names[1], g_names[2]),
        h1 = sprintf("H₁: μ(%s) %s μ(%s)", g_names[1], simb, g_names[2]),
        estadistico = unname(tst$statistic), df_val = unname(tst$parameter),
        pval = tst$p.value, alpha = alpha, alt = alt,
        resumen = data.frame(
          Indicador = c("Variable numérica", "Agrupación", paste0("Media (", g_names[1], ")"), paste0("Media (", g_names[2], ")"), "Diferencia", "Estadístico t (Welch)", "Grados de libertad", "p-valor", paste0("IC ", round((1 - alpha) * 100), "% diferencia")),
          Valor = c(input$hip_num, input$hip_grupo, sprintf("%.2f", unname(tst$estimate[1])), sprintf("%.2f", unname(tst$estimate[2])), sprintf("%.2f", unname(tst$estimate[1] - tst$estimate[2])), sprintf("%.3f", unname(tst$statistic)), sprintf("%.1f", unname(tst$parameter)), fmt_pval(tst$p.value), sprintf("[%.2f, %.2f]", tst$conf.int[1], tst$conf.int[2])),
          stringsAsFactors = FALSE
        ),
        conclusion = if (rechaza) {
          sprintf("Con α = %.2f (p = %s), se rechaza H₀: hay una diferencia estadísticamente significativa en '%s' entre %s (%.2f) y %s (%.2f).", alpha, fmt_pval(tst$p.value), input$hip_num, g_names[1], tst$estimate[1], g_names[2], tst$estimate[2])
        } else {
          sprintf("Con α = %.2f (p = %s), no se rechaza H₀: no hay diferencia estadísticamente significativa entre %s y %s.", alpha, fmt_pval(tst$p.value), g_names[1], g_names[2])
        }
      )

    } else if (tipo == "shapiro") {
      req(input$hip_num, input$hip_num %in% names(df))
      x <- na.omit(df[[input$hip_num]])
      validate(need(length(x) >= 3 && length(x) <= 5000, "Shapiro-Wilk requiere entre 3 y 5000 registros."))
      tst <- shapiro.test(x)
      rechaza <- tst$p.value < alpha
      list(
        tipo = tipo, rechaza = rechaza,
        h0 = paste0("H₀: '", input$hip_num, "' sigue una distribución Normal"),
        h1 = paste0("H₁: '", input$hip_num, "' NO sigue una distribución Normal"),
        estadistico = unname(tst$statistic), pval = tst$p.value, alpha = alpha,
        x_vals = x, var_name = input$hip_num,
        resumen = data.frame(
          Indicador = c("Variable", "Tamaño muestral (n)", "Estadístico W", "p-valor", "Nivel α"),
          Valor = c(input$hip_num, as.character(length(x)), sprintf("%.4f", unname(tst$statistic)), fmt_pval(tst$p.value), sprintf("%.2f", alpha)),
          stringsAsFactors = FALSE
        ),
        conclusion = if (rechaza) {
          sprintf("Con α = %.2f (p = %s), se rechaza el supuesto de normalidad para '%s'.", alpha, fmt_pval(tst$p.value), input$hip_num)
        } else {
          sprintf("Con α = %.2f (p = %s), no se rechaza H₀: la distribución de '%s' es compatible con normalidad.", alpha, fmt_pval(tst$p.value), input$hip_num)
        }
      )

    } else {
      req(input$hip_cat1, input$hip_cat2, input$hip_cat1 %in% names(df), input$hip_cat2 %in% names(df))
      validate(need(input$hip_cat1 != input$hip_cat2, "Elige dos variables categóricas distintas."))
      tbl <- table(df[[input$hip_cat1]], df[[input$hip_cat2]])
      tst <- suppressWarnings(chisq.test(tbl))
      rechaza <- tst$p.value < alpha
      list(
        tipo = tipo, rechaza = rechaza,
        h0 = paste0("H₀: '", input$hip_cat1, "' y '", input$hip_cat2, "' son independientes"),
        h1 = paste0("H₁: Existe relación entre '", input$hip_cat1, "' y '", input$hip_cat2, "'"),
        estadistico = unname(tst$statistic), df_val = unname(tst$parameter),
        pval = tst$p.value, alpha = alpha,
        resumen = data.frame(
          Indicador = c("Variable 1", "Variable 2", "Estadístico χ²", "Grados de libertad", "p-valor", "Nivel α"),
          Valor = c(input$hip_cat1, input$hip_cat2, sprintf("%.3f", unname(tst$statistic)), as.character(unname(tst$parameter)), fmt_pval(tst$p.value), sprintf("%.2f", alpha)),
          stringsAsFactors = FALSE
        ),
        conclusion = if (rechaza) {
          sprintf("Con α = %.2f (p = %s), se rechaza H₀: existe asociación significativa entre '%s' y '%s'.", alpha, fmt_pval(tst$p.value), input$hip_cat1, input$hip_cat2)
        } else {
          sprintf("Con α = %.2f (p = %s), no se rechaza H₀: no hay evidencia de asociación entre '%s' y '%s'.", alpha, fmt_pval(tst$p.value), input$hip_cat1, input$hip_cat2)
        }
      )
    }
  })

  output$banner_decision_hip <- renderUI({
    res <- resultado_hipotesis()
    cls <- if (res$rechaza) "decision-box decision-reject" else "decision-box decision-keep"
    etiqueta <- if (res$rechaza) "RESULTADO: SE RECHAZA H₀" else "RESULTADO: NO SE RECHAZA H₀"
    div(
      class = cls,
      div(class = "decision-title", etiqueta),
      div(class = "decision-meta", tags$strong(res$h0), "   |   ", tags$strong(res$h1), "   |   ", tags$strong(paste0("p-valor = ", fmt_pval(res$pval)))),
      div(style = "font-size: 0.93rem;", res$conclusion)
    )
  })

  output$grafico_hipotesis <- renderPlot({
    res <- resultado_hipotesis()
    if (res$tipo %in% c("t_una", "t_dos")) {
      titulo <- if (res$tipo == "t_una") "Prueba t de Una Muestra — Región Crítica" else "Prueba t de Dos Muestras (Welch) — Región Crítica"
      graficar_distribucion_t(res$estadistico, res$df_val, res$alpha, res$alt, titulo)
    } else if (res$tipo == "shapiro") {
      graficar_qq_normal(res$x_vals, res$var_name)
    } else {
      graficar_distribucion_chisq(res$estadistico, res$df_val, res$alpha)
    }
  }, res = 110)

  output$tabla_hipotesis <- renderTable({
    resultado_hipotesis()$resumen
  }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "s", width = "100%")

  output$nota_hipotesis <- renderUI({
    res <- resultado_hipotesis()
    div(
      class = "insight-note",
      sprintf("Criterio: si p-valor (%s) < α (%.2f), el estadístico cae en la zona de rechazo y se rechaza H₀.", fmt_pval(res$pval), res$alpha)
    )
  })

  # ----------------------------------------------------------------------------
  # Regresión Lineal
  # ----------------------------------------------------------------------------
  modelo_lm <- reactive({
    df <- datos_activos()
    req(input$reg_y, input$reg_x, input$reg_y %in% names(df), input$reg_x %in% names(df))
    validate(need(input$reg_y != input$reg_x, "Elige dos variables numéricas distintas para X y Y."))
    f_lm <- as.formula(paste0("`", input$reg_y, "` ~ `", input$reg_x, "`"))
    lm(f_lm, data = df)
  })

  output$caja_prediccion_live <- renderUI({
    mod <- modelo_lm()
    req(!is.null(input$reg_nuevo_x), is.finite(input$reg_nuevo_x))
    nd <- data.frame(x = input$reg_nuevo_x)
    names(nd) <- input$reg_x
    pred <- predict(mod, newdata = nd, interval = "prediction", level = 0.95)
    div(
      class = "prediction-result",
      layout_columns(
        col_widths = c(5, 7),
        div(
          tags$div(style = "font-size:0.84rem; color:#475569; font-weight:600;", paste0("Valor estimado de ", input$reg_y, ":")),
          div(class = "prediction-value", sprintf("%.2f", pred[1, "fit"]))
        ),
        div(
          style = "font-size:0.9rem; color:#334155; padding-top:4px;",
          tags$strong("Intervalo de predicción (95%): "),
          sprintf("[%.2f , %.2f]", pred[1, "lwr"], pred[1, "upr"]),
          tags$br(),
          sprintf("Estimación obtenida para %s = %.2f.", input$reg_x, input$reg_nuevo_x)
        )
      )
    )
  })

  output$kpi_r2 <- renderText(paste0(round(100 * summary(modelo_lm())$r.squared, 1), "%"))
  output$kpi_cor <- renderText({
    df <- datos_activos()
    req(input$reg_x, input$reg_y, input$reg_x %in% names(df), input$reg_y %in% names(df))
    sprintf("%.3f", cor(df[[input$reg_x]], df[[input$reg_y]], use = "complete.obs"))
  })
  output$kpi_rmse <- renderText(sprintf("%.3f", sqrt(mean(residuals(modelo_lm())^2))))
  output$kpi_fpval <- renderText({
    s <- summary(modelo_lm())
    fstat <- s$fstatistic
    fmt_pval(unname(pf(fstat[1], fstat[2], fstat[3], lower.tail = FALSE)))
  })

  output$grafico_regresion <- renderPlot({
    df <- datos_activos()
    mod <- modelo_lm()
    req(input$reg_x, input$reg_y, input$reg_x %in% names(df), input$reg_y %in% names(df))

    p <- ggplot(df, aes(x = .data[[input$reg_x]], y = .data[[input$reg_y]])) +
      geom_point(color = "#2F547E", alpha = 0.74, size = 2.4) +
      geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "#7A0000", fill = "#F5D0D0", linewidth = 1.2) +
      labs(
        title = paste0(input$reg_y, " vs. ", input$reg_x),
        subtitle = sprintf("Ajuste por mínimos cuadrados | R² = %.3f", summary(mod)$r.squared),
        x = input$reg_x, y = input$reg_y
      ) +
      tema_statlab()

    if (!is.null(input$reg_nuevo_x) && is.finite(input$reg_nuevo_x)) {
      nd <- data.frame(x = input$reg_nuevo_x)
      names(nd) <- input$reg_x
      y_hat <- as.numeric(predict(mod, newdata = nd))
      p <- p +
        geom_point(
          data = data.frame(px = input$reg_nuevo_x, py = y_hat),
          aes(x = px, y = py), inherit.aes = FALSE,
          color = "#7A0000", size = 4.4, shape = 18
        ) +
        annotate(
          "label", x = input$reg_nuevo_x, y = y_hat,
          label = sprintf("Est: %.2f", y_hat),
          vjust = -0.8, fill = "#7A0000", color = "#FFFFFF", fontface = "bold", size = 3.5
        )
    }
    p
  }, res = 110)

  output$grafico_residuos <- renderPlot({
    mod <- modelo_lm()
    df_res <- data.frame(Ajustados = fitted(mod), Residuos = residuals(mod))
    ggplot(df_res, aes(x = Ajustados, y = Residuos)) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "#7A0000", linewidth = 0.9) +
      geom_point(color = "#2F547E", alpha = 0.76, size = 2.3) +
      geom_smooth(method = "loess", se = FALSE, color = "#7A0000", linewidth = 1, formula = y ~ x) +
      labs(
        title = "Residuos vs. Valores Ajustados",
        subtitle = "Verificación de linealidad y dispersión alrededor de cero",
        x = "Valores ajustados (Ŷ)",
        y = "Residuos (Y - Ŷ)"
      ) +
      tema_statlab()
  }, res = 110)

  output$ecuacion_regresion <- renderUI({
    co <- coef(modelo_lm())
    b0 <- co[1]
    b1 <- co[2]
    signo <- if (b1 >= 0) "+" else "-"
    div(
      class = "equation-box",
      sprintf("Ecuación estimada:   %s = %.4f %s %.4f × %s", input$reg_y, b0, signo, abs(b1), input$reg_x)
    )
  })

  output$tabla_coeficientes <- renderTable({
    s <- summary(modelo_lm())$coefficients
    data.frame(
      Termino = c("Intercepto (β₀)", paste0("Pendiente (", input$reg_x, ")")),
      Estimacion = sprintf("%.4f", s[, 1]),
      Error_Estandar = sprintf("%.4f", s[, 2]),
      Estadistico_t = sprintf("%.3f", s[, 3]),
      p_valor = vapply(s[, 4], fmt_pval, character(1)),
      Significancia = ifelse(s[, 4] < 0.001, "*** (p < 0.001)",
                      ifelse(s[, 4] < 0.01, "** (p < 0.01)",
                      ifelse(s[, 4] < 0.05, "* (p < 0.05)", "No sig."))),
      stringsAsFactors = FALSE
    )
  }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "s", width = "100%")
}

shinyApp(ui = ui, server = server)
