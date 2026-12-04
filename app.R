# ==============================================================================
# app.R — StatLab R: Laboratorio Interactivo de Análisis Estadístico e Inferencia
# Autor: Rafael Alejandro Castellano Infante — IUNAV (Carrera: Informática)
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(ggplot2)
  library(dplyr)
  library(DT)
  library(scales)
})

source("R/helpers.R", local = TRUE)

# Cargar datasets integrados
DATA_ACADEMICO <- read.csv("data/rendimiento_academico.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
DATA_VENTAS <- read.csv("data/ventas_comercio.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")

# Columnas iniciales del dataset por defecto (para render instantáneo sin retrasos)
INIT_NUMS <- names(DATA_ACADEMICO)[vapply(DATA_ACADEMICO, is.numeric, logical(1))]
INIT_CATS <- c("Carrera", "Modalidad", "Aprobado")
INIT_BINS <- c("Modalidad", "Aprobado")

# Metadatos descriptivos por dataset
META_DATASETS <- list(
  academico = list(
    titulo = "Rendimiento Académico Universitario",
    descripcion = "Conjunto de datos de 180 estudiantes universitarios con indicadores de hábitos de estudio, porcentaje de asistencia, modalidad académica, promedio de calificaciones (escala 0–20) y calificación de proyecto final.",
    preguntas = c(
      "¿Cuál es la relación entre las horas de estudio semanales y el promedio de notas?",
      "¿Existen diferencias significativas en el promedio entre la modalidad Presencial y Semipresencial?",
      "¿El promedio de notas sigue una distribución aproximadamente normal?",
      "¿Qué nota se predice para un estudiante según sus horas de estudio?"
    )
  ),
  ventas = list(
    titulo = "Ventas y Comercio Electrónico",
    descripcion = "Registro de 200 campañas comerciales con datos de región, categoría de producto, canal de venta, inversión en marketing (USD), visitas web, ventas totales (USD) y nivel de satisfacción del cliente (1–5).",
    preguntas = c(
      "¿Cuánto aumentan las ventas en dólares por cada dólar adicional invertido en marketing?",
      "¿Hay diferencia significativa en las ventas entre Web Directa y Marketplace?",
      "¿Existe asociación estadística entre la región y la categoría de producto?",
      "¿Cuál es la venta esperada para una campaña con presupuesto específico?"
    )
  ),
  csv = list(
    titulo = "Archivo CSV Personalizado",
    descripcion = "Datos cargados dinámicamente por el usuario. StatLab R detecta automáticamente las variables numéricas y categóricas para habilitar tablas, gráficos, pruebas de hipótesis y modelos predictivos.",
    preguntas = c(
      "Explora distribuciones y valores atípicos de tus propias variables.",
      "Valida hipótesis estadísticas sobre medias, normalidad o independencia.",
      "Ajusta un modelo de regresión lineal y genera predicciones inmediatas."
    )
  )
)

# Tema Bootstrap 5 institucional (Vinotinto #7A0000 + Azul #2F547E)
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
      tags$span(" | Análisis Estadístico e Inferencia", style = "font-weight: 400; opacity: 0.88; font-size: 0.92rem;")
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
    width = 285,
    open = "desktop",
    div(
      class = "sidebar-brand-box",
      h6("Fuente de Datos Activa"),
      p("Selecciona un conjunto de datos precargado o sube tu propio archivo CSV para analizarlo en tiempo real.")
    ),
    selectInput(
      inputId = "fuente_datos",
      label = "Conjunto de datos:",
      choices = c(
        "Rendimiento Académico (180 obs.)" = "academico",
        "Ventas y E-Commerce (200 obs.)" = "ventas",
        "Subir archivo CSV propio" = "csv"
      ),
      selected = "academico"
    ),
    conditionalPanel(
      condition = "input.fuente_datos == 'csv'",
      fileInput(
        "archivo_csv",
        "Seleccionar archivo .csv:",
        accept = c("text/csv", ".csv"),
        buttonLabel = "Buscar...",
        placeholder = "Ningún archivo seleccionado"
      ),
      radioButtons(
        "sep_csv",
        "Separador:",
        choices = c("Coma (,)" = ",", "Punto y coma (;)" = ";", "Tabulador" = "\t"),
        selected = ",",
        inline = TRUE
      )
    ),
    uiOutput("badge_dimensiones"),
    hr(),
    downloadButton(
      "descargar_csv",
      "Descargar datos (CSV)",
      class = "btn-outline-primary btn-sm w-100"
    ),
    div(
      class = "sidebar-meta",
      tags$strong("Proyecto Final — R Shiny"), tags$br(),
      "Estudiante: Rafael Alejandro Castellano Infante", tags$br(),
      "Institución: IUNAV — Informática", tags$br(),
      "Tecnologías: R · Shiny · bslib · ggplot2 · DT"
    )
  ),

  # ----------------------------------------------------------------------------
  # PESTAÑA 1: INICIO Y RESUMEN EJECUTIVO
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "Inicio",
    value = "tab_inicio",
    div(
      class = "hero-banner",
      div(
        class = "hero-text",
        h2("StatLab R — Laboratorio Interactivo de Estadística Aplicada"),
        p("Aplicación web desarrollada en R Shiny para realizar análisis exploratorio de datos, visualización dinámica, contrastes de hipótesis con región crítica y modelado de regresión lineal con predicción en tiempo real."),
        div(
          class = "hero-badges",
          span(class = "hero-badge", "Reactividad en Tiempo Real"),
          span(class = "hero-badge", "Análisis Exploratorio (EDA)"),
          span(class = "hero-badge", "Pruebas de Hipótesis"),
          span(class = "hero-badge", "Regresión y Predicción"),
          span(class = "hero-badge", "Soporte CSV Propio")
        )
      ),
      div(
        class = "hero-logo-box",
        tags$img(src = "logo_iunav.png", alt = "Logo Institucional IUNAV")
      )
    ),
    layout_column_wrap(
      width = 1 / 4,
      value_box(
        title = "Observaciones",
        value = textOutput("kpi_filas"),
        showcase = icon("database"),
        theme = value_box_theme(bg = "#7A0000", fg = "#FFFFFF")
      ),
      value_box(
        title = "Variables Totales",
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
        title = "Completitud de Datos",
        value = textOutput("kpi_completitud"),
        showcase = icon("circle-check"),
        theme = value_box_theme(bg = "#5C0A0E", fg = "#FFFFFF")
      )
    ),
    br(),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Contexto del Conjunto de Datos Activo"),
        card_body(
          uiOutput("info_dataset_activa"),
          hr(),
          tags$h6("Vista rápida (primeros 6 registros):", style = "font-weight:700; color:#1B365D;"),
          div(style = "overflow-x: auto;", tableOutput("preview_inicio"))
        )
      ),
      card(
        card_header("Arquitectura y Módulos de la Aplicación"),
        card_body(
          tags$ul(
            class = "module-list",
            tags$li(tags$strong("1. Explorador de Datos: "), "Tabla interactiva con búsqueda, ordenamiento, filtros y tabla de estadísticos descriptivos completos."),
            tags$li(tags$strong("2. Visualización Interactiva: "), "Histogramas con densidad, boxplots comparativos, dispersión con recta de tendencia y barras de frecuencia exportables en PNG."),
            tags$li(tags$strong("3. Pruebas de Hipótesis: "), "Contrastes t de una y dos muestras, Shapiro-Wilk y Chi-cuadrado con gráfica de región crítica y decisión automática."),
            tags$li(tags$strong("4. Regresión y Predicción: "), "Ajuste por mínimos cuadrados (OLS), métricas R² y RMSE, diagnóstico de residuos y simulador de predicción con IC 95%.")
          )
        )
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # PESTAÑA 2: EXPLORADOR DE DATOS Y ESTADÍSTICOS DESCRIPTIVOS
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "Explorador",
    value = "tab_explorador",
    card(
      card_header("Tabla Interactiva de Registros"),
      card_body(
        DTOutput("tabla_datos")
      )
    ),
    br(),
    layout_columns(
      col_widths = c(8, 4),
      card(
        card_header("Estadísticos Descriptivos (Variables Numéricas)"),
        card_body(
          div(style = "overflow-x: auto;", tableOutput("tabla_resumen_num"))
        )
      ),
      card(
        card_header("Resumen de Variables Categóricas"),
        card_body(
          div(style = "overflow-x: auto;", tableOutput("tabla_resumen_cat"))
        )
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # PESTAÑA 3: VISUALIZACIÓN INTERACTIVA
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "Visualización",
    value = "tab_visualizacion",
    card(
      card_header("Configuración del Gráfico"),
      card_body(
        layout_columns(
          col_widths = c(3, 3, 3, 3),
          selectInput(
            "tipo_grafico",
            "Tipo de visualización:",
            choices = c(
              "Histograma + Densidad" = "hist",
              "Diagrama de Caja (Boxplot)" = "box",
              "Dispersión + Tendencia" = "scatter",
              "Gráfico de Barras" = "bar"
            ),
            selected = "hist"
          ),
          # Controles condicionales por tipo de gráfico (cero retraso / cero flicker)
          tagList(
            conditionalPanel(
              condition = "input.tipo_grafico == 'hist' || input.tipo_grafico == 'box'",
              selectInput("vis_num_x", "Variable numérica:", choices = INIT_NUMS, selected = "Promedio_Notas")
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'scatter'",
              selectInput("vis_scatter_x", "Eje X (numérica):", choices = INIT_NUMS, selected = "Horas_Estudio")
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'bar'",
              selectInput("vis_cat_x", "Variable categórica:", choices = INIT_CATS, selected = "Carrera")
            )
          ),
          tagList(
            conditionalPanel(
              condition = "input.tipo_grafico == 'hist'",
              selectInput("vis_hist_grp", "Colorear / comparar por:", choices = c("Sin agrupación" = "ninguno", INIT_CATS), selected = "ninguno")
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'box'",
              selectInput("vis_box_grp", "Agrupar por:", choices = INIT_CATS, selected = "Modalidad")
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'scatter'",
              selectInput("vis_num_y", "Eje Y (numérica):", choices = INIT_NUMS, selected = "Promedio_Notas")
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'bar'",
              selectInput("vis_bar_grp", "Subdividir color por:", choices = c("Sin subdivisión" = "ninguno", INIT_CATS), selected = "ninguno")
            )
          ),
          tagList(
            conditionalPanel(
              condition = "input.tipo_grafico == 'hist'",
              sliderInput("vis_bins", "Número de intervalos (bins):", min = 8, max = 35, value = 16, step = 1)
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'box'",
              checkboxInput("vis_puntos", "Superponer puntos individuales", value = TRUE)
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'scatter'",
              selectInput("vis_color_scatter", "Color por grupo:", choices = c("Ninguno" = "ninguno", INIT_CATS), selected = "Modalidad"),
              checkboxInput("vis_tendencia", "Mostrar línea de tendencia (OLS)", value = TRUE)
            ),
            conditionalPanel(
              condition = "input.tipo_grafico == 'bar'",
              checkboxInput("vis_etiquetas", "Mostrar etiquetas de conteo", value = TRUE)
            )
          )
        )
      )
    ),
    br(),
    card(
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Gráfico Dinámico"),
        downloadButton("descargar_grafico", "Exportar PNG", class = "btn-sm btn-primary")
      ),
      card_body(
        plotOutput("grafico_principal", height = "450px"),
        uiOutput("interpretacion_grafico")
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
      card_header("Parámetros del Contraste de Hipótesis"),
      card_body(
        layout_columns(
          col_widths = c(3, 3, 3, 3),
          selectInput(
            "tipo_prueba",
            "Prueba estadística:",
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
              selectInput("hip_num", "Variable numérica:", choices = INIT_NUMS, selected = "Promedio_Notas")
            ),
            conditionalPanel(
              condition = "input.tipo_prueba == 'chisq'",
              selectInput("hip_cat1", "Primera variable categórica:", choices = INIT_CATS, selected = "Carrera")
            )
          ),
          tagList(
            conditionalPanel(
              condition = "input.tipo_prueba == 't_dos'",
              selectInput("hip_grupo", "Variable de agrupación (2 grupos):", choices = INIT_BINS, selected = "Modalidad")
            ),
            conditionalPanel(
              condition = "input.tipo_prueba == 't_una'",
              numericInput("hip_mu0", "Valor hipotético de la media (μ₀):", value = 15.0, step = 0.5)
            ),
            conditionalPanel(
              condition = "input.tipo_prueba == 'chisq'",
              selectInput("hip_cat2", "Segunda variable categórica:", choices = INIT_CATS, selected = "Modalidad")
            ),
            conditionalPanel(
              condition = "input.tipo_prueba == 'shapiro'",
              div(style = "padding-top: 28px; color:#475569; font-size:0.86rem;", "Contrasta H₀: la muestra proviene de una distribución normal.")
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
            "Tipo de hipótesis alternativa (H₁):",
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
        card_header("Visualización de la Prueba y Región Crítica"),
        card_body(
          plotOutput("grafico_hipotesis", height = "400px")
        )
      ),
      card(
        card_header("Resumen Numérico del Contraste"),
        card_body(
          tableOutput("tabla_hipotesis"),
          uiOutput("nota_hipotesis")
        )
      )
    )
  ),

  # ----------------------------------------------------------------------------
  # PESTAÑA 5: REGRESIÓN LINEAL Y PREDICCIÓN
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "Regresión y Predicción",
    value = "tab_regresion",
    card(
      card_header("Especificación del Modelo Lineal (Mínimos Cuadrados)"),
      card_body(
        layout_columns(
          col_widths = c(4, 4, 4),
          selectInput("reg_y", "Variable dependiente (Y):", choices = INIT_NUMS, selected = "Promedio_Notas"),
          selectInput("reg_x", "Variable predictora (X):", choices = INIT_NUMS, selected = "Horas_Estudio"),
          numericInput("reg_nuevo_x", "Simular predicción para X =", value = 14.0, step = 1.0)
        ),
        uiOutput("caja_prediccion_live")
      )
    ),
    br(),
    layout_column_wrap(
      width = 1 / 4,
      value_box(
        title = "R² (Determinación)",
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
        card_header("Recta de Regresión e Intervalo de Confianza (95%)"),
        card_body(plotOutput("grafico_regresion", height = "360px"))
      ),
      card(
        card_header("Diagnóstico: Residuos vs. Valores Ajustados"),
        card_body(plotOutput("grafico_residuos", height = "360px"))
      )
    ),
    br(),
    card(
      card_header("Ecuación Estimada y Tabla de Coeficientes"),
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

  # 1. Dataset reactivo activo
  datos_activos <- reactive({
    if (input$fuente_datos == "academico") {
      return(DATA_ACADEMICO)
    } else if (input$fuente_datos == "ventas") {
      return(DATA_VENTAS)
    } else {
      req(input$archivo_csv)
      df <- tryCatch(
        read.csv(
          input$archivo_csv$datapath,
          sep = input$sep_csv,
          stringsAsFactors = FALSE,
          check.names = TRUE
        ),
        error = function(e) NULL
      )
      validate(need(!is.null(df) && nrow(df) > 0, "No se pudo leer el archivo CSV. Verifica el separador seleccionado."))
      return(df)
    }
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

  # Sincronizar selectores al cambiar dataset (sin flicker)
  observeEvent(datos_activos(), {
    df <- datos_activos()
    nums <- cols_numericas()
    cats <- cols_categoricas()
    bins <- cols_binarias()

    def_y <- if ("Promedio_Notas" %in% nums) "Promedio_Notas" else if ("Ventas_USD" %in% nums) "Ventas_USD" else nums[1]
    def_x <- if ("Horas_Estudio" %in% nums) "Horas_Estudio" else if ("Inversion_Marketing" %in% nums) "Inversion_Marketing" else nums[min(2, length(nums))]
    def_cat1 <- if (length(cats) > 0) cats[1] else character(0)
    def_cat2 <- if (length(cats) >= 2) cats[2] else def_cat1
    def_bin <- if ("Modalidad" %in% bins) "Modalidad" else if ("Canal" %in% bins) "Canal" else if (length(bins) > 0) bins[1] else character(0)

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
      mu_sug <- round(mean(df[[def_y]], na.rm = TRUE) - 0.8 * sd(df[[def_y]], na.rm = TRUE) / 2, 1)
      updateNumericInput(session, "hip_mu0", value = mu_sug)
    }

    updateSelectInput(session, "reg_y", choices = nums, selected = def_y)
    updateSelectInput(session, "reg_x", choices = nums, selected = def_x)
    if (length(def_x) > 0 && def_x %in% names(df)) {
      updateNumericInput(session, "reg_nuevo_x", value = round(mean(df[[def_x]], na.rm = TRUE), 1))
    }
  }, ignoreInit = TRUE)

  # Badge sidebar
  output$badge_dimensiones <- renderUI({
    df <- datos_activos()
    div(
      style = "background:#F1F5F9; border-radius:8px; padding:8px 10px; font-size:0.83rem; color:#1E293B;",
      tags$strong("Dimensiones actuales: "),
      sprintf("%d filas × %d columnas", nrow(df), ncol(df))
    )
  })

  # Descarga CSV activo
  output$descargar_csv <- downloadHandler(
    filename = function() {
      paste0("statlab_", input$fuente_datos, "_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(datos_activos(), file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  # ----------------------------------------------------------------------------
  # KPIs e Inicio
  # ----------------------------------------------------------------------------
  output$kpi_filas <- renderText({
    format(nrow(datos_activos()), big.mark = ",")
  })

  output$kpi_cols <- renderText({
    as.character(ncol(datos_activos()))
  })

  output$kpi_tipos <- renderText({
    df <- datos_activos()
    n_num <- sum(vapply(df, is.numeric, logical(1)))
    n_cat <- ncol(df) - n_num
    paste0(n_num, " / ", n_cat)
  })

  output$kpi_completitud <- renderText({
    df <- datos_activos()
    total_celdas <- nrow(df) * ncol(df)
    pct <- if (total_celdas > 0) 100 * (1 - sum(is.na(df)) / total_celdas) else 100
    paste0(round(pct, 1), "%")
  })

  output$info_dataset_activa <- renderUI({
    meta <- META_DATASETS[[input$fuente_datos]]
    tagList(
      tags$h5(meta$titulo, style = "color:#1B3554; font-weight:700; margin-bottom:6px;"),
      tags$p(meta$descripcion, style = "color:#334155; font-size:0.93rem;"),
      tags$strong("Preguntas de análisis sugeridas:", style = "color:#7A0000; font-size:0.9rem;"),
      tags$ul(
        style = "margin-top:6px; margin-bottom:0; color:#334155; font-size:0.89rem;",
        lapply(meta$preguntas, tags$li)
      )
    )
  })

  output$preview_inicio <- renderTable({
    head(datos_activos(), 6)
  }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "xs", width = "100%")

  # ----------------------------------------------------------------------------
  # Explorador de Datos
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
  # Visualización Interactiva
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
            title = paste0("Distribución de ", input$vis_num_x, " por ", grp),
            subtitle = paste0("Histograma de densidad (", bins, " intervalos) y curvas suavizadas comparativas"),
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
            subtitle = sprintf("Media = %.2f (línea vinotinto discontinua) | Mediana = %.2f (línea azul punteada)", m_val, med_val),
            x = input$vis_num_x, y = "Densidad"
          ) +
          tema_statlab()
      }

    } else if (tipo == "box") {
      req(input$vis_num_x, input$vis_box_grp, input$vis_num_x %in% names(df), input$vis_box_grp %in% names(df))
      p <- ggplot(df, aes(x = factor(.data[[input$vis_box_grp]]), y = .data[[input$vis_num_x]], fill = factor(.data[[input$vis_box_grp]]))) +
        geom_boxplot(alpha = 0.80, outlier.color = "#DC2626", outlier.size = 2.2, width = 0.52) +
        scale_fill_manual(values = PALETA_STATLAB) +
        labs(
          title = paste0("Comparación de ", input$vis_num_x, " según ", input$vis_box_grp),
          subtitle = "Diagrama de caja con mediana, rango intercuartílico y dispersión de observaciones",
          x = input$vis_box_grp, y = input$vis_num_x
        ) +
        tema_statlab() +
        theme(legend.position = "none")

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
          geom_point(color = "#1B365D", alpha = 0.76, size = 2.6)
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
          title = paste0("Relación entre ", input$vis_scatter_x, " y ", input$vis_num_y),
          subtitle = sprintf("Coeficiente de correlación de Pearson r = %.3f (R² = %.1f%%)", r_val, 100 * r_val^2),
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
            title = paste0("Frecuencias de ", input$vis_cat_x, " por ", sub_grp),
            x = input$vis_cat_x, y = "Frecuencia (Conteo)", fill = sub_grp
          ) +
          tema_statlab()
      } else {
        df_cnt <- df %>% count(.data[[input$vis_cat_x]], name = "Conteo")
        names(df_cnt)[1] <- "Cat"
        p <- ggplot(df_cnt, aes(x = reorder(Cat, -Conteo), y = Conteo, fill = Cat)) +
          geom_col(width = 0.60, alpha = 0.92) +
          scale_fill_manual(values = PALETA_STATLAB) +
          labs(
            title = paste0("Frecuencia por categoría — ", input$vis_cat_x),
            subtitle = paste0("Total de observaciones válidas: ", sum(df_cnt$Conteo)),
            x = input$vis_cat_x, y = "Frecuencia (Conteo)"
          ) +
          tema_statlab() +
          theme(legend.position = "none")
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

  output$interpretacion_grafico <- renderUI({
    df <- datos_activos()
    tipo <- input$tipo_grafico
    texto <- ""
    if (tipo == "hist" && !is.null(input$vis_num_x) && input$vis_num_x %in% names(df)) {
      x <- na.omit(df[[input$vis_num_x]])
      texto <- sprintf(
        "Interpretación automática: '%s' presenta una media de %.2f, mediana de %.2f y desviación estándar de %.2f (rango de %.2f a %.2f).",
        input$vis_num_x, mean(x), median(x), sd(x), min(x), max(x)
      )
    } else if (tipo == "scatter" && !is.null(input$vis_scatter_x) && !is.null(input$vis_num_y) &&
               input$vis_scatter_x %in% names(df) && input$vis_num_y %in% names(df)) {
      r_val <- cor(df[[input$vis_scatter_x]], df[[input$vis_num_y]], use = "complete.obs")
      fuerza <- if (abs(r_val) >= 0.7) "fuerte" else if (abs(r_val) >= 0.4) "moderada" else "débil"
      sentido <- if (r_val >= 0) "positiva" else "negativa"
      texto <- sprintf(
        "Interpretación automática: Se observa una correlación lineal %s y %s entre '%s' y '%s' (r = %.3f).",
        fuerza, sentido, input$vis_scatter_x, input$vis_num_y, r_val
      )
    } else if (tipo == "box" && !is.null(input$vis_num_x) && !is.null(input$vis_box_grp) &&
               input$vis_num_x %in% names(df) && input$vis_box_grp %in% names(df)) {
      res <- df %>%
        group_by(.data[[input$vis_box_grp]]) %>%
        summarise(media = mean(.data[[input$vis_num_x]], na.rm = TRUE), .groups = "drop") %>%
        arrange(desc(media))
      texto <- sprintf(
        "Interpretación automática: El grupo con mayor media en '%s' es '%s' (%.2f), frente a '%s' (%.2f).",
        input$vis_num_x, res[[1]][1], res$media[1], res[[1]][nrow(res)], res$media[nrow(res)]
      )
    } else if (tipo == "bar" && !is.null(input$vis_cat_x) && input$vis_cat_x %in% names(df)) {
      tb <- sort(table(df[[input$vis_cat_x]]), decreasing = TRUE)
      texto <- sprintf(
        "Interpretación automática: La categoría predominante en '%s' es '%s' con %d registros (%.1f%% del total).",
        input$vis_cat_x, names(tb)[1], as.integer(tb[1]), 100 * as.integer(tb[1]) / sum(tb)
      )
    }
    if (nzchar(texto)) div(class = "insight-note", texto)
  })

  output$descargar_grafico <- downloadHandler(
    filename = function() {
      paste0("statlab_grafico_", input$tipo_grafico, "_", Sys.Date(), ".png")
    },
    content = function(file) {
      ggsave(file, plot = objeto_grafico_vis(), width = 10, height = 6, dpi = 180, bg = "#FFFFFF")
    }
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
          Indicador = c("Variable analizada", "Tamaño muestral (n)", "Media muestral", "Valor hipotético (μ₀)", "Estadístico t", "Grados de libertad", "p-valor", paste0("IC ", round((1 - alpha) * 100), "%")),
          Valor = c(input$hip_num, as.character(length(x)), sprintf("%.3f", mean(x)), sprintf("%.3f", input$hip_mu0), sprintf("%.4f", unname(tst$statistic)), sprintf("%.1f", unname(tst$parameter)), fmt_pval(tst$p.value), sprintf("[%.3f, %.3f]", tst$conf.int[1], tst$conf.int[2])),
          stringsAsFactors = FALSE
        ),
        conclusion = if (rechaza) {
          sprintf("Con α = %.2f (p = %s < %.2f), existe evidencia estadística suficiente para rechazar H₀. La media real de '%s' difiere significativamente de %.2f.", alpha, fmt_pval(tst$p.value), alpha, input$hip_num, input$hip_mu0)
        } else {
          sprintf("Con α = %.2f (p = %s ≥ %.2f), no existe evidencia suficiente para rechazar H₀. La media observada (%.2f) es compatible con μ₀ = %.2f.", alpha, fmt_pval(tst$p.value), alpha, mean(x), input$hip_mu0)
        }
      )

    } else if (tipo == "t_dos") {
      req(input$hip_num, input$hip_grupo, input$hip_num %in% names(df), input$hip_grupo %in% names(df))
      alt <- input$hip_alternativa
      sub_df <- df[!is.na(df[[input$hip_num]]) & !is.na(df[[input$hip_grupo]]), ]
      grupos <- unique(sub_df[[input$hip_grupo]])
      validate(need(length(grupos) == 2, "La variable de agrupación debe tener exactamente 2 categorías."))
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
          Indicador = c("Variable numérica", "Variable de agrupación", paste0("Media (", g_names[1], ")"), paste0("Media (", g_names[2], ")"), "Diferencia de medias", "Estadístico t (Welch)", "Grados de libertad", "p-valor", paste0("IC ", round((1 - alpha) * 100), "% diferencia")),
          Valor = c(input$hip_num, input$hip_grupo, sprintf("%.3f", unname(tst$estimate[1])), sprintf("%.3f", unname(tst$estimate[2])), sprintf("%.3f", unname(tst$estimate[1] - tst$estimate[2])), sprintf("%.4f", unname(tst$statistic)), sprintf("%.1f", unname(tst$parameter)), fmt_pval(tst$p.value), sprintf("[%.3f, %.3f]", tst$conf.int[1], tst$conf.int[2])),
          stringsAsFactors = FALSE
        ),
        conclusion = if (rechaza) {
          sprintf("Con α = %.2f (p = %s), se rechaza H₀: existe una diferencia estadísticamente significativa en '%s' entre %s (%.2f) y %s (%.2f).", alpha, fmt_pval(tst$p.value), input$hip_num, g_names[1], tst$estimate[1], g_names[2], tst$estimate[2])
        } else {
          sprintf("Con α = %.2f (p = %s), no se rechaza H₀: no hay evidencia de diferencia significativa en '%s' entre %s y %s.", alpha, fmt_pval(tst$p.value), input$hip_num, g_names[1], g_names[2])
        }
      )

    } else if (tipo == "shapiro") {
      req(input$hip_num, input$hip_num %in% names(df))
      x <- na.omit(df[[input$hip_num]])
      validate(need(length(x) >= 3 && length(x) <= 5000, "Shapiro-Wilk requiere entre 3 y 5000 observaciones."))
      tst <- shapiro.test(x)
      rechaza <- tst$p.value < alpha
      list(
        tipo = tipo, rechaza = rechaza,
        h0 = paste0("H₀: '", input$hip_num, "' sigue una distribución Normal"),
        h1 = paste0("H₁: '", input$hip_num, "' NO sigue una distribución Normal"),
        estadistico = unname(tst$statistic), pval = tst$p.value, alpha = alpha,
        x_vals = x, var_name = input$hip_num,
        resumen = data.frame(
          Indicador = c("Variable evaluada", "Tamaño muestral (n)", "Estadístico W de Shapiro-Wilk", "p-valor", "Nivel α"),
          Valor = c(input$hip_num, as.character(length(x)), sprintf("%.4f", unname(tst$statistic)), fmt_pval(tst$p.value), sprintf("%.2f", alpha)),
          stringsAsFactors = FALSE
        ),
        conclusion = if (rechaza) {
          sprintf("Con α = %.2f (p = %s), se rechaza el supuesto de normalidad para '%s'.", alpha, fmt_pval(tst$p.value), input$hip_num)
        } else {
          sprintf("Con α = %.2f (p = %s), no se rechaza H₀: los datos de '%s' son estadísticamente compatibles con una distribución normal.", alpha, fmt_pval(tst$p.value), input$hip_num)
        }
      )

    } else {
      req(input$hip_cat1, input$hip_cat2, input$hip_cat1 %in% names(df), input$hip_cat2 %in% names(df))
      validate(need(input$hip_cat1 != input$hip_cat2, "Selecciona dos variables categóricas distintas."))
      tbl <- table(df[[input$hip_cat1]], df[[input$hip_cat2]])
      tst <- suppressWarnings(chisq.test(tbl))
      rechaza <- tst$p.value < alpha
      list(
        tipo = tipo, rechaza = rechaza,
        h0 = paste0("H₀: '", input$hip_cat1, "' y '", input$hip_cat2, "' son independientes"),
        h1 = paste0("H₁: Existe asociación entre '", input$hip_cat1, "' y '", input$hip_cat2, "'"),
        estadistico = unname(tst$statistic), df_val = unname(tst$parameter),
        pval = tst$p.value, alpha = alpha,
        resumen = data.frame(
          Indicador = c("Variable 1", "Variable 2", "Estadístico χ²", "Grados de libertad", "p-valor", "Nivel α"),
          Valor = c(input$hip_cat1, input$hip_cat2, sprintf("%.4f", unname(tst$statistic)), as.character(unname(tst$parameter)), fmt_pval(tst$p.value), sprintf("%.2f", alpha)),
          stringsAsFactors = FALSE
        ),
        conclusion = if (rechaza) {
          sprintf("Con α = %.2f (p = %s), se rechaza la independencia: existe asociación significativa entre '%s' y '%s'.", alpha, fmt_pval(tst$p.value), input$hip_cat1, input$hip_cat2)
        } else {
          sprintf("Con α = %.2f (p = %s), no se rechaza H₀: no hay evidencia estadística suficiente de asociación entre '%s' y '%s'.", alpha, fmt_pval(tst$p.value), input$hip_cat1, input$hip_cat2)
        }
      )
    }
  })

  output$banner_decision_hip <- renderUI({
    res <- resultado_hipotesis()
    cls <- if (res$rechaza) "decision-box decision-reject" else "decision-box decision-keep"
    etiqueta <- if (res$rechaza) "DECISIÓN: SE RECHAZA LA HIPÓTESIS NULA (H₀)" else "DECISIÓN: NO SE RECHAZA LA HIPÓTESIS NULA (H₀)"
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
      sprintf("Regla de decisión: Si el p-valor (%s) es menor que α (%.2f), el resultado cae en la región de rechazo y se rechaza H₀.", fmt_pval(res$pval), res$alpha)
    )
  })

  # ----------------------------------------------------------------------------
  # Regresión Lineal y Predicción
  # ----------------------------------------------------------------------------
  modelo_lm <- reactive({
    df <- datos_activos()
    req(input$reg_y, input$reg_x, input$reg_y %in% names(df), input$reg_x %in% names(df))
    validate(need(input$reg_y != input$reg_x, "Selecciona dos variables numéricas distintas para X y Y."))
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
          tags$div(style = "font-size:0.84rem; color:#475569; font-weight:600;", paste0("Valor predicho para ", input$reg_y, ":")),
          div(class = "prediction-value", sprintf("%.2f", pred[1, "fit"]))
        ),
        div(
          style = "font-size:0.9rem; color:#334155; padding-top:4px;",
          tags$strong("Intervalo de predicción (95%): "),
          sprintf("[%.2f , %.2f]", pred[1, "lwr"], pred[1, "upr"]),
          tags$br(),
          sprintf("Calculado en tiempo real para %s = %.2f mediante el modelo lineal ajustado.", input$reg_x, input$reg_nuevo_x)
        )
      )
    )
  })

  output$kpi_r2 <- renderText({
    paste0(round(100 * summary(modelo_lm())$r.squared, 1), "%")
  })

  output$kpi_cor <- renderText({
    df <- datos_activos()
    req(input$reg_x, input$reg_y, input$reg_x %in% names(df), input$reg_y %in% names(df))
    sprintf("%.3f", cor(df[[input$reg_x]], df[[input$reg_y]], use = "complete.obs"))
  })

  output$kpi_rmse <- renderText({
    res <- residuals(modelo_lm())
    sprintf("%.3f", sqrt(mean(res^2)))
  })

  output$kpi_fpval <- renderText({
    s <- summary(modelo_lm())
    fstat <- s$fstatistic
    pval <- pf(fstat[1], fstat[2], fstat[3], lower.tail = FALSE)
    fmt_pval(unname(pval))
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
        subtitle = sprintf("Ajuste lineal OLS | R² = %.3f", summary(mod)$r.squared),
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
          label = sprintf("Pred: %.2f", y_hat),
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
        subtitle = "Diagnóstico de linealidad y homocedasticidad alrededor de cero",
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
