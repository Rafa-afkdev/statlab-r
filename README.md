# StatLab R — Laboratorio Interactivo de Análisis Estadístico e Inferencia

**Autor:** Rafael Alejandro Castellano Infante  
**Institución:** IUNAV — Carrera: Informática  
**Tecnologías:** R 4.6 · Shiny · bslib (Bootstrap 5) · ggplot2 · dplyr · DT · scales  
**Aplicación en línea (Shiny Server):** https://rapar-probabilidades.shinyapps.io/statlab-r-analisis-estadistico/  
**Repositorio GitHub:** https://github.com/Rafa-afkdev/statlab-r

---

## Descripción del Proyecto

**StatLab R** es una aplicación web interactiva construida con **R Shiny** diseñada para facilitar el flujo completo de análisis estadístico aplicado sin necesidad de escribir código manualmente:

1. **Inicio / Resumen Ejecutivo:** Indicadores clave (KPIs) del conjunto de datos activo, contexto analítico y vista previa inmediata.
2. **Explorador de Datos:** Tabla interactiva (`DT`) con búsqueda, ordenamiento y filtros por columna, además de tablas automáticas de estadísticos descriptivos (media, mediana, desviación estándar, cuartiles, rango y asimetría) y resumen de variables categóricas.
3. **Visualización Interactiva:** Generación dinámica con `ggplot2` de histogramas con curva de densidad, diagramas de caja (boxplots), gráficos de dispersión con línea de tendencia OLS y gráficos de barras, con interpretación automática y exportación a PNG en alta resolución.
4. **Pruebas de Hipótesis:** Módulo de estadística inferencial con:
   - Prueba *t* de una muestra (media frente a $\mu_0$)
   - Prueba *t* de dos muestras independientes (Welch)
   - Prueba de normalidad Shapiro-Wilk (con gráfico Q-Q)
   - Prueba Chi-cuadrado de independencia
   Incluye selección de nivel $\alpha$ (`0.01`, `0.05`, `0.10`), tipo de cola, gráfica de región crítica sombreada y panel automático de decisión estadística.
5. **Regresión Lineal y Predicción:** Ajuste por mínimos cuadrados ordinarios (`lm`), métricas $R^2$, correlación $r$, RMSE y $p$-valor global, diagnóstico visual de residuos y simulador de predicción en tiempo real con intervalo de predicción al 95%.

Además, incluye dos conjuntos de datos integrados (*Rendimiento Académico Universitario* y *Ventas y Comercio Electrónico*) y permite **cargar archivos CSV propios** desde el panel lateral.

---

## Estructura del Proyecto

```text
proyecto R/
├── app.R                           # Aplicación principal Shiny (UI + Server)
├── R/
│   └── helpers.R                   # Funciones estadísticas y gráficas ggplot2
├── data/
│   ├── rendimiento_academico.csv   # Dataset precargado 1 (180 registros)
│   └── ventas_comercio.csv         # Dataset precargado 2 (200 registros)
├── www/
│   └── styles.css                  # Estilos visuales personalizados
├── scripts/
│   └── generar_datos.R             # Script reproducible de generación de datos
├── deploy.R                        # Script de despliegue en shinyapps.io
├── guion_defensa.md                # Guion completo y texto listo para el foro
├── video_defensa_statlab_r.mp4     # Video de presentación y explicación
└── README.md                       # Documentación del proyecto
```

---

## Cómo ejecutar localmente

Desde RStudio o la terminal PowerShell:

```r
shiny::runApp("c:/Users/Sir Fucho/Documents/proyecto R")
```

## Cómo desplegar en Shiny Server (`shinyapps.io`)

1. Crea o inicia sesión en [https://www.shinyapps.io/](https://www.shinyapps.io/).
2. En tu panel ve a **Account → Tokens → Show → Show Secret** y copia el comando `rsconnect::setAccountInfo(...)`.
3. Pega tus credenciales en `deploy.R` y ejecútalo en R:

```r
source("deploy.R")
```

Al finalizar, `rsconnect` te entregará la URL pública (por ejemplo `https://tu-usuario.shinyapps.io/statlab-r-analisis-estadistico/`) lista para compartir en el foro.
