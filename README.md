# StatLab R — Análisis Estadístico de Datos Reales en R Shiny

**Estudiante:** Rafael Alejandro Castellano Infante  
**Institución:** IUNAV — Carrera: Informática  
**Aplicación desplegada:** https://rapar-probabilidades.shinyapps.io/statlab-r-analisis-estadistico/  
**Repositorio GitHub:** https://github.com/Rafa-afkdev/statlab-r  

---

## Propósito del Proyecto

**StatLab R** es una aplicación web desarrollada en **R Shiny** pensada para que cualquier persona pueda importar sus propios archivos de datos reales en **Excel (`.xlsx` / `.xls`)** o **CSV** y realizar un análisis estadístico completo sin escribir código.

Además de la importación de documentos propios (con selector automático de hojas de Excel y separadores CSV), la aplicación incluye conjuntos de **datos reales verificables** obtenidos directamente de la API pública **World Bank Open Data** (`https://api.worldbank.org/v2/`):

- **`data/banco_mundial_paises.csv`** — Indicadores reales más recientes de **183 países** (esperanza de vida, PIB per cápita en USD, acceso a internet %, mortalidad infantil, población urbana % y población total).
- **`data/latinoamerica_banco_mundial.csv`** — Serie histórica real **2005–2023** de **12 países latinoamericanos** (incluyendo Venezuela, Colombia, Brasil, Argentina, Chile, México, Perú, Ecuador, Uruguay, Costa Rica, Panamá y República Dominicana).
- **`datos_reales_banco_mundial.xlsx`** — Libro de Excel multi-hoja con ambos conjuntos reales, listo para probar la carga de archivos en la aplicación.

---

## Módulos de la Aplicación

1. **Resumen:** Indicadores de tamaño y completitud del archivo cargado, información de fuente y vista previa de registros.
2. **Datos y Estadísticos:** Tabla interactiva (`DT`) con búsqueda, filtros por columna y ordenamiento, más tablas de estadísticos descriptivos y frecuencias.
3. **Gráficos:** Histograma con curva de densidad, diagrama de caja (boxplot), gráfico de dispersión con recta de ajuste y gráfico de barras, todos exportables a PNG.
4. **Pruebas de Hipótesis:** Prueba *t* de dos muestras (Welch), prueba *t* de una muestra, normalidad (Shapiro-Wilk + Q-Q plot) y Chi-cuadrado de independencia, con nivel $\alpha$ configurable y gráfica de región crítica.
5. **Regresión Lineal:** Ajuste por mínimos cuadrados (`lm`), $R^2$, correlación $r$, RMSE, $p$-valor, diagnóstico de residuos y cálculo de predicciones con intervalo al 95%.

---

## Estructura de Archivos

```text
proyecto R/
├── app.R                                # Aplicación principal Shiny (UI + Server)
├── R/helpers.R                          # Funciones estadísticas y gráficas ggplot2
├── data/
│   ├── banco_mundial_paises.csv         # Datos reales Banco Mundial (183 países)
│   └── latinoamerica_banco_mundial.csv  # Serie real América Latina 2005–2023
├── datos_reales_banco_mundial.xlsx      # Libro Excel real (2 hojas) para pruebas
├── www/
│   ├── logo_iunav.png                   # Escudo institucional IUNAV
│   └── styles.css                       # Estilos con colores del logo (#7A0000 / #2F547E)
├── ejecutar_app.R                       # Arranque local de la app
├── deploy.R                             # Despliegue limpio en shinyapps.io
└── README.md                            # Documentación
```
