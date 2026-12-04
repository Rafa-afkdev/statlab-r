# Guion de Defensa del Proyecto — StatLab R

**Proyecto:** StatLab R — Laboratorio Interactivo de Análisis Estadístico e Inferencia  
**Estudiante:** Rafael Alejandro Castellano Infante  
**Institución:** IUNAV — Carrera: Informática  
**Video generado:** `video_defensa_statlab_r.mp4`

---

## Estructura del Video de Presentación y Explicación

| Segmento | Contenido mostrado en pantalla | Duración aprox. |
|---|---|---|
| **1. Portada y Presentación** | Diapositiva institucional con título del proyecto, autor y propósito general de StatLab R. | ~16 s |
| **2. Arquitectura y Tecnologías** | Diapositiva explicando R, Shiny, programación reactiva (UI ↔ Server), `bslib`, `ggplot2`, `dplyr` y `DT`. | ~22 s |
| **3. Módulo Inicio y Fuentes de Datos** | Demostración en vivo de la portada interactiva, KPIs dinámicos, vista previa y cambio de dataset (Rendimiento Académico ↔ Ventas E-Commerce + soporte CSV propio). | ~28 s |
| **4. Explorador de Datos** | Tabla interactiva `DT` con búsqueda en tiempo real, ordenamiento y tablas automáticas de estadísticos descriptivos y variables categóricas. | ~24 s |
| **5. Visualización Interactiva** | Gráficos dinámicos con `ggplot2`: Histograma con densidad, Boxplot comparativo por modalidad y Dispersión con recta de tendencia y exportación a PNG. | ~32 s |
| **6. Pruebas de Hipótesis** | Módulo de inferencia estadística: Prueba *t* de dos muestras (Welch) con región crítica sombreada y decisión automática, cambio a Prueba de Normalidad Shapiro-Wilk (gráfico Q-Q) y prueba *t* de una muestra. | ~36 s |
| **7. Regresión Lineal y Predicción** | Modelo lineal OLS (`lm`), métricas $R^2$, $r$, RMSE y $p$-valor, diagnóstico de residuos y simulador de predicción en tiempo real con intervalo al 95%. | ~32 s |
| **8. Despliegue en Shiny Server y Cierre** | Diapositiva final con proceso de despliegue en `shinyapps.io` mediante `rsconnect`, conclusiones y agradecimiento. | ~20 s |

**Duración total estimada:** ~4 minutos (Full HD 1920×1080, 30 fps, narración clara en español).

---

## Textos Exactos por Segmento (para ElevenLabs o Grabación Propia)

1. **`01_portada`:**  
   Hola, bienvenidos a la defensa de mi proyecto final en R Shiny. Mi nombre es Rafael Alejandro Castellano Infante, estudiante de la carrera de Informática en el IUNAV, y hoy les presento StatLab R: un laboratorio web interactivo de análisis estadístico e inferencia desarrollado íntegramente en R.

2. **`02_arquitectura`:**  
   El objetivo de StatLab R es acercar el análisis estadístico profesional a cualquier usuario sin necesidad de escribir código. La aplicación sigue la arquitectura reactiva de Shiny: una interfaz moderna construida con bslib sobre Bootstrap cinco se comunica en tiempo real con un servidor en R que procesa los datos con dplyr, genera visualizaciones de alta resolución con ggplot dos y tablas interactivas con DT, integrando cinco módulos funcionales y soporte para archivos CSV propios.

3. **`03_inicio`:**  
   Al ingresar a la aplicación encontramos el panel de Inicio. En la barra lateral izquierda podemos elegir entre dos conjuntos de datos precargados, Rendimiento Académico y Ventas de Comercio Electrónico, o subir un archivo CSV propio. En la parte superior se actualizan al instante cuatro indicadores clave con el total de observaciones, variables y completitud de los datos, junto con el contexto analítico y una vista previa. Observemos cómo al cambiar al conjunto de Ventas y Comercio Electrónico toda la aplicación reacciona en tiempo real y actualiza las métricas y registros automáticamente.

4. **`04_explorador`:**  
   En la segunda pestaña, Explorador, disponemos de una tabla interactiva creada con el paquete DT. Podemos buscar términos específicos como Informática, ordenar cualquier columna y aplicar filtros individuales. Debajo, la aplicación calcula automáticamente una tabla completa de estadísticos descriptivos con media, mediana, desviación estándar, cuartiles y asimetría para todas las variables numéricas, además del resumen de frecuencias para las variables categóricas.

5. **`05_visualizacion`:**  
   El tercer módulo es Visualización Interactiva. Inicialmente muestra un histograma de densidad con líneas de referencia para la media y la mediana. Al seleccionar una variable de agrupación como Modalidad, las distribuciones se superponen para comparar ambos grupos visualmente. También podemos cambiar al diagrama de caja o boxplot para inspeccionar medianas y dispersión, o al gráfico de dispersión con recta de tendencia por mínimos cuadrados, que además muestra el coeficiente de correlación de Pearson, una interpretación automática y un botón para exportar el gráfico en formato PNG.

6. **`06_hipotesis`:**  
   Uno de los módulos centrales es Pruebas de Hipótesis. Aquí podemos ejecutar contrastes t de dos muestras independientes con corrección de Welch, pruebas t de una muestra, prueba de normalidad de Shapiro-Wilk y Chi-cuadrado de independencia. En este ejemplo comparamos el promedio de notas según la modalidad académica con un nivel de significancia alfa de cero punto cero cinco. La aplicación muestra un panel destacado con la decisión estadística, la gráfica de la distribución t de Student con la región crítica sombreada en rojo y la posición exacta del estadístico observado. Al cambiar a la prueba de normalidad de Shapiro-Wilk, se genera automáticamente el gráfico Q-Q Normal y se valida el supuesto de normalidad.

7. **`07_regresion`:**  
   Finalmente, en el módulo de Regresión y Predicción ajustamos un modelo lineal por mínimos cuadrados entre horas de estudio y promedio de notas. Vemos de inmediato las métricas del modelo: coeficiente de determinación R cuadrado, correlación r, error cuadrático medio y p-valor global, junto con la recta de regresión con banda de confianza al noventa y cinco por ciento, el gráfico de diagnóstico de residuos y la ecuación estimada. Además, incluye un simulador interactivo: al ingresar un nuevo valor, por ejemplo veinte horas de estudio semanales, la aplicación calcula al instante la calificación predicha, su intervalo de predicción al noventa y cinco por ciento y la marca directamente sobre la gráfica.

8. **`08_cierre`:**  
   Para la publicación en línea, el proyecto incluye el script deploy punto R configurado con rsconnect para desplegar únicamente los archivos de la aplicación en el servidor de Shiny, generando una URL pública lista para su evaluación. Con StatLab R demostramos cómo R y Shiny permiten transformar el análisis estadístico en una herramienta web clara, reproducible y accesible. Muchas gracias por su atención.

---

## Texto Listo para Publicar en el Foro

> **Asunto:** Defensa del Proyecto Final — StatLab R (Aplicación Web en R Shiny)
>
> Buenos días/tardes profesor y compañeros,
>
> Comparto la entrega correspondiente a la defensa de mi proyecto final desarrollado en **R Shiny**, titulado **StatLab R: Laboratorio Interactivo de Análisis Estadístico e Inferencia**.
>
> La aplicación permite explorar conjuntos de datos precargados (Rendimiento Académico y Ventas de Comercio Electrónico) o cargar archivos CSV propios, ofreciendo de forma interactiva:
> - **Resumen ejecutivo y KPIs automáticos** del conjunto de datos.
> - **Explorador interactivo (`DT`)** con búsqueda, filtros y tabla de estadísticos descriptivos.
> - **Visualización dinámica (`ggplot2`)** con histogramas, diagramas de caja, dispersión y barras exportables en PNG.
> - **Pruebas de hipótesis** (*t* de una y dos muestras, Shapiro-Wilk y Chi-cuadrado) con gráfica de región crítica y decisión estadística automática.
> - **Regresión lineal simple y simulador de predicción** con intervalo al 95% y diagnóstico de residuos.
>
> - **URL de la aplicación en Shiny Server:** https://rapar-probabilidades.shinyapps.io/statlab-r-analisis-estadistico/
> - **Repositorio en GitHub:** https://github.com/Rafa-afkdev/statlab-r
> - **Enlace del video explicativo de defensa:** `[PEGA AQUÍ TU LINK DE YOUTUBE / GOOGLE DRIVE]`
>
> Quedo atento a sus comentarios y evaluación.  
> **Rafael Alejandro Castellano Infante** — Informática, IUNAV.
