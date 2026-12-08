# Análisis Estadístico de Divorcios en Guayaquil (2024)

Estudio estadístico descriptivo y multivariante sobre los registros oficiales de disoluciones conyugales en el cantón Guayaquil durante el año 2024, desarrollado en **R** a partir de las Estadísticas Vitales del **INEC**.

## Objetivo del Proyecto
Modelar el perfil demográfico, socioeducativo y familiar de los divorcios en Guayaquil mediante análisis univariante (tablas de frecuencia, histogramas, ojivas, diagramas de caja y medidas de dispersión) y análisis multivariante (matrices de correlación y varianzas-covarianzas)

## Ver Dashboard en Línea

[Abrir Dashboard en vivo](https://brygue.github.io/analisis-estadistico-divorcios-guayaquil-2024/#estad%C3%ADstica-multivariante)

## Stack Técnico
* **Lenguaje:** R
* **Librerías:** `dplyr`, `tidyr`, `ggplot2`, `knitr`, `GGally`
* **Fuente de datos:** Instituto Nacional de Estadística y Censos (INEC) — Anuario de Estadísticas Vitales 2024 (n = 4,486 registros filtrados para el cantón Guayaquil)

## Principales Hallazgos
* **Perfil etario y homogamia generacional:** La edad promedio al divorciarse es de **45.6 años** en hombres (mediana: 44) y **42.6 años** en mujeres (mediana: 41), con una fuerte correlación positiva entre ambas edades ($r = 0.872$)
* **Ciclo crítico del matrimonio:** La duración media del matrimonio disuelto es de **16.0 años** y la mediana de **14.0 años** ($IQR = 17$), indicando que el 50% de los divorcios ocurre antes de cumplir los 14 años de convivencia (con el 25% temprano antes de los 7 años)
* **Perfil socioeducativo y geográfico:** El **56%** de los registros corresponde a personas con instrucción Media/Bachillerato y el **15%** a Superior Universitaria. Geográficamente, el **99%** de los trámites se concentra en el área urbana de Guayaquil
* **Fecundidad y dependencia:** La moda de hijos dependientes declarados es **0** en ambos cónyuges, observándose independencia lineal entre la duración del matrimonio y el número de hijos ($r = -0.006$ y $-0.245$).

## Contenido del Repositorio
* `analisis_divorcios_guayaquil_2024.R`: Script completo de limpieza, transformación, cálculo de estadísticos y generación de visualizaciones en `ggplot2`
* `Informe_Analisis_Estadistico_Divorcios_Guayaquil_2024.pdf`: Informe técnico completo con tablas de frecuencia, matrices multivariantes e interpretación detallada
* `dashboard_guayaquil_completo.Rmd`: Código fuente en R Markdown que contiene la limpieza de datos, el análisis estadístico y la generación de visualizaciones.
* `dashboard_guayaquil_completo.html`: Reporte web compilado e interactivo. Puede descargarse y abrirse directamente en cualquier navegador sin necesidad de tener R instalado.
