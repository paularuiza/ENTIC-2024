# Uso de herramientas de IA en Colombia — ENTIC Hogares 2024

Proyecto de investigación del seminario del Departamento de Estadística, Universidad Nacional de Colombia.
Autores: María Paula Ruiz y Andrés Torres (Grupo 05).

Analiza qué personas usan herramientas de inteligencia artificial y para qué finalidades, con los microdatos de la
Encuesta de Tecnologías de la Información y las Comunicaciones en Hogares (ENTIC Hogares) 2024 del DANE.
Métodos: estimación con diseño muestral, análisis de correspondencias múltiples (ACM), análisis de clases latentes,
escala de Guttman, regresión logística ordinal y logits por finalidad.

## Estructura

```
codigo/            Scripts finales en R (orden de ejecución abajo)
codigo/previos/    Versiones y figuras previas, conservadas por trazabilidad
datos/             Microdatos en .csv.gz (separador ";" y decimal ","; se leen con read.csv2)
informe/           Informe en LaTeX (.tex, .pdf), referencias.bib y figuras
```

## Datos (`datos/`)

| Archivo | Contenido |
|---|---|
| `datos_entic2024.csv.gz` | Microdatos de ENTIC Hogares 2024 (fuente: DANE) |
| `ANEXO_B.xlsx` | Diccionario de datos del DANE (lo pide el script 01) |
| `base_personas.csv.gz` | Base de personas |
| `base_internet.csv.gz` | Personas de 5+ años que usan internet |
| `base_usuarios_ia.csv.gz` | Usuarias y usuarios de herramientas de IA (n = 14.885) |

Fuente original: DANE, ENTIC Hogares 2024 (https://microdatos.dane.gov.co). Cite al DANE al reutilizar los datos.
Los scripts leen con `read.csv2`, que abre `.csv.gz` directamente.

## Orden de ejecución

Los scripts piden los archivos con `file.choose()`. Ejecútelos desde la raíz del repositorio para que se creen
`resultados/` y `datos_procesados/` aquí (ambas carpetas están en `.gitignore`).

1. `01_preparacion_datos.R`: depuración y construcción de bases (pide microdatos y diccionario).
2. `10_preparacion_final.R`: preparación final de la base de internet.
3. `11_adopcion_final.R`: adopción de IA (pide personas e internet).
4. `03_descriptivo_usos.R`: descriptivos de finalidades de uso.
5. `08_asociacion_final.R`: logit ordinal y logits por finalidad (especificación final).
6. `09_perfiles_habilidades_sin_afines.R`: ACM y clases latentes con las 10 habilidades.
7. `12_guttman_independencia.R`: escala de Guttman frente a independencia (2.000 permutaciones).

Semilla usada en las simulaciones: 2024.

## Requisitos

R con los paquetes `readxl`, `dplyr`, `survey`, `FactoMineR`, `poLCA`, `ggplot2` y `scales`
(instalar con `install.packages(...)` los que falten; algunos scripts pueden usar otros adicionales, ver su encabezado).

## Informe

`informe/anteproyecto_resultados_obtenidos.tex` se compila con `pdflatex` + `bibtex` junto con `referencias.bib` y la carpeta `figuras/` (requiere el paquete de idioma español de babel). Los microdatos son de acceso abierto del DANE y se incluyen aquí solo para reproducir el análisis.
