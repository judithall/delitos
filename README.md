# Inseguridad dentro de las cárceles del Ecuador

Proyecto Quarto que describe y modela la inseguridad percibida en los centros de privación de libertad ecuatorianos usando el Censo Penitenciario 2022 del Instituto Nacional de Estadística y Censos (INEC).

La unidad de análisis es el centro de privación de libertad (N = 29). Los resultados son asociaciones agregadas y no efectos causales ni inferencias sobre individuos.

## Contenido

- `_quarto.yml`: define el manuscrito oficial y su orden.
- `index.qmd`: página inicial del libro.
- `01_introduccion.qmd`: introducción e hipótesis.
- `02_marco_teorico.qmd`: revisión científica y vacío de investigación.
- `03_metodologia.qmd`: datos, especificación, modelos y sensibilidad.
- `references.qmd` y `references.bib`: referencias oficiales.
- `R/00_datos.R`: carga la base analítica y agrega variables por centro.
- `R/01_funciones.R`: correlaciones y funciones auxiliares.
- `R/02_graficas.R`: generación dinámica de figuras.
- `R/03_modelos.R`: logit fraccional, errores robustos y leave-one-out.
- `datos/B08_Luna_Script_Limpieza_CP2022.R`: limpieza reproducible del SAV.
- `renv.lock`: entorno reproducible de R.

## Requisitos

- R 4.4 o posterior.
- Quarto 1.8 o posterior.
- Paquetes registrados en `renv.lock`.
- El archivo SAV original del Censo Penitenciario 2022.

Restaure el entorno con:

```r
install.packages("renv")
renv::restore(prompt = FALSE)
```

## Datos y confidencialidad

La procedencia oficial es el Censo Penitenciario 2022 del INEC. La vigencia temporal del levantamiento fue del 22 de agosto al 10 de diciembre de 2022. El archivo de trabajo canónico es `datos/salida_cp2022/cp2022_base_limpia.rds`. La copia CSV homónima es una exportación compatible.

El SAV, las microbases procesadas identificables y `cp2022_textos_abiertos.csv` contienen datos sensibles y quedan excluidos del control de versiones por `.gitignore`. No se debe subir texto abierto crudo, identificadores de entrevista o combinaciones de variables que permitan reidentificación. Los archivos originales deben conservarse sin modificación y no deben publicarse sin verificar las condiciones de uso del INEC y las reglas de divulgación aplicables.

## Reproducir desde el SAV

Coloque el SAV original en `datos/Base_de_datos_CP_2022_v2/` o configure su ubicación:

```powershell
$env:CP2022_SAV = "C:\ruta\al\archivo.sav"
$env:CP2022_SALIDA = "datos/salida_cp2022"
```

Desde R:

```r
source("datos/B08_Luna_Script_Limpieza_CP2022.R")
source("R/00_datos.R")
source("R/03_modelos.R")
renv::status()
```

La limpieza conserva entrevistas completas, convierte NS/NR y códigos de no aplica a NA, conserva los originales en disco y genera las bases procesadas en `datos/salida_cp2022/`.

## Criterio analítico y variables

Se incluyen centros con al menos 50 personas entrevistadas. Esta regla analítica se documenta por estabilidad descriptiva y denominadores suficientemente grandes; no es una regla oficial del INEC ni una ponderación muestral. En la versión actual produce 29 centros.

Los indicadores se calculan con denominadores válidos:

- Inseguridad: `F1_S5P48 == 2` entre respuestas válidas.
- Sin visitas: complemento de `F1_S5P42 == 1` entre respuestas válidas.
- Situación procesal: `F1_S4P12 == 2`.
- Talleres: participación en al menos `F1_S5P1501`–`F1_S5P1504`.
- Trato diferente: `F1_S5P4901`–`F1_S5P4913`; los códigos 3 (no aplica) y 9 (no responde) son NA.
- Discapacidad y composición: se conservan los dominios y categorías documentados en `R/00_datos.R`.

## Compilar el manuscrito

Desde la raíz del proyecto:

```powershell
quarto render
```

El manuscrito oficial usa exclusivamente los capítulos incluidos en `_quarto.yml`. Las tablas, gráficos y cifras narrativas se generan desde R al renderizar.
