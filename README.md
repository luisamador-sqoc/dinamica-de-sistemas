# Modelos de dinámica de sistemas y prospectiva

Modelos de simulación en R (deSolve) y diagramas en Vensim sobre comercio, procuración de justicia y movilidad, además de un ejercicio de análisis de actores (MACTOR).

## Contenido

### `comercio_mex_eua/`

| Archivo | Qué hace |
|---|---|
| [comercio_escenarios_90_dias.R](comercio_mex_eua/comercio_escenarios_90_dias.R) | Diagrama causal y simulación de tres escenarios de aranceles entre México y EE.UU. a 90 días, con gráficos y tablas de variación. |
| [comercio_retroalimentacion_180_dias.R](comercio_mex_eua/comercio_retroalimentacion_180_dias.R) | Modelo de aranceles con retroalimentación entre comercio, PIB, inversión, empleo, productividad e inflación, a 180 días. |
| [comercio_modelo_interconectado.R](comercio_mex_eua/comercio_modelo_interconectado.R) | Variante del modelo de comercio con más interdependencias entre variables. |
| [comercio_diagrama.mdl](comercio_mex_eua/comercio_diagrama.mdl) | Diagrama causal en Vensim del modelo de comercio. |
| [aranceles_borrador.mdl](comercio_mex_eua/aranceles_borrador.mdl) | Borrador del efecto de un arancel sobre variables macroeconómicas. |

### `justicia/`

| Archivo | Qué hace |
|---|---|
| [flujo_casos_fiscalia.R](justicia/flujo_casos_fiscalia.R) | Simula durante un año el flujo de casos en una fiscalía: denuncia, investigación, justicia alternativa, audiencias y sentencias. |
| [violencia_contra_mujeres.mdl](justicia/violencia_contra_mujeres.mdl) | Diagrama causal en Vensim sobre violencia contra las mujeres. |

### `movilidad/`

| Archivo | Qué hace |
|---|---|
| [adopcion_vehiculos_electricos.R](movilidad/adopcion_vehiculos_electricos.R) | Proyecta a 30 años la adopción de vehículos eléctricos en CDMX bajo tres escenarios. |

### `prospectiva/`

| Archivo | Qué hace |
|---|---|
| [mactor_ciberseguridad.R](prospectiva/mactor_ciberseguridad.R) | Ejercicio MACTOR sobre gobernanza de la ciberseguridad en América Latina: influencia, dependencia y convergencias entre actores. |

## Cómo usarlo

1. Coloca los archivos de entrada en `datos/`; la lista está en [datos/README.md](datos/README.md).
2. Ejecuta los scripts desde la carpeta principal del repositorio. Lo que generan se guarda en `resultados/`.
3. Para R, instala los paquetes:

```r
install.packages(c("DiagrammeR", "deSolve", "dplyr", "ggplot2", "ggraph", "ggrepel", "igraph", "tidyr", "tidyverse"))
```

`datos/` y `resultados/` están excluidos de Git: las bases no se suben.

## Notas

- `comercio_mex_eua/comercio_modelo_interconectado.R`: Al original le faltaba la llave que cierra model_sep(); se agregó aquí.
- `justicia/flujo_casos_fiscalia.R`: La comparación final usa out1 a out4, que no se crean en el script: hay que correr la simulación una vez por escenario, guardando cada resultado, antes de esa parte.
- `comercio_mex_eua/comercio_escenarios_90_dias.R`: Versión más reciente de los tres modelos de comercio (abril de 2025).
- `comercio_mex_eua/aranceles_borrador.mdl`: El archivo indica que fue generado con ChatGPT.
