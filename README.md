# Modelos de dinámica de sistemas y prospectiva

Modelos de simulación en R (deSolve) y diagramas en Vensim sobre comercio, procuración de justicia y movilidad, además de un ejercicio de análisis de actores (MACTOR).

## Qué vas a encontrar

La dinámica de sistemas simula cómo cambia un sistema en el tiempo a partir de acumulaciones, flujos y ciclos de retroalimentación. Sirve para preguntar "¿qué pasaría si...?" antes de tomar una decisión. Aquí hay modelos para tres temas y un ejercicio de prospectiva:

- **Justicia** (`justicia/`): el recorrido de los casos en una fiscalía durante un año. Compara contratar más personal con mejorar los procesos.
- **Comercio** (`comercio_mex_eua/`): efectos de una escalada de aranceles entre México y Estados Unidos.
- **Movilidad** (`movilidad/`): adopción de vehículos eléctricos en la Ciudad de México.
- **Prospectiva** (`prospectiva/`): método MACTOR para analizar la influencia y las alianzas entre actores.

## Para quién es

Para estudiantes y docentes de prospectiva, política pública o modelación, y para quien quiera ver modelos completos en R sin necesidad de datos externos.

## Por dónde empezar

1. [adopcion_vehiculos_electricos.R](movilidad/adopcion_vehiculos_electricos.R): el modelo más corto, útil para entender la estructura de `deSolve`.
2. [flujo_casos_fiscalia.R](justicia/flujo_casos_fiscalia.R): el más completo, con cuatro escenarios.
3. [mactor_ciberseguridad.R](prospectiva/mactor_ciberseguridad.R): análisis de actores paso a paso.

Los archivos `.mdl` son diagramas y se abren con Vensim.

## Un ejemplo de resultado

En el modelo de la fiscalía, después de un año simulado:

| Escenario | Acuerdos reparatorios | Carpetas en trámite |
|---|---|---|
| Situación base | 87 | 7,169 |
| 50% más facilitadores y fiscales de investigación | 131 | 10,567 |
| Procesos más efectivos y rápidos | 157 | 3,181 |
| Ambas medidas | 236 | 4,766 |

Más personal, por sí solo, no reduce la carga pendiente en este modelo.

## Alcance

Son modelos exploratorios y con fines didácticos. Sus parámetros son supuestos o valores aproximados, así que sirven para comparar escenarios, no como pronósticos.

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
- `justicia/flujo_casos_fiscalia.R`: Los valores de los cuatro escenarios provienen del Proyecto Integrador Aplicado (2021) del autor.
- `comercio_mex_eua/comercio_escenarios_90_dias.R`: Versión más reciente de los tres modelos de comercio (abril de 2025).
- `comercio_mex_eua/aranceles_borrador.mdl`: El archivo indica que fue generado con ChatGPT.

## Licencia

[MIT](LICENSE): puedes usar, adaptar y compartir este código, siempre que conserves el aviso de autoría. Los datos de terceros siguen las condiciones de su fuente.
