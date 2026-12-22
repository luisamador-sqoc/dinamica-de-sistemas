# ======================================================================
# Ejercicio MACTOR sobre gobernanza de la ciberseguridad en América Latina: influencia, dependencia y convergencias entre actores.
#
# Entradas: ninguna
# Salidas: en pantalla
# Paquetes: ggraph, ggrepel, igraph, tidyverse
# Ejecutar desde la carpeta principal del repositorio.
# ======================================================================

########################################################
# EJERCICIO MACTOR EN R
# Tema: Gobernanza de Ciberseguridad en América Latina
########################################################

# Si no tienes estos paquetes, descomenta:
# install.packages("tidyverse")
# install.packages("ggrepel")
# install.packages("igraph")
# install.packages("ggraph")

library(tidyverse)
library(ggrepel)
library(igraph)
library(ggraph)

########################################################
# 1. Definición de actores
########################################################

actores <- tibble(
  name = c("A1", "A2", "A3", "A4", "A5", "A6"),
  Nombre = c(
    "Gobiernos nacionales",
    "Agencias de seguridad / fuerzas del orden",
    "Proveedores de infraestructura crítica",
    "Plataformas digitales y Big Tech",
    "OSC de derechos digitales y privacidad",
    "Organismos internacionales y bancos de desarrollo"
  ),
  Tipo = c(
    "Gobierno",
    "Seguridad",
    "Sector privado",
    "Sector privado",
    "Sociedad civil",
    "Organismos int."
  )
)

actores

########################################################
# 2. Matriz de Influencias Directas (MID)
#    Escala 0–3 (0 = sin influencia, 3 = fuerte)
########################################################

# Orden: A1, A2, A3, A4, A5, A6
mid <- matrix(
  c(
    #   A1 A2 A3 A4 A5 A6
    0, 2, 2, 2, 1, 2,  # A1 – Gobiernos
    2, 0, 1, 1, 0, 1,  # A2 – Agencias seguridad
    2, 2, 0, 2, 1, 2,  # A3 – Infraestructura
    2, 2, 1, 0, 1, 2,  # A4 – Big Tech
    1, 1, 1, 1, 0, 1,  # A5 – OSC
    2, 2, 2, 2, 1, 0   # A6 – Organismos int.
  ),
  nrow = 6,
  byrow = TRUE
)

colnames(mid) <- actores$name
rownames(mid) <- actores$name

mid  # puedes visualizar la matriz

########################################################
# 3. Cálculo de influencia y dependencia
########################################################

infl <- rowSums(mid)  # suma de filas
dep  <- colSums(mid)  # suma de columnas

actores <- actores %>%
  mutate(
    Influencia  = infl[name],
    Dependencia = dep[name]
  )

actores

########################################################
# 4. Diagrama influencia vs dependencia
########################################################

# Medianas para cuadrantes
median_infl <- median(actores$Influencia)
median_dep  <- median(actores$Dependencia)

actores <- actores %>%
  mutate(
    Cuadrante = case_when(
      Influencia >= median_infl & Dependencia >= median_dep ~ "Alta influencia / Alta dependencia",
      Influencia >= median_infl & Dependencia <  median_dep ~ "Alta influencia / Baja dependencia",
      Influencia <  median_infl & Dependencia >= median_dep ~ "Baja influencia / Alta dependencia",
      TRUE                                                   ~ "Baja influencia / Baja dependencia"
    )
  )

# Gráfico influencia–dependencia
ggplot(actores, aes(x = Influencia, y = Dependencia)) +
  # Puntos de actores
  geom_point(aes(color = Tipo),
             size = 4, alpha = 0.9) +
  
  # Etiquetas con el código de actor (A1, A2, etc.)
  geom_text_repel(aes(label = name),
                  size = 4,
                  fontface = "bold",
                  max.overlaps = 20) +
  
  # Líneas de las medianas (cuadrantes)
  geom_vline(xintercept = median_infl,
             linetype = "dashed", alpha = 0.5) +
  geom_hline(yintercept = median_dep,
             linetype = "dashed", alpha = 0.5) +
  
  # Ejes y límites
  scale_x_continuous(breaks = 4:9, limits = c(4, 9.5)) +
  scale_y_continuous(breaks = 4:9, limits = c(4, 9.5)) +
  
  labs(
    title    = "Diagrama de influencia vs dependencia",
    subtitle = "Gobernanza de ciberseguridad en América Latina (ejemplo MACTOR)",
    x        = "Influencia (suma de filas de la MID)",
    y        = "Dependencia (suma de columnas de la MID)",
    color    = "Tipo de actor"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 11),
    axis.title.x  = element_text(face = "bold"),
    axis.title.y  = element_text(face = "bold"),
    legend.position = "bottom",
    legend.box      = "horizontal"
  )

########################################################
# 5. Matriz actores–objetivos (2MAO)
########################################################

# Objetivos:
# O1 – Fortalecer capacidades estatales de ciberdefensa
# O2 – Proteger derechos humanos y privacidad
# O3 – Impulsar cooperación internacional y estándares
# O4 – Co-regulación con sector privado
# O5 – Combatir cibercrimen y desinformación
# O6 – Fomentar innovación y economía digital

objetivos <- c("O1_Ciberdefensa",
               "O2_DDHH_Privacidad",
               "O3_Cooperacion",
               "O4_Coregulacion",
               "O5_Cibercrimen",
               "O6_Innovacion")

mao <- matrix(
  c(
    #  O1 O2 O3 O4 O5 O6
    3,  1,  2,  2,  3,  2,  # A1 – Gobiernos
    2,  0,  1,  1,  3,  1,  # A2 – Seguridad
    2,  1,  1,  3,  2,  3,  # A3 – Infraestructura
    1,  0,  1,  3,  1,  3,  # A4 – Big Tech
    1,  3,  2,  0,  1,  1,  # A5 – OSC
    2,  2,  3,  1,  2,  1   # A6 – Organismos int.
  ),
  nrow = 6,
  byrow = TRUE
)

rownames(mao) <- actores$name
colnames(mao) <- objetivos

mao  # matriz actores–objetivos

########################################################
# 6. Cálculo de convergencias entre actores
########################################################

# Creamos todos los pares de actores (combinaciones de 2)
pares <- t(combn(rownames(mao), 2))

# Función de convergencia simple:
# producto escalar de los vectores de objetivos
conv_valores <- apply(
  pares,
  1,
  function(par) {
    a <- par[1]
    b <- par[2]
    sum(mao[a, ] * mao[b, ])
  }
)

convergencias <- tibble(
  from = pares[, 1],
  to   = pares[, 2],
  Convergencia = conv_valores
)

# Definimos un umbral para "convergencia fuerte"
threshold_strong <- 18

convergencias <- convergencias %>%
  mutate(
    Tipo_relacion = case_when(
      Convergencia >= threshold_strong ~ "Convergencia fuerte",
      TRUE                             ~ "Convergencia moderada"
    )
  )

convergencias

########################################################
# 7. Grafo de convergencias (sociograma)
########################################################

# Para igraph, la columna de nombre del vértice debe ser 'name'
vertices <- actores  # ya tiene 'name'

# Creamos un grafo no dirigido
g <- graph_from_data_frame(
  d = convergencias,
  directed = FALSE,
  vertices = vertices
)

# Layout de fuerza (Fruchterman-Reingold)
set.seed(123)  # reproducible
layout_fr <- create_layout(g, layout = "fr")

# Gráfico de convergencias
ggraph(layout_fr) +
  # Aristas (relaciones de convergencia)
  geom_edge_link(aes(
    width = Convergencia,
    color = Tipo_relacion
  ),
  alpha = 0.8,
  show.legend = TRUE) +
  
  # Nodos (actores)
  geom_node_point(aes(color = Tipo),
                  size = 6,
                  alpha = 0.9) +
  
  # Etiquetas de los nodos (códigos A1...A6)
  geom_node_text(aes(label = name),
                 vjust = -1,
                 size = 4,
                 fontface = "bold") +
  
  scale_edge_width(range = c(0.5, 2.5)) +
  
  labs(
    title     = "Diagrama de convergencias entre actores",
    subtitle  = "Gobernanza de ciberseguridad en América Latina (ejemplo MACTOR)",
    edge_width = "Intensidad de convergencia",
    edge_color = "Tipo de relación",
    color      = "Tipo de actor"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 11),
    legend.position = "bottom",
    legend.box      = "horizontal",
    axis.text  = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank()
  )

########################################################
# FIN DEL SCRIPT
########################################################
