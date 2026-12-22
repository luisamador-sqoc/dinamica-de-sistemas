# ======================================================================
# Proyecta a 30 años la adopción de vehículos eléctricos en CDMX bajo tres escenarios.
#
# Entradas: ninguna
# Salidas: en pantalla
# Paquetes: deSolve, ggplot2
# Ejecutar desde la carpeta principal del repositorio.
# ======================================================================

library(deSolve)
library(ggplot2)

# Modelo de dinámica de sistemas
modelo_VE <- function(t, estado, parametros) {
  with(as.list(c(estado, parametros)), {
    
    # Tasa de adopción ajustada por infraestructura y producción
    tasa_adopcion <- beta * VE * (Infra / 100) * (Produccion / produccion_max) * (1 - VE / capacidad_max)
    
    # Cambios en infraestructura y producción
    dInfra <- gamma * Infra * (1 - Infra / 100)
    dProduccion <- delta * Produccion * (1 - Produccion / produccion_max)
    
    dVE <- tasa_adopcion
    return(list(c(dVE, dInfra, dProduccion)))
  })
}

# Condiciones iniciales
estado_inicial <- c(VE = 1000, Infra = 20, Produccion = 20000)
tiempo <- seq(0, 30, by = 0.1)  # 30 años

# Parámetros base
capacidad_max <- 200000
produccion_max <- 150000

# Escenario 1: Producción china x3
params1 <- c(beta = 0.05, capacidad_max = capacidad_max,
             gamma = 0.03, delta = 0.1, produccion_max = produccion_max * 3)

# Escenario 2: Infraestructura mejora 50%
params2 <- c(beta = 0.05, capacidad_max = capacidad_max,
             gamma = 0.05, delta = 0.05, produccion_max = produccion_max)

# Escenario 3: Producción x3 e infraestructura +50%
params3 <- c(beta = 0.05, capacidad_max = capacidad_max,
             gamma = 0.05, delta = 0.1, produccion_max = produccion_max * 3)

# Correr simulaciones
res1 <- as.data.frame(ode(y = estado_inicial, times = tiempo, func = modelo_VE, parms = params1))
res2 <- as.data.frame(ode(y = estado_inicial, times = tiempo, func = modelo_VE, parms = params2))
res3 <- as.data.frame(ode(y = estado_inicial, times = tiempo, func = modelo_VE, parms = params3))

# Agregar columnas para identificar escenario
res1$Escenario <- "Producción x3"
res2$Escenario <- "Infraestructura +50%"
res3$Escenario <- "Ambos factores"

# Unir resultados
todos <- rbind(res1, res2, res3)

# Graficar evolución de vehículos eléctricos
ggplot(todos, aes(x = time, y = VE, color = Escenario)) +
  geom_line(size = 1.2) +
  labs(title = "Proyección de Adopción de Vehículos Eléctricos en CDMX",
       x = "Años", y = "Número de Vehículos Eléctricos") +
  theme_minimal() +
  theme(text = element_text(size = 13))
