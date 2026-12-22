# ======================================================================
# Diagrama causal y simulación de tres escenarios de aranceles entre México y EE.UU. a 90 días, con gráficos y tablas de variación.
#
# Entradas: ninguna
# Salidas: en pantalla
# Paquetes: DiagrammeR, deSolve, dplyr, ggplot2, tidyr
# Nota: Versión más reciente de los tres modelos de comercio (abril de 2025).
# Ejecutar desde la carpeta principal del repositorio.
# ======================================================================

library(deSolve)
library(ggplot2)
library(dplyr)
library(tidyr)
library(DiagrammeR)

# Propuesta gráfica del modelo ####
grViz("digraph G {
  graph [layout = dot]

  node [shape = ellipse, style = filled, fillcolor = lightblue]

  # Definición de nodos
  Tariff_US [label = 'Aranceles EE.UU.']
  Tariff_MX [label = 'Aranceles México']
  Exports_MX [label = 'Exportaciones MX']
  Exports_US [label = 'Exportaciones EE.UU.']
  TradeBalance_MX [label = 'Balanza Comercial MX']
  TradeBalance_US [label = 'Balanza Comercial EE.UU.']
  PIB_MX [label = 'PIB México']
  PIB_US [label = 'PIB EE.UU.']
  IED_MX [label = 'Inversión Extranjera MX']
  IED_US [label = 'Inversión Extranjera EE.UU.']
  Employment_MX [label = 'Empleo MX']
  Employment_US [label = 'Empleo EE.UU.']
  Productivity_MX [label = 'Productividad MX']
  Productivity_US [label = 'Productividad EE.UU.']
  Inflation_MX [label = 'Inflación MX']
  Inflation_US [label = 'Inflación EE.UU.']
  TariffRevenue_US [label = 'Recaudación EE.UU.']
  TariffRevenue_MX [label = 'Recaudación México']

  # Relaciones múltiples
  Tariff_US -> Exports_MX [label='-']
  Tariff_US -> TradeBalance_MX [label='-']
  Tariff_US -> IED_MX [label='-']
  Tariff_US -> Inflation_MX [label='+']
  Tariff_US -> TariffRevenue_US [label='+']
  
  Tariff_MX -> Exports_US [label='-']
  Tariff_MX -> TradeBalance_US [label='-']
  Tariff_MX -> IED_US [label='-']
  Tariff_MX -> Inflation_US [label='+']
  Tariff_MX -> TariffRevenue_MX [label='+']
  
  TariffRevenue_US -> PIB_US [label='+']
  TariffRevenue_MX -> PIB_MX [label='+']

  Exports_MX -> TradeBalance_MX [label='+']
  Exports_US -> TradeBalance_US [label='+']
  
  TradeBalance_MX -> PIB_MX [label='+']
  TradeBalance_MX -> IED_MX [label='+']
  TradeBalance_MX -> Inflation_MX [label='+']
  
  TradeBalance_US -> PIB_US [label='+']
  TradeBalance_US -> IED_US [label='+']
  TradeBalance_US -> Inflation_US [label='+']
  
  PIB_MX -> Employment_MX [label='+']
  PIB_MX -> IED_MX [label='+']
  PIB_MX -> Inflation_MX [label='+']
  PIB_MX -> Productivity_MX [label='+']
  
  PIB_US -> Employment_US [label='+']
  PIB_US -> IED_US [label='+']
  PIB_US -> Inflation_US [label='+']
  PIB_US -> Productivity_US [label='+']
  
  IED_MX -> Productivity_MX [label='+']
  IED_MX -> Employment_MX [label='+']
  
  IED_US -> Productivity_US [label='+']
  IED_US -> Employment_US [label='+']
  
  Productivity_MX -> Employment_MX [label='+']
  Productivity_MX -> PIB_MX [label='+']
  
  Productivity_US -> Employment_US [label='+']
  Productivity_US -> PIB_US [label='+']
  
  # Relaciones entre economías
  TradeBalance_MX -> TradeBalance_US [label='-']
  TradeBalance_US -> TradeBalance_MX [label='-']
  Exports_MX -> Exports_US [label='-']
  Exports_US -> Exports_MX [label='-']
  PIB_MX -> PIB_US [label='+']
  PIB_US -> PIB_MX [label='+']
  IED_MX -> IED_US [label='+']
  IED_US -> IED_MX [label='+']
}")


# Modelación de simulación de escenarios ####
# Condiciones iniciales basadas en datos reales
init_state <- c(
  Exports_MX = 495000,  # Exportaciones de México en 2024
  Exports_US = 2300000, # Exportaciones de EE.UU. en 2024
  PIB_MX = 1500000,  # PIB de México en 2024
  PIB_US = 27500000, # PIB de EE.UU. en 2024
  IED_MX = 32000,  # Inversión Extranjera Directa en México en 2024
  IED_US = 360000, # Inversión Extranjera Directa en EE.UU. en 2024
  Employment_MX = 58000,  # Empleo en México (miles de personas)
  Employment_US = 165000, # Empleo en EE.UU. (miles de personas)
  Inflation_MX = 107, # Índice de inflación en México (base 100)
  Inflation_US = 105, # Índice de inflación en EE.UU. (base 100)
  Productivity_MX = 100, # Productividad inicial base 100
  Productivity_US = 100  # Productividad inicial base 100
)

# Parámetros del modelo
parms <- list(
  alpha_trade_MX = 0.0001, beta_trade_MX = 0.5,
  alpha_trade_US = 0.0001, beta_trade_US = 0.5,
  lambda_pib_MX = 0.001, mu_MX = 0.00005,
  lambda_pib_US = 0.001, mu_US = 0.00005,
  alpha_ied_MX = 0.0001, beta_ied_MX = 0.5,
  alpha_ied_US = 0.0001, beta_ied_US = 0.5,
  iota_emp_MX = 0.0001, iota_emp_US = 0.0001,
  alpha_prod_MX = 0.0001, investment_prod_MX = 0.0005,
  alpha_prod_US = 0.0001, investment_prod_US = 0.0005,
  epsilon_infl_mx = 0.0001, eta_infl_mx = 0.0001, sector_norm_MX = 1e6,
  epsilon_infl_us = 0.0001, eta_infl_us = 0.0001, sector_norm_US = 1.2e6,
  div_boost = 0.0005,
  scenario = 1,
  gamma = 0.00002,  # Impacto del PIB de EE.UU. en el PIB de México y viceversa
  delta = 0.00001,  # Impacto del PIB del otro país en la inversión extranjera
  theta = 0.00005   # Impacto de la inflación del otro país
)

# Modelo de dinámica de sistemas
model_sep <- function(t, state, parms) {
  # Definir aranceles según el escenario
  tariff_US <- 0
  tariff_MX <- 0
  # USA aumenta aranceles al 25% desde el día 1.
  # El día 7 los elimina (vuelven a 0%).
  # México no cambia los aranceles (se mantienen en 0%).
  if (parms$scenario == 1) {
    tariff_US <- ifelse(t >= 1 & t < 7, 25, 0)
    tariff_MX <- 0
  }
  # USA sube los aranceles al 25% el día 1 y los mantiene todo el periodo.
  # México responde el día 7 con aranceles del 25% también. Y así se conservan
  if (parms$scenario == 2) {
    tariff_US <- 25
    tariff_MX <- ifelse(t >= 7, 25, 0)
  }
  # USA sube al 25% el día 1.
  # México sube al 25% el día 7.
  # USA sube al 35% el día 8.
  # México iguala al 35% el día 9.
  # USA sube al 50% el día 10.
  # México iguala al 50% el día 11 y ambos mantienen este nivel el resto del periodo.
  if (parms$scenario == 3) {
    tariff_US <- ifelse(t >= 10, 50, ifelse(t >= 8, 35, ifelse(t >= 1, 25, 0)))
    tariff_MX <- ifelse(t >= 11, 50, ifelse(t >= 9, 35, ifelse(t >= 7, 25, 0)))
  }
  
  with(as.list(c(state, parms)), {
    
    # Cálculo de ingresos por aranceles para cada país
    TariffRevenue_US <- tariff_US * Exports_MX / 100
    TariffRevenue_MX <- tariff_MX * Exports_US / 100
    
    # Cambio en las exportaciones
    dExports_MX <- -alpha_trade_MX * tariff_US * Exports_MX + 
      beta_trade_MX * (100 - tariff_US) * (Productivity_MX / 100) * (PIB_MX / 1e6)
    dExports_US <- -alpha_trade_US * tariff_MX * Exports_US + 
      beta_trade_US * (100 - tariff_MX) * (Productivity_US / 100) * (PIB_US / 1e6)
    
    # Saldo de la balanza comercial
    TradeBalance_MX <- Exports_MX - Exports_US
    TradeBalance_US <- Exports_US - Exports_MX
    
    # Cambio en el PIB de México y EE.UU. ahora considerando interdependencia
    dPIB_MX <- lambda_pib_MX * ((TradeBalance_MX - abs(dExports_MX)) + IED_MX + 
                                  TariffRevenue_MX) * (Productivity_MX / 100) - 
      mu_MX * PIB_MX + gamma * PIB_US
    dPIB_US <- lambda_pib_US * (TradeBalance_US + IED_US + TariffRevenue_US) * 
      (Productivity_US / 100) - mu_US * PIB_US + gamma * PIB_MX
    
    # Cambio en la IED en México y EE.UU. con influencia del PIB del otro país
    dIED_MX <- beta_ied_MX * (100 - tariff_US) * (Productivity_MX / 100) * (PIB_MX / 1e6) - 
      alpha_ied_MX * tariff_US * IED_MX + delta * PIB_US
    dIED_US <- beta_ied_US * (100 - tariff_MX) * (Productivity_US / 100) * (PIB_US / 1e6) - 
      alpha_ied_US * tariff_MX * IED_US + delta * PIB_MX
    
    # Cambio en el empleo
    dEmployment_MX <- iota_emp_MX * (PIB_MX - Employment_MX) * (Productivity_MX / 100)
    dEmployment_US <- iota_emp_US * (PIB_US - Employment_US) * (Productivity_US / 100)
    
    # Cambio en la productividad
    dProductivity_MX <- alpha_prod_MX * (((Employment_MX / PIB_MX) * 100) - Productivity_MX) + 
      investment_prod_MX * IED_MX / 1e6 - 0.0001 * tariff_US
    dProductivity_US <- alpha_prod_US * (((Employment_US / PIB_US) * 100) - Productivity_US) + 
      investment_prod_US * IED_US / 1e6 - 0.0001 * tariff_US
    
    # Cambio en la inflación de México y EE.UU. con influencia cruzada
    dInflation_MX <- epsilon_infl_mx * ((TradeBalance_MX - abs(dExports_MX)) / sector_norm_MX + PIB_MX / 1e6) - 
      eta_infl_mx * (Inflation_MX - 100) + theta * Inflation_US + 0.0001 * abs(dExports_MX)
    dInflation_US <- epsilon_infl_us * (TradeBalance_US / sector_norm_US + PIB_US / 1e6) - 
      eta_infl_us * (Inflation_US - 100) + theta * Inflation_MX + 0.0001 * tariff_US
    
    # Retornar la lista de derivadas en el mismo orden que el vector de estado.
    list(c(dExports_MX, dExports_US, dPIB_MX, dPIB_US, dIED_MX, dIED_US, 
           dEmployment_MX, dEmployment_US, dInflation_MX, dInflation_US, 
           dProductivity_MX, dProductivity_US))
  })
}

# Simulación de escenarios
times <- seq(0, 90, by = 1) # 3 meses, cambios por día
scenarios <- c(1, 2, 3)
results_list <- list()

for(s in scenarios) {
  parms$scenario <- s  # Asignar el escenario actual
  out <- ode(y = init_state, times = times, func = model_sep, parms = parms, method = "rk4")
  df <- as.data.frame(out)
  df$scenario <- paste("Escenario", s)  # Agregar etiqueta del escenario
  results_list[[paste0("Escenario_", s)]] <- df
}

# Combinar resultados en un solo data frame
results <- bind_rows(results_list)
head(results)

# GRÁFICOS ####

# Gráfico 1: Evolución del PIB para México y EE.UU. con doble eje
# Preparar datos para PIB
results_long_pib <- results %>%
  pivot_longer(cols = c(PIB_MX, PIB_US),
               names_to = "Economia", values_to = "PIB")

# Calcular máximos para definir el factor de escalado
max_mex <- results_long_pib %>% 
  filter(Economia == "PIB_MX") %>% 
  summarise(max_val = max(PIB)) %>% pull(max_val)
max_us <- results_long_pib %>% 
  filter(Economia == "PIB_US") %>% 
  summarise(max_val = max(PIB)) %>% pull(max_val)
# Para este gráfico, queremos que el eje primario (izquierdo) sea PIB de EE.UU.
scaling_factor <- max_us / max_mex

results_long_pib <- results_long_pib %>%
  mutate(PIB_plot = if_else(Economia == "PIB_US", PIB, PIB * scaling_factor))

ggplot(results_long_pib, aes(x = time, y = PIB_plot, color = scenario, linetype = Economia)) +
  geom_line(size = 1) +
  scale_color_manual(values = c("#FFC300", "#FF8C00", "#FF4500")) +
  scale_y_continuous(name = "PIB EE.UU. (millones de dólares)",
                     sec.axis = sec_axis(~ . / scaling_factor,
                                         name = "PIB México (millones de dólares)")) +
  labs(title = "Evolución del PIB", x = "Tiempo (días)") +
  theme_minimal() +
  theme(legend.position = "bottom")



# Gráfico 2: Evolución de la Inflación con doble eje
results_long_inflation <- results %>%
  pivot_longer(cols = c(Inflation_MX, Inflation_US),
               names_to = "Economia", values_to = "Inflation")
# Queremos el eje primario (izquierdo) para EE.UU.
max_us_infl <- results_long_inflation %>% 
  filter(Economia == "Inflation_US") %>% summarise(max_val = max(Inflation)) %>% pull(max_val)
max_mex_infl <- results_long_inflation %>% 
  filter(Economia == "Inflation_MX") %>% summarise(max_val = max(Inflation)) %>% pull(max_val)
scaling_factor_infl <- max_us_infl / max_mex_infl

results_long_inflation <- results_long_inflation %>%
  mutate(Inflation_plot = if_else(Economia == "Inflation_US", Inflation, Inflation * scaling_factor_infl))

ggplot(results_long_inflation, aes(x = time, y = Inflation_plot, color = scenario, linetype = Economia)) +
  geom_line(size = 1) + scale_color_manual(values = c("#FFC300", "#FF8C00", "#FF4500")) +
  scale_y_continuous(name = "Inflación EE.UU. (índice base 100)",
                     sec.axis = sec_axis(~ . / scaling_factor_infl,
                                         name = "Inflación México (índice base 100)")) +
  labs(title = "Evolución de la Inflación", x = "Tiempo (días)") +
  theme_minimal() +
  theme(legend.position = "bottom")

# Gráfico 3
# Preparar datos para Productividad
results_long_prod <- results %>%
  pivot_longer(cols = c(Productivity_MX, Productivity_US),
               names_to = "Economia", values_to = "Productividad")

# Calcular máximos para definir el factor de escalado
max_mex <- results_long_prod %>% 
  filter(Economia == "Productivity_MX") %>% 
  summarise(max_val = max(Productividad)) %>% pull(max_val)
max_us <- results_long_prod %>% 
  filter(Economia == "Productivity_US") %>% 
  summarise(max_val = max(Productividad)) %>% pull(max_val)

# Para este gráfico, queremos que el eje primario (izquierdo) sea Productividad de EE.UU.
scaling_factor <- max_us / max_mex

results_long_prod <- results_long_prod %>%
  mutate(Productividad_plot = if_else(Economia == "Productivity_US", Productividad, Productividad * scaling_factor))

# Graficar
ggplot(results_long_prod, aes(x = time, y = Productividad_plot, color = scenario, linetype = Economia)) +
  geom_line(size = 1) +   scale_color_manual(values = c("#FFC300", "#FF8C00", "#FF4500")) +
  scale_y_continuous(name = "Productividad EE.UU. (Índice base 100)",
                     sec.axis = sec_axis(~ . / scaling_factor,
                                         name = "Productividad México (Índice base 100)")) +
  labs(title = "Evolución de la Productividad", x = "Tiempo (días)") +
  theme_minimal() +
  theme(legend.position = "bottom")

# TABLAS DE VARIACIÓN PERCENTUAL ####

# Tabla de variación del PIB (porcentaje de pérdida respecto a día 0)
pib_inicial <- results %>%
  filter(time == 0) %>%
  select(scenario, PIB_MX, PIB_US) %>%
  pivot_longer(cols = c(PIB_MX, PIB_US),
               names_to = "Economia", values_to = "PIB_inicial")
pib_final <- results %>%
  filter(time == max(time)) %>%
  select(scenario, PIB_MX, PIB_US) %>%
  pivot_longer(cols = c(PIB_MX, PIB_US),
               names_to = "Economia", values_to = "PIB_final")

pib_variation <- pib_inicial %>%
  inner_join(pib_final, by = c("scenario", "Economia")) %>%
  mutate(Perdida_PIB_Porcentual = ((PIB_inicial - PIB_final) / PIB_inicial) * 100) %>%
  select(scenario, Economia, Perdida_PIB_Porcentual)

pib_variation %>%
  pivot_wider(names_from = Economia, values_from = Perdida_PIB_Porcentual) %>%
  rename(Escenario = scenario) %>%
  mutate(PIB_US = paste0(round(-PIB_US, 2), "%"),
         PIB_MX = paste0(round(-PIB_MX, 2), "%"))

# Tabla de variación de la Inflación (porcentaje de cambio respecto a día 0)
infl_inicial <- results %>%
  filter(time == 0) %>%
  select(scenario, Inflation_MX, Inflation_US) %>%
  pivot_longer(cols = c(Inflation_MX, Inflation_US),
               names_to = "Economia", values_to = "Infl_inicial")
infl_final <- results %>%
  filter(time == max(time)) %>%
  select(scenario, Inflation_MX, Inflation_US) %>%
  pivot_longer(cols = c(Inflation_MX, Inflation_US),
               names_to = "Economia", values_to = "Infl_final")

infl_variation <- infl_inicial %>%
  inner_join(infl_final, by = c("scenario", "Economia")) %>%
  mutate(Change = ((Infl_final - Infl_inicial) / Infl_inicial) * 100) %>%
  select(scenario, Economia, Change)

infl_variation %>%
  pivot_wider(names_from = Economia, values_from = Change) %>%
  rename(Escenario = scenario) %>%
  mutate(Inflation_US = paste0(round(Inflation_US, 2), "%"),
         Inflation_MX = paste0(round(Inflation_MX, 2), "%"))

# Filtrar valores iniciales y finales de productividad
prod_inicial <- results %>%
  filter(time == 0) %>%
  select(scenario, Productivity_MX, Productivity_US) %>%
  pivot_longer(cols = c(Productivity_MX, Productivity_US),
               names_to = "Economia", values_to = "Productividad_inicial")

prod_final <- results %>%
  filter(time == max(time)) %>%
  select(scenario, Productivity_MX, Productivity_US) %>%
  pivot_longer(cols = c(Productivity_MX, Productivity_US),
               names_to = "Economia", values_to = "Productividad_final")

# Calcular variación porcentual
prod_variation <- prod_inicial %>%
  inner_join(prod_final, by = c("scenario", "Economia")) %>%
  mutate(Cambio_Productividad_Porcentual = ((Productividad_final - Productividad_inicial) / Productividad_inicial) * 100) %>%
  select(scenario, Economia, Cambio_Productividad_Porcentual)

# Reestructurar en formato ancho y formatear
prod_variation %>%
  pivot_wider(names_from = Economia, values_from = Cambio_Productividad_Porcentual) %>%
  rename(Escenario = scenario) %>%
  mutate(Productivity_US = paste0(round(Productivity_US, 2), "%"),
         Productivity_MX = paste0(round(Productivity_MX, 2), "%"))


