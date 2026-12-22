# ======================================================================
# Modelo de aranceles con retroalimentación entre comercio, PIB, inversión, empleo, productividad e inflación, a 180 días.
#
# Entradas: ninguna
# Salidas: en pantalla
# Paquetes: deSolve, dplyr, ggplot2, tidyr
# Ejecutar desde la carpeta principal del repositorio.
# ======================================================================

# Modelo que funciona optimamente

library(deSolve)
library(ggplot2)
library(dplyr)
library(tidyr)

# Modelo de dinámica de sistemas actualizado con feedback recursivo
model_sep <- function(t, state, parms) {
  
  # --- Dinámica de aranceles según escenario ---
  # Arancel de EE.UU. sobre productos mexicanos: baseline 10%, aumenta a 25% a partir del día 30
  tariff_US <- if(t >= 30) 25 else 10
  
  # Arancel de México sobre productos de EE.UU.
  tariff_MX <- 0
  if(parms$scenario %in% c(2, 3)){
    tariff_MX <- if(t >= 37) 25 else 0
  }
  
  # En escenario 3 se activa un boost de diversificación (que impulsa las exportaciones mexicanas)
  diversification_boost <- 0
  if(parms$scenario == 3 && t >= 37){
    diversification_boost <- parms$div_boost
  }
  
  # --- Extracción de variables de estado ---
  # Comercio bilateral
  Exports_MX <- state["Exports_MX"]
  Exports_US <- state["Exports_US"]
  
  # PIB
  PIB_MX <- state["PIB_MX"]
  PIB_US <- state["PIB_US"]
  
  # IED
  IED_MX <- state["IED_MX"]
  IED_US <- state["IED_US"]
  
  # Empleo
  Employment_MX <- state["Employment_MX"]
  Employment_US <- state["Employment_US"]
  
  # Inflación México
  Infl_ProdCost_MX       <- state["Infl_ProdCost_MX"]
  Infl_ConsumerPrice_MX  <- state["Infl_ConsumerPrice_MX"]
  Infl_MonetaryPolicy_MX <- state["Infl_MonetaryPolicy_MX"]
  Inflation_MX           <- state["Inflation_MX"]  # Índice base 100
  
  # Inflación EE.UU.
  Infl_ProdCost_US       <- state["Infl_ProdCost_US"]
  Infl_ConsumerPrice_US  <- state["Infl_ConsumerPrice_US"]
  Infl_MonetaryPolicy_US <- state["Infl_MonetaryPolicy_US"]
  Inflation_US           <- state["Inflation_US"]  # Índice base 100
  
  # NUEVAS variables: Productividad (índice base 100)
  Productivity_MX <- state["Productivity_MX"]
  Productivity_US <- state["Productivity_US"]
  
  # --- Ecuaciones diferenciales ---
  ## Comercio: Las exportaciones se ven afectadas por el arancel y por la productividad
  dExports_MX <- - parms$alpha_trade_MX * tariff_US * Exports_MX +
    parms$beta_trade_MX * (100 - tariff_US) * (Productivity_MX / 100)
  if(parms$scenario == 3 && t >= 37){
    dExports_MX <- dExports_MX + diversification_boost * Exports_MX
  }
  dExports_US <- - parms$alpha_trade_US * tariff_MX * Exports_US +
    parms$beta_trade_US * (100 - tariff_MX) * (Productivity_US / 100)
  
  # Balances comerciales (para referencia interna)
  TradeBalance_MX <- Exports_MX - Exports_US
  TradeBalance_US <- Exports_US - Exports_MX
  
  ## PIB: se ve afectado por el comercio y la IED; además, un PIB menor repercute en empleo y productividad
  dPIB_MX <- parms$lambda_pib_MX * (TradeBalance_MX + IED_MX) - parms$mu_MX * PIB_MX
  dPIB_US <- parms$lambda_pib_US * (TradeBalance_US + IED_US) - parms$mu_US * PIB_US
  
  ## IED: se incorpora el efecto de la productividad en la capacidad de atraer inversión
  dIED_MX <- parms$beta_ied_MX * (100 - tariff_US) * (Productivity_MX / 100) - parms$alpha_ied_MX * tariff_US * IED_MX
  dIED_US <- parms$beta_ied_US * (100 - tariff_MX) * (Productivity_US / 100) - parms$alpha_ied_US * tariff_MX * IED_US
  
  ## Empleo: se ajusta hacia el nivel que indica el PIB
  dEmployment_MX <- parms$iota_emp_MX * (PIB_MX - Employment_MX)
  dEmployment_US <- parms$iota_emp_US * (PIB_US - Employment_US)
  
  ## PRODUCTIVIDAD: se ajusta en función de la relación Empleo/PIB
  dProductivity_MX <- parms$alpha_prod_MX * (((Employment_MX/PIB_MX)*100) - Productivity_MX)
  dProductivity_US <- parms$alpha_prod_US * (((Employment_US/PIB_US)*100) - Productivity_US)
  
  ## Inflación en México
  dInfl_ProdCost_MX       <- parms$alpha_infl_mx * TradeBalance_MX / parms$sector_norm_MX - parms$beta_infl_mx * (tariff_US + tariff_MX) * Infl_ProdCost_MX
  dInfl_ConsumerPrice_MX  <- parms$gamma_infl_mx * Infl_ProdCost_MX - parms$delta_infl_mx * Infl_ConsumerPrice_MX
  dInfl_MonetaryPolicy_MX <- - parms$theta_infl_mx * (Inflation_MX - 100)
  dInflation_MX           <- parms$epsilon_infl_mx * (Infl_ProdCost_MX + Infl_ConsumerPrice_MX) -
    parms$zeta_infl_mx * Infl_MonetaryPolicy_MX - parms$eta_infl_mx * (Inflation_MX - 100)
  
  ## Inflación en EE.UU.
  dInfl_ProdCost_US       <- parms$alpha_infl_us * TradeBalance_US / parms$sector_norm_US - parms$beta_infl_us * tariff_US * Infl_ProdCost_US
  dInfl_ConsumerPrice_US  <- parms$gamma_infl_us * Infl_ProdCost_US - parms$delta_infl_us * Infl_ConsumerPrice_US
  dInfl_MonetaryPolicy_US <- - parms$theta_infl_us * (Inflation_US - 100)
  dInflation_US           <- parms$epsilon_infl_us * (Infl_ProdCost_US + Infl_ConsumerPrice_US) -
    parms$zeta_infl_us * Infl_MonetaryPolicy_US - parms$eta_infl_us * (Inflation_US - 100)
  
  # Retornar las derivadas en el mismo orden que el vector de estado
  list(c(dExports_MX, dExports_US,
         dPIB_MX, dPIB_US,
         dIED_MX, dIED_US,
         dEmployment_MX, dEmployment_US,
         dInfl_ProdCost_MX, dInfl_ConsumerPrice_MX, dInfl_MonetaryPolicy_MX, dInflation_MX,
         dInfl_ProdCost_US, dInfl_ConsumerPrice_US, dInfl_MonetaryPolicy_US, dInflation_US,
         dProductivity_MX, dProductivity_US))
}

# -----------------------------------------------------
# Condiciones iniciales (valores aproximados)
init_state <- c(
  # Comercio bilateral
  Exports_MX = 350000,
  Exports_US = 400000,
  
  # PIB (en millones de dólares)
  PIB_MX = 1300000,
  PIB_US = 2000000,
  
  # IED (en millones de dólares)
  IED_MX = 100000,
  IED_US = 120000,
  
  # Empleo (número arbitrario)
  Employment_MX = 50000,
  Employment_US = 60000,
  
  # Inflación México (índice base 100)
  Infl_ProdCost_MX = 100,
  Infl_ConsumerPrice_MX = 100,
  Infl_MonetaryPolicy_MX = 100,
  Inflation_MX = 100,
  
  # Inflación EE.UU. (índice base 100)
  Infl_ProdCost_US = 100,
  Infl_ConsumerPrice_US = 100,
  Infl_MonetaryPolicy_US = 100,
  Inflation_US = 100,
  
  # PRODUCTIVIDAD: índice base 100
  Productivity_MX = 100,
  Productivity_US = 100
)

# -----------------------------------------------------
# Parámetros del modelo (incluyendo nuevos parámetros para productividad)
parms <- list(
  # Comercio
  alpha_trade_MX = 0.00001, beta_trade_MX = 0.5,
  alpha_trade_US = 0.00001, beta_trade_US = 0.5,
  
  # PIB
  lambda_pib_MX = 0.0001, mu_MX = 0.00005,
  lambda_pib_US = 0.0001, mu_US = 0.00005,
  
  # IED
  alpha_ied_MX = 0.00001, beta_ied_MX = 0.5,
  alpha_ied_US = 0.00001, beta_ied_US = 0.5,
  
  # Empleo
  iota_emp_MX = 0.0001, iota_emp_US = 0.0001,
  
  # PRODUCTIVIDAD
  alpha_prod_MX = 0.0001,
  alpha_prod_US = 0.0001,
  
  # Inflación México
  alpha_infl_mx = 0.0001, beta_infl_mx = 0.00005, gamma_infl_mx = 0.0001, delta_infl_mx = 0.00005,
  theta_infl_mx = 0.1, epsilon_infl_mx = 0.0001, zeta_infl_mx = 0.0001, eta_infl_mx = 0.0001,
  sector_norm_MX = 1e6,
  
  # Inflación EE.UU.
  alpha_infl_us = 0.0001, beta_infl_us = 0.00004, gamma_infl_us = 0.0001, delta_infl_us = 0.00004,
  theta_infl_us = 0.1, epsilon_infl_us = 0.0001, zeta_infl_us = 0.0001, eta_infl_us = 0.0001,
  sector_norm_US = 1.2e6,
  
  # Boost de diversificación para escenario 3
  div_boost = 0.0005,
  
  # Parámetro para distinguir escenarios: 1, 2 o 3 (se ajusta en la simulación)
  scenario = 1
)

# -----------------------------------------------------
# Vector de tiempo: simular 180 días (6 meses), paso diario
times <- seq(0, 180, by = 1)

# -----------------------------------------------------
# Simulación de los 3 escenarios y almacenamiento de resultados
scenarios <- c(1, 2, 3)
results_list <- list()

for(s in scenarios){
  parms$scenario <- s
  out <- ode(y = init_state, times = times, func = model_sep, parms = parms)
  df <- as.data.frame(out)
  df$scenario <- paste("Escenario", s)
  results_list[[paste0("Escenario_", s)]] <- df
}

# Combinar resultados en un solo data frame
results <- bind_rows(results_list)

# -----------------------------------------------------------------------------
# GRÁFICOS
# -----------------------------------------------------------------------------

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
  scale_y_continuous(name = "PIB EE.UU. (millones de dolares)",
                     sec.axis = sec_axis(~ . / scaling_factor,
                                         name = "PIB México (millones de dolares)")) +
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
  geom_line(size = 1) +
  scale_y_continuous(name = "Inflación EE.UU. (índice base 100)",
                     sec.axis = sec_axis(~ . / scaling_factor_infl,
                                         name = "Inflación México (índice base 100)")) +
  labs(title = "Evolución de la Inflación", x = "Tiempo (días)") +
  theme_minimal() +
  theme(legend.position = "bottom")

# -----------------------------------------------------------------------------
# TABLAS DE VARIACIÓN PERCENTUAL
# -----------------------------------------------------------------------------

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
  mutate(PIB_US = paste0("-", round(PIB_US, 2), "%"),
         PIB_MX = paste0("-", round(PIB_MX, 2), "%"))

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
