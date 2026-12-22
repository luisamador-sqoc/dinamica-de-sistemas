# ======================================================================
# Variante del modelo de comercio con más interdependencias entre variables.
#
# Entradas: ninguna
# Salidas: en pantalla
# Paquetes: deSolve, dplyr, ggplot2, tidyr
# Nota: Al original le faltaba la llave que cierra model_sep(); se agregó aquí.
# Ejecutar desde la carpeta principal del repositorio.
# ======================================================================

# Modelo más complejo e interconectado


library(deSolve)
library(ggplot2)
library(dplyr)
library(tidyr)

# Condiciones iniciales basadas en datos reales (millones de dólares/personas)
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
  alpha_trade_MX = 0.00001, beta_trade_MX = 0.5,
  alpha_trade_US = 0.00001, beta_trade_US = 0.5,
  lambda_pib_MX = 0.0001, mu_MX = 0.00005,
  lambda_pib_US = 0.0001, mu_US = 0.00005,
  alpha_ied_MX = 0.00001, beta_ied_MX = 0.5,
  alpha_ied_US = 0.00001, beta_ied_US = 0.5,
  iota_emp_MX = 0.0001, iota_emp_US = 0.0001,
  alpha_prod_MX = 0.0001, investment_prod_MX = 0.0005,
  alpha_prod_US = 0.0001, investment_prod_US = 0.0005,
  epsilon_infl_mx = 0.0001, eta_infl_mx = 0.0001, sector_norm_MX = 1e6,
  epsilon_infl_us = 0.0001, eta_infl_us = 0.0001, sector_norm_US = 1.2e6,
  div_boost = 0.0005,
  scenario = 1
)

# Modelo de dinámica de sistemas
model_sep <- function(t, state, parms) {
  tariff_US <- if(t >= 30) 25 else 10
  tariff_MX <- if(parms$scenario %in% c(2, 3) && t >= 37) 25 else 0
  diversification_boost <- if(parms$scenario == 3 && t >= 37) parms$div_boost else 0
  
with(as.list(c(state, parms)), {

    # Cambio en las exportaciones de México: 
    # Disminuyen por los aranceles de EE.UU. y aumentan con la productividad y el PIB.
    dExports_MX <- -alpha_trade_MX * tariff_US * Exports_MX + 
                   beta_trade_MX * (100 - tariff_US) * (Productivity_MX / 100) * (PIB_MX / 1e6)
    
    # Si el escenario es 3 y ha pasado el día 37, se activa un impulso adicional por diversificación.
    if(parms$scenario == 3 && t >= 37) {
        dExports_MX <- dExports_MX + diversification_boost * Exports_MX
    }

    # Cambio en las exportaciones de EE.UU.:
    # Se reduce por los aranceles de México y aumenta con la productividad y el PIB de EE.UU.
    dExports_US <- -alpha_trade_US * tariff_MX * Exports_US + 
                   beta_trade_US * (100 - tariff_MX) * (Productivity_US / 100) * (PIB_US / 1e6)

    # Saldo de la balanza comercial de México y EE.UU.
    TradeBalance_MX <- Exports_MX - Exports_US
    TradeBalance_US <- Exports_US - Exports_MX

    # Cambio en el PIB de México:
    # Crece con el saldo de la balanza comercial y la inversión extranjera directa (IED),
    # ajustado por la productividad. Se reduce por una tasa de depreciación.
    dPIB_MX <- lambda_pib_MX * (TradeBalance_MX + IED_MX) * (Productivity_MX / 100) - mu_MX * PIB_MX

    # Cambio en el PIB de EE.UU. con la misma lógica.
    dPIB_US <- lambda_pib_US * (TradeBalance_US + IED_US) * (Productivity_US / 100) - mu_US * PIB_US

    # Cambio en la IED en México:
    # Aumenta con la productividad y el PIB, pero se reduce con los aranceles de EE.UU.
    dIED_MX <- beta_ied_MX * (100 - tariff_US) * (Productivity_MX / 100) * (PIB_MX / 1e6) - 
               alpha_ied_MX * tariff_US * IED_MX

    # Cambio en la IED en EE.UU. con la misma lógica.
    dIED_US <- beta_ied_US * (100 - tariff_MX) * (Productivity_US / 100) * (PIB_US / 1e6) - 
               alpha_ied_US * tariff_MX * IED_US

    # Cambio en el empleo en México:
    # Se ajusta hacia el nivel que dicta el PIB y se ve influenciado por la productividad.
    dEmployment_MX <- iota_emp_MX * (PIB_MX - Employment_MX) * (Productivity_MX / 100)

    # Cambio en el empleo en EE.UU. con la misma lógica.
    dEmployment_US <- iota_emp_US * (PIB_US - Employment_US) * (Productivity_US / 100)

    # Cambio en la productividad de México:
    # Se ajusta en función de la relación empleo/PIB y recibe un impulso por la IED.
    dProductivity_MX <- alpha_prod_MX * (((Employment_MX / PIB_MX) * 100) - Productivity_MX) + 
                        investment_prod_MX * IED_MX / 1e6

    # Cambio en la productividad de EE.UU. con la misma lógica.
    dProductivity_US <- alpha_prod_US * (((Employment_US / PIB_US) * 100) - Productivity_US) + 
                        investment_prod_US * IED_US / 1e6

    # Cambio en la inflación de México:
    # Se ve afectada por el saldo comercial y el PIB, y ajustada por un término de control.
    dInflation_MX <- epsilon_infl_mx * (TradeBalance_MX / sector_norm_MX + PIB_MX / 1e6) - 
                     eta_infl_mx * (Inflation_MX - 100)

    # Cambio en la inflación de EE.UU. con la misma lógica.
    dInflation_US <- epsilon_infl_us * (TradeBalance_US / sector_norm_US + PIB_US / 1e6) - 
                     eta_infl_us * (Inflation_US - 100)

    # Retornar la lista de derivadas en el mismo orden que el vector de estado.
    list(c(dExports_MX, dExports_US, dPIB_MX, dPIB_US, dIED_MX, dIED_US, 
           dEmployment_MX, dEmployment_US, dInflation_MX, dInflation_US, 
           dProductivity_MX, dProductivity_US))
})
}


# Simulación de escenarios
times <- seq(0, 180, by = 1)
scenarios <- c(1, 2, 3)
results_list <- list()

for(s in scenarios) {
  parms$scenario <- s
  out <- ode(y = init_state, times = times, func = model_sep, parms = parms, method = "rk4")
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



