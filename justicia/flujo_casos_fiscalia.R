# ======================================================================
# Simula durante un año el flujo de casos en una fiscalía: denuncia, investigación, justicia alternativa, audiencias y sentencias.
#
# Entradas: ninguna
# Salidas: en pantalla
# Paquetes: deSolve, ggplot2
# Nota: Los valores de los cuatro escenarios provienen del Proyecto Integrador Aplicado (2021) del autor.
# Ejecutar desde la carpeta principal del repositorio.
# ======================================================================

#Paso 1: cargar la libreria "deSolve" empleando la funcion library()
library(deSolve)
library(ggplot2)

InitialConditions <- c(denuncias = 10 ,
                       criterios.oportunidad = 0 , 
                       no.ejercicio = 0 , 
                       abstencion.investigar = 0 ,
                       archivo.temporal = 0 , 
                       derivados.MASC = 0 , 
                       acuerdos.reparatorios = 0 ,
                       asuntos.sin.acuerdo = 0 ,
                       en.tramite = 0 ,
                       diligencias.completas = 0 , 
                       carpetas.integradas = 0 ,
                       audiencias.iniciales = 0 ,
                       sobreseidas = 0 , 
                       audiencias.intermedias = 0 , 
                       audiencias.suspension = 0 , 
                       audiencias.procedimiento.abreviado = 0 ,
                       audiencias.juicio.oral = 0 ,
                       sentencias.absolutorias = 0 , 
                       sentencias.condenatorias = 0 )

times <- seq(0, #tiempo inicial
             365, #tiempo final #[dias]
             1)#número de repetición de puntos #[dias]

## Método de integración
intg.method<-c("euler")

Societal.Aging<- function(t, state, parameters) {
  with(as.list(c(state,parameters)), {
    
    ## Variables auxiliares
    capacidad.toma.denuncia <- (fiscales.atencion.temprana*tiempo.destinado.toma.denuncia)/
      tiempo.promedio.toma.denuncia
    capacidad.analisis.criminal <- (analistas.criminales*tiempo.destinado.analisis.criminal)/
      tiempo.promedio.analisis.criminal
    capacidad.mediacion <- (facilitadores.MASC*tiempo.destinado.mediacion)/tiempo.promedio.mediacion
    capacidad.primeras.periciales <- (peritos*tiempo.destinado.primeras.periciales)/
      (tiempo.promedio.primeras.periciales*promedio.primeras.periciales)
    capacidad.primeros.actos.investigacion <- (policias.investigacion*tiempo.destinado.primeros.actos)/
      (tiempo.promedio.primeros.actos*promedio.primeros.actos)
    capacidad.integracion <- (fiscales.investigacion*tiempo.destinado.integracion)/
      tiempo.promedio.integracion
    capacidad.judicializacion <- (fiscales.investigacion*(1-tiempo.destinado.integracion))/
      tiempo.promedio.judicializar
    capacidad.periciales.complementarias <- (peritos*(1-tiempo.destinado.primeras.periciales))/
      (tiempo.promedio.periciales.comp*promedio.periciales.comp)
    capacidad.actos.inv.complementarios <- (policias.investigacion*(1-tiempo.destinado.primeros.actos))/
      (tiempo.promedio.actos.inv.comp*promedio.actos.inv.comp)
    capacidad.suspension.condicional <- (fiscales.litigacion*tiempo.destinado.suspensiones)/
      tiempo.promedio.suspension
    capacidad.procedimiento.abreviado <- (fiscales.litigacion*tiempo.destinado.abreviados)/
      tiempo.promedio.abreviado
    capacidad.juicio.oral <- (fiscales.litigacion*tiempo.destinado.juicios.orales)/
      tiempo.promedio.juicios.orales
    
    ## Variables de flujo
    toma.de.denuncia <- ifelse(capacidad.toma.denuncia>delitos.denunciados, delitos.denunciados, 
                               capacidad.toma.denuncia)
    tasa.criterios.oportunidad <- denuncias*porcentaje.criterio.oportunidad
    tasa.no.ejercicio <- denuncias*porcentaje.no.ejercicio
    tasa.abstencion.investigar <- denuncias*porcentaje.abstencion.investigar
    tasa.archivo.temporal <- denuncias*porcentaje.archivo.temporal
    tasa.reactivacion.UAC <- ifelse(capacidad.analisis.criminal>
                                      (archivo.temporal*porcentaje.reactivacion.UAC) ,
                                    archivo.temporal*porcentaje.reactivacion.UAC, 
                                    capacidad.analisis.criminal) 
    tasa.derivados.MASC <- (denuncias*porcentaje.derivados.MASC)
    tasa.efectividad.MASC <- ifelse(capacidad.mediacion*porcentaje.efectividad.MASC>
                                      (derivados.MASC*porcentaje.efectividad.MASC),
                                    derivados.MASC*porcentaje.efectividad.MASC, 
                                    capacidad.mediacion*porcentaje.efectividad.MASC)
    tasa.inefectividad.MASC <- ifelse(capacidad.mediacion*(1-porcentaje.efectividad.MASC)>
                                        (derivados.MASC*(1-porcentaje.efectividad.MASC)),
                                      derivados.MASC*(1-porcentaje.efectividad.MASC), 
                                      capacidad.mediacion*(1-porcentaje.efectividad.MASC))
    tasa.derivacion.UE <- asuntos.sin.acuerdo
    tasa.investigaciones.iniciales <- denuncias*porcentaje.investigaciones.iniciales
    tasa.periciales.iniciales <- ifelse(capacidad.primeras.periciales>
                                          (en.tramite*porcentaje.periciales.iniciales),
                                        en.tramite*porcentaje.periciales.iniciales,
                                        capacidad.primeras.periciales)
    tasa.primeros.actos.investigacion <- ifelse(capacidad.primeros.actos.investigacion>
                                                  (en.tramite*porcentaje.actos.investigacion),
                                                en.tramite*porcentaje.actos.investigacion,
                                                capacidad.primeros.actos.investigacion)
    tasa.analisis.del.caso <- ifelse(capacidad.integracion>diligencias.completas,
                                     diligencias.completas, capacidad.integracion)
    tasa.judicializacion <- ifelse(capacidad.judicializacion>
                                     (carpetas.integradas*porcentaje.vinculacion.proceso),
                                   carpetas.integradas*porcentaje.vinculacion.proceso,
                                   capacidad.judicializacion)
    tasa.sobreseidas.inicial <- carpetas.integradas*porcentaje.sobreseimiento.iniciales
    tasa.complementaria.periciales <- ifelse(capacidad.periciales.complementarias>
                                               (audiencias.iniciales*porcentaje.periciales.complementarias),
                                             audiencias.iniciales*porcentaje.periciales.complementarias,
                                             capacidad.periciales.complementarias)
    tasa.complementaria.PDI <- ifelse(capacidad.actos.inv.complementarios>
                                        (audiencias.iniciales*porcentaje.actos.inv.complementarios),
                                      audiencias.iniciales*porcentaje.actos.inv.complementarios,
                                      capacidad.actos.inv.complementarios)
    tasa.sobreseidas.intermedia <- audiencias.intermedias*porcentaje.sobreseimiento.intermedia
    tasa.suspension.condicional <- ifelse(capacidad.suspension.condicional>
                                            (audiencias.intermedias*porcentaje.suspensiones.condicionales),
                                          audiencias.intermedias*porcentaje.suspensiones.condicionales,
                                          capacidad.suspension.condicional)
    tasa.procedimiento.abreviado <- ifelse(capacidad.procedimiento.abreviado>
                                             (audiencias.intermedias*porcentaje.procedimientos.abreviados),
                                           audiencias.intermedias*porcentaje.procedimientos.abreviados,
                                           capacidad.procedimiento.abreviado)
    tasa.juicio.oral <- ifelse(capacidad.juicio.oral>(audiencias.intermedias*porcentaje.juicios.orales),
                               audiencias.intermedias*porcentaje.juicios.orales,capacidad.juicio.oral)
    tasa.sentencias.absolutorias <- audiencias.juicio.oral*porcentaje.sentencias.absolutorias
    tasa.sentencias.condenatorias <- audiencias.juicio.oral*(1-porcentaje.sentencias.absolutorias)
    
    ## Variables de estado
    ddenuncias <- toma.de.denuncia-tasa.investigaciones.iniciales-tasa.no.ejercicio-
      tasa.derivados.MASC-tasa.abstencion.investigar-tasa.archivo.temporal-
      tasa.criterios.oportunidad
    dcriterios.oportunidad <- tasa.criterios.oportunidad
    dno.ejercicio <- tasa.no.ejercicio
    dabstencion.investigar <- tasa.abstencion.investigar
    darchivo.temporal <- tasa.archivo.temporal-tasa.reactivacion.UAC
    dderivados.MASC <- tasa.derivados.MASC-tasa.efectividad.MASC-tasa.inefectividad.MASC
    dacuerdos.reparatorios <- tasa.efectividad.MASC
    dasuntos.sin.acuerdo <- tasa.inefectividad.MASC
    den.tramite <- tasa.investigaciones.iniciales+tasa.reactivacion.UAC+tasa.derivacion.UE-
      tasa.periciales.iniciales-tasa.primeros.actos.investigacion
    ddiligencias.completas <- tasa.periciales.iniciales+tasa.primeros.actos.investigacion-
      tasa.analisis.del.caso
    dcarpetas.integradas <- tasa.analisis.del.caso-tasa.judicializacion-tasa.sobreseidas.inicial
    daudiencias.iniciales <- tasa.judicializacion-tasa.complementaria.PDI-
      tasa.complementaria.periciales
    dsobreseidas <- tasa.sobreseidas.inicial+tasa.sobreseidas.intermedia
    daudiencias.intermedias <- tasa.complementaria.PDI+tasa.complementaria.periciales-
      tasa.sobreseidas.intermedia-tasa.suspension.condicional-
      tasa.procedimiento.abreviado-tasa.juicio.oral
    daudiencias.suspension <- tasa.suspension.condicional
    daudiencias.procedimiento.abreviado <- tasa.procedimiento.abreviado
    daudiencias.juicio.oral <- tasa.juicio.oral-tasa.sentencias.absolutorias-
      tasa.sentencias.condenatorias
    dsentencias.absolutorias <- tasa.sentencias.absolutorias
    dsentencias.condenatorias <- tasa.sentencias.condenatorias
    
    ## Lista de variables para analizar
    list(c(ddenuncias, dcriterios.oportunidad, dno.ejercicio, 
           dabstencion.investigar, darchivo.temporal, dderivados.MASC, 
           dacuerdos.reparatorios, dasuntos.sin.acuerdo, den.tramite, 
           ddiligencias.completas, dcarpetas.integradas, daudiencias.iniciales, 
           dsobreseidas, daudiencias.intermedias, daudiencias.suspension, 
           daudiencias.procedimiento.abreviado, daudiencias.juicio.oral,
           dsentencias.absolutorias, dsentencias.condenatorias), 
         tInvIniciales=tasa.investigaciones.iniciales, 
         tTomaDenuncia=toma.de.denuncia,
         tNoEjercicio=tasa.no.ejercicio, 
         treactUAC=tasa.reactivacion.UAC, 
         tpericiales1=tasa.periciales.iniciales,
         tPDI1=tasa.primeros.actos.investigacion, 
         tjudicializacion=tasa.judicializacion, 
         tSCP=tasa.suspension.condicional, 
         tPA=tasa.procedimiento.abreviado)
  })
}

# Calibración base (escenario 1)
parameters<- c(delitos.denunciados = 10 , #delitos por día
               
               ## Porcentajes de derivación de casos
               porcentaje.reactivacion.UAC = 0.1/100 , # % casos que coinciden con patrones criminales
               porcentaje.efectividad.MASC = 70/100 , # % de casos resueltos por acuerdo reparatorio
               #relacionadas: toma de decisión temprana, donde la suma debe ser = 1
               porcentaje.criterio.oportunidad = 1/100 , # % de decisiones para Criterios de oportunidad
               porcentaje.no.ejercicio = 9/100 , # % de decisiones para No Ejercicio de la Acción Penal
               porcentaje.abstencion.investigar = 10/100 , # % de decisiones para Abstención a Investigar
               porcentaje.archivo.temporal = 40/100 , # % de derivaciones para Archivo Temporal
               porcentaje.derivados.MASC = 15/100 , # % de derivaciones para Justicia Alternativa
               porcentaje.investigaciones.iniciales = 25/100 , # % de investigaciones iniciales
               #relacionadas: investigación inicial, donde la suma debe ser = 1
               porcentaje.periciales.iniciales = 35/100 , # % de casos que requieren periciales iniciales
               porcentaje.actos.investigacion = 65/100 , # % de casos que requieren actos de inv iniciales
               #relacionadas: carpetas integradas, donde la suma no debe superar 1, pero si puede ser menos
               porcentaje.sobreseimiento.iniciales = 5/100 , # % de casos que se sobreseen en inv inicial
               porcentaje.vinculacion.proceso = 80/100 , # % de casos que se vinculan a proceso 
               #relacionadas: audiencias iniciales, donde la suma debe ser = 1
               porcentaje.periciales.complementarias = 25/100 , # % de casos que requieren periciales comp
               porcentaje.actos.inv.complementarios = 75/100 , # % de casos que requieren actos de inv comp
               #relacionadas: audiencias intermedias, donde la suma debe ser = 1
               porcentaje.sobreseimiento.intermedia = 5/100 , # % de casos que se sobreseen en aud interm
               porcentaje.suspensiones.condicionales = 20/100 , # % de casos que se resuelven por suspensión
               porcentaje.procedimientos.abreviados = 35/100 , # % de casos que se resuelven por abreviado
               porcentaje.juicios.orales = 40/100 , # % de casos que se resuelven por juicio oral
               #relacionadas: sentencias de juicio oral, donde el inverso es el % de sentencias condenatorias
               porcentaje.sentencias.absolutorias = 20/100 , # % de casos donde se absuelve al imputado(s)
               
               ## Porcentaje del día destinado a la actividad
               tiempo.destinado.toma.denuncia = 90/100 , # % del día destinado a tomar denuncias
               tiempo.destinado.analisis.criminal = 15/100 , # % del día destinado al análisis criminal
               tiempo.destinado.mediacion = 90/100 , # % del día destinado a la mediación
               tiempo.destinado.primeras.periciales = 60/100 , # % del día destinado a primeras periciales
               # el inverso es = periciales complementarias
               tiempo.destinado.primeros.actos = 70/100 , # % del día destinado a primeros actos de inv
               # el inverso es = actos inv complementarios
               tiempo.destinado.integracion = 60/100 , # % del día destinado a integrar carpetas 
               # el inverso es = tiempo para judicializar
               #relacionadas: tiempo del fiscal de litigación, donde la suma debe ser = 1
               tiempo.destinado.suspensiones = 20/100 , # % del tiempo destinado a suspensiones condicionales
               tiempo.destinado.abreviados = 40/100 , # % del tiempo destinado a procedimientos abreviados
               tiempo.destinado.juicios.orales = 40/100 , # % del tiempo destinado a juicios orales
               
               ## Duración promedio por actividad en 8 horas laborales por día
               tiempo.promedio.toma.denuncia = 2/8 , # fracción del día para toma de denuncia = 2 horas
               tiempo.promedio.analisis.criminal = 10 , # días para hacer un boletín de inteligencia
               tiempo.promedio.mediacion = 21 , # días para celebrar la sesión conjunta de mediación
               tiempo.promedio.primeras.periciales = 1 , # días para realizar una diligencia pericial
               tiempo.promedio.primeros.actos = 2 , # días para realizar un acto de investigación
               tiempo.promedio.integracion = 5 , # días para garantizar estandar probatorio mín requerido
               tiempo.promedio.judicializar = 10 , # días entre la solicitud de audiencia y su celebración
               tiempo.promedio.periciales.comp = 15 , # días para realizar una pericial complementaria
               tiempo.promedio.actos.inv.comp = 20 , # días para realizar un acto de inv complementario
               tiempo.promedio.suspension = 10 , # días para celebrar audiencia de suspensión condicional
               tiempo.promedio.abreviado = 20 , # días para celebrar audiencia de procedimiento abreviado
               tiempo.promedio.juicios.orales = 30 , # días para celebrar audiencia de juicio oral
               
               ## Promedio de repetición de actividades por caso
               promedio.primeras.periciales = 4 , # periciales iniciales en promedio por caso
               promedio.primeros.actos = 3 , # actos de investigación iniciales en promedio por caso
               promedio.periciales.comp = 2 , # periciales complementarias en promedio por caso
               promedio.actos.inv.comp = 2 , # actos de investigación complementarios en promedio por caso
               
               ## Personal disponible
               fiscales.atencion.temprana = 10 , # Fiscales de la Unidad de Atención Temprana
               fiscales.investigacion = 8 , # Fiscales de las Unidades de Investigación
               fiscales.litigacion = 10 , # Fiscales dedicados a litigar en audiencias SCP, PA o JO
               analistas.criminales = 6 , # Analistas Criminales dedicados a inteligencia criminal
               facilitadores.MASC = 8 , # Facilitadores de Mecanismos Alternativos 
               peritos = 5 , # Peritos criminalistas de diversas especialidades
               policias.investigacion = 7 ) # Policías de investigación adscritos a la Fiscalía

out <- ode(y = InitialConditions,
            times = times,
            func = Societal.Aging,
            parms = parameters,
            method =intg.method)

head(out,10)

plot(out)

plot(out, which=c("denuncias", "acuerdos.reparatorios", "carpetas.integradas"),
     xlab = "días",
     ylab = c("Denuncias recibidas", "Acuerdos reparatorios", "Carpetas integradas"))

plot(out, which=c("tInvIniciales", "tjudicializacion"),
     xlab = "días",
     ylab = c("Investigaciones iniciadas por día", "Investigaciones judicializadas por día"))


# Escenarios ####

# Corre el modelo con la calibración base y los cambios de cada escenario
simular_escenario <- function(nombre, cambios = c()) {
  stopifnot(all(names(cambios) %in% names(parameters)))
  parametros <- parameters
  parametros[names(cambios)] <- cambios
  resultado <- data.frame(ode(y = InitialConditions,
                              times = times,
                              func = Societal.Aging,
                              parms = parametros,
                              method = intg.method))
  resultado$Scenario <- nombre
  resultado
}

# Aumento del 50% de personal
cambios.personal <- c(facilitadores.MASC = 12 ,    # antes 8
                      fiscales.investigacion = 12) # antes 8

# Aumento de efectividad y reducción de tiempos
cambios.efectividad <- c(porcentaje.efectividad.MASC = 90/100 ,          # antes 70%
                         porcentaje.derivados.MASC = 25/100 ,            # antes 15%
                         porcentaje.investigaciones.iniciales = 15/100 , # antes 25%
                         tiempo.promedio.mediacion = 15 ,                # antes 21 días
                         tiempo.promedio.integracion = 3)                # antes 5 días

# Escenario 1 - Modelo original
out1 <- simular_escenario("E1")

# Escenario 2 - Aumento del 50% de personal
out2 <- simular_escenario("E2", cambios.personal)

# Escenario 3 - Aumento de efectividad y reducción de tiempos
out3 <- simular_escenario("E3", cambios.efectividad)

# Escenario 4 - Combinación de escenarios 2 y 3
out4 <- simular_escenario("E4", c(cambios.personal, cambios.efectividad))

gestion<- rbind(out1, out2, out3, out4)

# Valores al final del año por escenario
gestion[gestion$time == max(times),
        c("Scenario", "acuerdos.reparatorios", "carpetas.integradas", "en.tramite")]

# Gráfica de acuerdos reparatorios 
ggplot(gestion, aes(x= time, y= acuerdos.reparatorios, color = Scenario)) + geom_line()

# Gráfica de carpetas integradas  
ggplot(gestion, aes(x= time, y= carpetas.integradas, color = Scenario)) + geom_line()

#Gráfica de carpetas en trámite
ggplot(gestion, aes(x= time, y= en.tramite, color = Scenario)) + geom_line()
