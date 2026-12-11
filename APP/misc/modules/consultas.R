# Tablas y estados por subsección ----

.tablas_trilla <- list(
  entradas = list(entradas = c("RegNro", "Sucursal", "RegFchEnt", "CalNom", "KilosNetos", "KilosNegoc",
                               "CategoriaEntrada", "EstadoVinculoCorte")),
  entrada_individual = list(
    entradas = c("RegNro", "Sucursal", "RBscTiqNro", "CalNom", "EvaPorHum", "KilosBrutos", "KilosTara", "KilosTaraEmp",
                 "KilosImpurezas", "KilosNetos", "KilosNegoc", "KilosBonifDesc", "KilosAjusteOferta"),
    composicion_entradas = c("Momento", "Componente", "KilosBase", "KilosComponente", "Porcentaje",
                             "FactorRendimiento", "Estado"),
    facturas = c("FCoNro", "FCoRen", "FCoKls1", "FcoAjsOfe", "FCoPCaNegA", "FCoPCaAutA", "FCoRegAnu"),
    asignaciones = c("CorNum", "CorDetNum", "CorDetKls", "CorDetAjs", "CorTrsl")
  ),
  masa = list(estadisticas_masa = NULL, composicion_masa = NULL),
  facturacion = list(
    factores_entradas = c("SucCod", "RegNro", "Campo", "FactorFactura", "KilosConFactor", "CoberturaPct"),
    facturas = c("SucCod", "RegNro", "FCoNro", "FCoRen", "FCoKls1", "FcoAjsOfe", "FCoPCaNegA", "FCoPCaAutA")
  ),
  pendientes = list(entradas = c("SucCod", "RegNro", "RegFchEnt", "CalNom", "KilosNegoc",
                                 "KilosNetosAsignadosDetalle", "EstadoVinculoCorte")),
  cortes = list(conciliacion_cortes = c("SucCod", "CorNum", "KilosRealesCierre",
                                        "KilosNetosDetalleCorte", "DifDetalleVsCierre", "EstadoBalanceCorte")),
  ultimo_barrido = list(barridos = c("SucCod", "IdBarrido", "FechaInicio", "FechaFin", "CortesParciales",
                                    "EstadoBarrido")),
  asignacion = list(
    cortes = c("SucCod", "CorNum", "CorFch", "CorRegNom", "CorAjs", "CorEst", "CorLiqFnl", "CTotKlsO", "CPorRea"),
    detalle_cortes_completo = c("SucCod", "CorNum", "CorEntOri", "CorDetNum", "CorDetKls", "CorDetAjs",
                                "CorTrsl", "CorSinEnt", "CorDetEst")
  ),
  barridos = list(
    barridos = c("SucCod", "IdBarrido", "FechaInicio", "FechaFin", "CortesParciales", "EstadoBarrido"),
    cortes_barrido = c("SucCod", "IdBarrido", "CorNum", "CorFch", "Indicador")
  ),
  composicion = list(
    composicion_masa = NULL,
    composicion_cierre = c("SucCod", "CorNum", "Momento", "Componente", "KilosRealesCorte", "PctRealCorte",
                            "EstadoComposicion"),
    composicion_barrido = c("IdBarrido", "Componente", "KilosComponente", "KilosBarrido", "PctRealBarrido")
  ),
  liquidaciones = list(
    factores_cortes = c("SucCod", "CorNum", "CampoDetalle", "KilosBaseComparados", "KilosNetosComparados",
                        "DiferenciaFactorBase", "DiferenciaFactorNeto"),
    composicion_cierre = c("SucCod", "CorNum", "Componente", "CVlrObt", "EstadoComposicion")
  )
)

.nombres_tablas_trilla <- c(
  entradas = "Entradas", composicion_entradas = "Composición de la entrada", facturas = "Líneas de factura",
  asignaciones = "Asignaciones vinculadas", estadisticas_masa = "Estadísticos de la selección",
  composicion_masa = "Composición estimada de las entradas seleccionadas", factores_entradas = "Factores observados",
  conciliacion_cortes = "Conciliación por corte", barridos = "Barridos", cortes = "Revisiones y componentes",
  detalle_cortes_completo = "Masa completa de los cortes", cortes_barrido = "Parciales de los barridos",
  composicion_cierre = "Real · cortes parciales completos", composicion_barrido = "Real · barridos",
  factores_cortes = "Comparación de factores por corte"
)

.notas_trilla <- c(
  pendientes = "Asignación registrada. La disponibilidad física requiere conciliación con inventario.",
  valoracion = "Precios de mercado y reglas de valoración pendientes de validar con la calculadora.",
  composicion = paste("La composición estimada corresponde a la selección de entradas.",
                      "La real pertenece al corte completo."),
  ultimo_barrido = "Último barrido clasificado como completo dentro de los filtros aplicados.",
  desempeno = "Aún no hay un modelo publicado con métricas de validación.",
  estimacion_sucursal = "Se requiere un modelo publicado para estimar por sucursal.",
  estimacion_pendientes = "Se requieren disponibilidad validada y un modelo publicado.",
  simulacion = "Se requieren disponibilidad validada, escenarios de mercado y un modelo publicado."
)

.estadisticas_masa <- function(entradas) {
  variables <- intersect(c("EvaPorHum", "KilosNetos", "KilosNegoc", "KilosBonifDesc", "PctBinfDesc"), names(entradas))
  dplyr::bind_rows(lapply(variables, function(variable) {
    valor <- as.numeric(entradas[[variable]])
    kilos <- entradas$KilosNetos
    if (variable == "KilosNegoc") kilos <- entradas$KilosNegoc
    valido <- is.finite(valor)
    ponderado <- valido & is.finite(kilos) & kilos > 0
    v <- valor[valido]
    cuantil <- function(p) if (length(v)) unname(stats::quantile(v, p)) else NA_real_
    data.frame(Variable = variable, Registros = length(v), KilosConDato = sum(kilos[ponderado]),
               Media = if (length(v)) mean(v) else NA_real_,
               MediaPonderada = if (any(ponderado)) {
                 stats::weighted.mean(valor[ponderado], kilos[ponderado])
               } else NA_real_,
               Mediana = cuantil(0.5), P05 = cuantil(0.05), P95 = cuantil(0.95),
               Desviacion = stats::sd(v), MAD = stats::mad(v))
  }))
}

.composicion_masa <- function(composicion) {
  if (is.null(composicion)) return(NULL)
  composicion |>
    dplyr::filter(Estado == "CONCILIADO", is.finite(KilosBase), KilosBase > 0, is.finite(KilosComponente)) |>
    dplyr::group_by(Momento, Componente, TipoKilosBase) |>
    dplyr::summarise(Entradas = dplyr::n(), KilosBase = sum(KilosBase),
                     KilosComponente = sum(KilosComponente), Porcentaje = 100 * KilosComponente / KilosBase,
                     .groups = "drop")
}

.clave_seleccion <- function(entradas) paste(entradas$CiaCod, entradas$SucCod, entradas$RegNro, sep = "/")

# Compatibilidad con instalaciones de racafeCore sin la exportación de la paleta.
.colores_trilla <- function(n) {
  if ("colores_corporativos" %in% getNamespaceExports("racafeCore")) {
    return(racafeGraph::ColoresRacafe(n))
  }
  # Colores de Compartido/Styles/tokens.css.
  c("#DA291C", "#495057", "#198754", "#0D6EFD", "#8A4300")[seq_len(n)]
}

.grafica_trilla <- function(id, datos) {
  if (id == "entradas") {
    serie <- datos$entradas |>
      dplyr::filter(!is.na(RegFchEnt), is.finite(KilosNetos)) |>
      dplyr::group_by(Fecha = as.Date(RegFchEnt)) |>
      dplyr::summarise(Kilos = sum(KilosNetos), .groups = "drop")
    shiny::validate(shiny::need(nrow(serie), "Sin kilos físicos para los filtros seleccionados."))
    return(plotly::plot_ly(serie, x = ~Fecha, y = ~Kilos, type = "bar",
                           marker = list(color = .colores_trilla(1L)[1L])))
  }
  serie <- if (id == "entrada_individual") datos$composicion_entradas else datos$composicion_masa
  if (id == "entrada_individual" && !is.null(serie)) serie$Porcentaje <- 100 * serie$Proporcion
  shiny::validate(shiny::need(nrow(as.data.frame(serie)), "Sin composición para la selección."))
  plotly::plot_ly(serie, x = ~Momento, y = ~Porcentaje, color = ~Componente, type = "bar",
                  colors = .colores_trilla(5L)) |>
    plotly::layout(barmode = "stack", xaxis = list(title = ""), yaxis = list(title = "% de la base"))
}

.grafica_composicion_real <- function(cierre) {
  completos <- cierre |>
    dplyr::group_by(CiaCod, SucCod, CorNum) |>
    dplyr::filter(dplyr::n() == 5L, all(is.finite(KilosRealesCorte))) |>
    dplyr::ungroup() |>
    dplyr::group_by(Componente) |>
    dplyr::summarise(Kilos = sum(KilosRealesCorte), .groups = "drop")
  total <- sum(completos$Kilos)
  shiny::validate(shiny::need(total > 0, "Sin cortes con composición real completa."))
  completos$Porcentaje <- 100 * completos$Kilos / total
  plotly::plot_ly(completos, x = ~Componente, y = ~Porcentaje, type = "bar", color = ~Componente,
                  colors = .colores_trilla(5L), showlegend = FALSE) |>
    plotly::layout(xaxis = list(title = ""), yaxis = list(title = "% de kilos reales"))
}

VistaTrillaUI <- function(id) {
  ns <- shiny::NS(id)
  nota <- unname(.notas_trilla[id])
  tablas <- names(.tablas_trilla[[id]])
  shiny::tagList(
    if (!is.na(nota)) shiny::p(nota),
    if (identical(id, "entrada_individual")) shiny::uiOutput(ns("selector")),
    if (length(tablas)) shiny::textOutput(ns("estado")),
    if (id %in% c("entradas", "entrada_individual", "masa", "composicion")) {
      plotly::plotlyOutput(ns("grafica"), height = "290px")
    },
    if (id == "composicion") {
      racafeForms::racafePanel("Real · masa completa de los cortes",
                              plotly::plotlyOutput(ns("grafica_real"), height = "280px"))
    },
    lapply(tablas, function(tabla) {
      racafeForms::racafePanel(.nombres_tablas_trilla[[tabla]],
                              racafeModulos::TablaVancouverUI(ns(tabla), descargable = FALSE))
    })
  )
}

VistaTrillaServer <- function(id, datos, entrada_dirigida) {
  shiny::moduleServer(id, function(input, output, session) {
    seleccion <- shiny::reactive({
      universo <- datos()
      if (is.null(universo)) return(NULL)
      if (id == "entrada_individual") {
        clave <- input$entrada
        if (!length(clave) || !nzchar(clave)) clave <- entrada_dirigida()
        entrada <- universo$entradas[which(.clave_seleccion(universo$entradas) %in% clave), , drop = FALSE]
        for (tabla in intersect(c("entradas", "composicion_entradas", "facturas", "asignaciones"), names(universo))) {
          universo[[tabla]] <- dplyr::semi_join(universo[[tabla]], entrada, by = .llave_app_entrada)
        }
      }
      if (id == "pendientes") {
        universo$entradas <- universo$entradas |>
          dplyr::filter(EstadoVinculoCorte != "VINCULADO" | KilosNetosAsignadosDetalle < KilosNegocConAjusteOferta)
      }
      if (id == "ultimo_barrido") {
        universo$barridos <- universo$barridos |>
          dplyr::filter(EstadoBarrido == "COMPLETO") |>
          dplyr::group_by(CiaCod, SucCod) |>
          dplyr::slice_max(FechaFin, n = 1L, with_ties = FALSE) |>
          dplyr::ungroup()
      }
      if (id == "masa") universo$estadisticas_masa <- .estadisticas_masa(universo$entradas)
      if (id %in% c("masa", "composicion")) {
        universo$composicion_masa <- .composicion_masa(universo$composicion_entradas)
      }
      universo
    })
    if (id == "entrada_individual") {
      output$selector <- shiny::renderUI({
        entradas <- datos()$entradas
        if (!nrow(as.data.frame(entradas))) return(NULL)
        clave <- .clave_seleccion(entradas)
        racafeForms::racafeInputSelect(session$ns("entrada"), "Entrada",
                                      stats::setNames(clave, paste(entradas$Sucursal, entradas$RegNro, sep = " · ")),
                                      selected = if (entrada_dirigida() %in% clave) entrada_dirigida() else "",
                                      uppercase = FALSE, empty_label = "Selecciona una entrada")
      })
    }
    output$estado <- shiny::renderText({
      if (is.null(datos())) return("Datos aún no publicados.")
      if (id == "entrada_individual" && !nrow(seleccion()$entradas)) return("Selecciona una entrada para ver su ficha.")
      if (id %in% c("entradas", "masa")) {
        entradas <- seleccion()$entradas
        kilos <- sum(entradas$KilosNetos, na.rm = TRUE)
        return(sprintf("%s entradas · %s kg físicos", nrow(entradas), racafeShiny::ObtenerFormato("numero")(kilos)))
      }
      if (id == "cortes") {
        balance <- seleccion()$conciliacion_cortes
        return(sprintf("%s cortes · %s con kilos reales", nrow(balance), sum(is.finite(balance$KilosRealesCierre))))
      }
      NULL
    })
    if (id %in% c("entradas", "entrada_individual", "masa", "composicion")) {
      output$grafica <- plotly::renderPlotly({
        universo <- seleccion()
        shiny::req(universo)
        .grafica_trilla(id, universo)
      })
    }
    if (id == "composicion") {
      output$grafica_real <- plotly::renderPlotly({
        universo <- seleccion()
        shiny::req(universo)
        .grafica_composicion_real(universo$composicion_cierre)
      })
    }
    for (tabla in names(.tablas_trilla[[id]])) local({
      nombre <- tabla
      columnas <- .tablas_trilla[[id]][[nombre]]
      abrir_ficha <- identical(id, "entradas") && identical(nombre, "entradas")
      filas <- shiny::reactive({
        datos_tabla <- seleccion()[[nombre]]
        if (is.null(datos_tabla)) return(data.frame())
        if ("Proporcion" %in% names(datos_tabla)) datos_tabla$Porcentaje <- 100 * datos_tabla$Proporcion
        if ("CoberturaFactor" %in% names(datos_tabla)) datos_tabla$CoberturaPct <- 100 * datos_tabla$CoberturaFactor
        if (is.null(columnas)) return(datos_tabla)
        clave <- if (abrir_ficha) .clave_seleccion(datos_tabla)
        datos_tabla <- datos_tabla[intersect(columnas, names(datos_tabla))]
        if (abrir_ficha) datos_tabla$IdEntrada <- clave
        claves <- intersect(c("RegNro", "CorNum", "RBscTiqNro", "CorDetNum", "CorEntOri", "FCoNro"),
                            names(datos_tabla))
        datos_tabla[claves] <- lapply(datos_tabla[claves], as.character)
        datos_tabla
      })
      salida <- racafeModulos::TablaVancouver(nombre, filas, page_size = 15,
                                               columnas = if (abrir_ficha) columnas else NULL,
                                               id_col = if (abrir_ficha) "IdEntrada" else NULL,
                                               modo_seleccion = if (abrir_ficha) "fila" else "ninguno",
                                               descargable = FALSE)
      if (abrir_ficha) {
        shiny::observeEvent(salida$seleccion(), entrada_dirigida(salida$seleccion()$id))
      }
    })
  })
}
