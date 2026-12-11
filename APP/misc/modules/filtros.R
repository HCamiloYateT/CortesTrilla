# Controlbar compartido ----

FiltrosTrillaUI <- function(id, tablas) {
  ns <- shiny::NS(id)
  entradas <- tablas$entradas
  suc <- tablas$sucursales
  cal <- tablas$calidades
  opciones_calidad <- if (nrow(as.data.frame(cal))) {
    stats::setNames(paste(cal$TipCaf, cal$CalCod, sep = ":"),
                    paste(cal$CalNom, "·", cal$TipCaf, "/", cal$CalCod))
  } else character()
  seleccionar <- function(id, label, choices) {
    racafeForms::racafeInputSelect(ns(id), label, choices = choices, multiple = TRUE, uppercase = FALSE,
                                   empty_label = "Ninguno")
  }
  codigos <- function(id, label) {
    racafeForms::racafeInputTextArea(ns(id), label, rows = 2, placeholder = "Separar por espacios o comas")
  }
  rango <- function(id, label, fechas) {
    fechas <- as.Date(fechas)
    fechas <- fechas[!is.na(fechas)]
    limites <- if (length(fechas)) range(fechas) else rep(Sys.Date(), 2L)
    shiny::tagList(
      racafeForms::racafeInputCheckbox(ns(paste0("usar_", id)), paste("Restringir", tolower(label))),
      shiny::conditionalPanel(sprintf("input['%s']", ns(paste0("usar_", id))),
                              racafeForms::racafeInputDateRange(ns(id), label, limites[1L], limites[2L]))
    )
  }
  grupo <- function(titulo, ...) shiny::tags$details(class = "mb-3", shiny::tags$summary(titulo), ...)
  modo <- function(id, choices) {
    shiny::tagList(
      racafeForms::racafeInputSelect(ns(paste0("modo_", id)), NULL, c("Todos" = "todos", "Selección" = "seleccion",
                                                                      "Ninguno" = "ninguno"),
                                     selected = "todos", empty = FALSE, uppercase = FALSE),
      shiny::conditionalPanel(sprintf("input['%s'] === 'seleccion'", ns(paste0("modo_", id))),
                              seleccionar(id, NULL, choices))
    )
  }
  shiny::tagList(
    shiny::textOutput(ns("resumen")),
    grupo("Sucursal", modo("sucursales", stats::setNames(as.character(suc$SucCod), suc$Sucursal))),
    grupo("Entradas", codigos("entradas", "Códigos de entrada"), rango("fechas_entrada", "Fecha de recibo",
                                                                     entradas$RegFchEnt)),
    grupo("Cortes", codigos("cortes", "Códigos de corte"), rango("fechas_corte", "Fecha de corte",
                                                               tablas$cortes$CorFch)),
    grupo("Tiquetes de báscula", codigos("tiquetes", "Códigos de tiquete"),
          shiny::p("La fecha del tiquete requiere una fuente verificada.")),
    grupo("Calidad de pergamino", seleccionar("tipos", "Tipos de café", sort(unique(entradas$TipCaf))),
          modo("calidades", opciones_calidad)),
    grupo("Procedencia y personas", shiny::p("Los catálogos de procedencia y personas aún no están en el RDS.")),
    racafeForms::racafeButton(ns("aplicar"), "Aplicar filtros"),
    racafeForms::racafeButton(ns("restablecer"), "Restablecer", variant = "secondary")
  )
}

FiltrosTrillaServer <- function(id, tablas) {
  shiny::moduleServer(id, function(input, output, session) {
    aplicados <- shiny::reactiveVal(list())
    datos <- shiny::reactive(.FiltrarDatosTrilla(tablas, aplicados()))
    codigos <- function(valor) {
      valores <- unique(strsplit(trimws(if (is.null(valor)) "" else valor), "[,;[:space:]]+")[[1L]])
      if (length(valores)) valores else NULL
    }
    rango <- function(id) {
      if (!isTRUE(input[[paste0("usar_", id)]])) return(NULL)
      fechas <- input[[id]]
      if (length(fechas) != 2L || anyNA(fechas) || fechas[1L] > fechas[2L]) stop("Revisa el rango de fechas.")
      fechas
    }
    seleccion <- function(id) {
      modo <- input[[paste0("modo_", id)]]
      if (identical(modo, "ninguno")) return(character())
      if (identical(modo, "seleccion")) return(as.character(input[[id]]))
      NULL
    }
    shiny::observeEvent(input$aplicar, {
      tryCatch(
        aplicados(list(sucursales = seleccion("sucursales"), entradas = codigos(input$entradas),
                       cortes = codigos(input$cortes), tiquetes = codigos(input$tiquetes),
                       tipos = if (length(input$tipos)) input$tipos else NULL, calidades = seleccion("calidades"),
                       fechas_entrada = rango("fechas_entrada"), fechas_corte = rango("fechas_corte"))),
        error = function(error) shiny::showNotification(conditionMessage(error), type = "error")
      )
    })
    shiny::observeEvent(input$restablecer, {
      aplicados(list())
      for (campo in c("entradas", "cortes", "tiquetes")) shiny::updateTextAreaInput(session, campo, value = "")
      for (campo in c("sucursales", "calidades")) {
        racafeForms::racafeUpdateSelect(session, paste0("modo_", campo), selected = "todos")
      }
      racafeForms::racafeUpdateSelect(session, "tipos", selected = character())
      shiny::updateCheckboxInput(session, "usar_fechas_entrada", value = FALSE)
      shiny::updateCheckboxInput(session, "usar_fechas_corte", value = FALSE)
    })
    output$resumen <- shiny::renderText({
      filtrados <- datos()
      if (is.null(filtrados)) return("Datos aún no publicados.")
      activos <- sum(!vapply(aplicados(), is.null, logical(1)))
      cortes <- nrow(unique(filtrados$cortes[.llave_app_corte]))
      sprintf("%d filtros activos · %d entradas · %d cortes", activos, nrow(filtrados$entradas), cortes)
    })
    datos
  })
}
