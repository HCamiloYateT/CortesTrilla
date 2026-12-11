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
    racafeForms::racafeInputSelect(ns(id), label, choices = c("Todos" = "__todos__", choices),
                                   multiple = TRUE, selected = "__todos__", uppercase = FALSE,
                                   empty_label = "Todos")
  }
  rango_codigo <- function(id, etiqueta, codigos, disponible = TRUE) {
    valores <- suppressWarnings(as.numeric(codigos))
    valores <- valores[is.finite(valores)]
    limites <- if (length(valores)) range(valores) else c(0, 0)
    racafeForms::racafeFormGroup(
      racafeForms::racafeFormRow(
        racafeForms::racafeInputNumeric(ns(paste0(id, "_desde")), paste(etiqueta, "desde"),
                                        value = limites[1L], format = "integer", min = 0, disabled = !disponible),
        racafeForms::racafeInputNumeric(ns(paste0(id, "_hasta")), paste(etiqueta, "hasta"),
                                        value = limites[2L], format = "integer", min = 0, disabled = !disponible),
        responsive = "fixed"
      ),
      racafeForms::racafeInputSwitch(ns(paste0(id, "_todos")), "Todos", value = TRUE, disabled = !disponible)
    )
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
  embarques_disponibles <- "CodigoEmbarque" %in% names(entradas)
  racafeForms::racafeForm(
    shiny::textOutput(ns("resumen")),
    racafeForms::racafeFormFooter(
      racafeForms::racafeButton(ns("aplicar"), "Aplicar filtros", icon = "check", variant = "primary"),
      racafeForms::racafeButton(ns("restablecer"), "Restablecer", variant = "secondary")
    ),
    grupo("Sucursal", seleccionar("sucursales", "Sucursales", stats::setNames(as.character(suc$SucCod), suc$Sucursal))),
    grupo("Entradas", rango_codigo("entradas", "Entrada", entradas$RegNro),
          rango("fechas_entrada", "Fecha de recibo", entradas$RegFchEnt)),
    grupo("Cortes", rango_codigo("cortes", "Corte", tablas$cortes$CorNum),
          rango("fechas_corte", "Fecha de corte", tablas$cortes$CorFch)),
    grupo("Embarques", rango_codigo("embarques", "Embarque", entradas$CodigoEmbarque, embarques_disponibles),
          if (!embarques_disponibles) shiny::p("El RDS aún no incluye el código de embarque.")),
    grupo("Tiquetes de báscula", rango_codigo("tiquetes", "Tiquete", entradas$RBscTiqNro),
          shiny::p("La fecha del tiquete requiere una fuente verificada.")),
    grupo("Calidad de pergamino", seleccionar("tipos", "Tipos de café", sort(unique(entradas$TipCaf))),
          seleccionar("calidades", "Calidades", opciones_calidad)),
    grupo("Procedencia y personas", shiny::p("Los catálogos de procedencia y personas aún no están en el RDS.")),
    size = "compact", variant = "plain"
  )
}

FiltrosTrillaServer <- function(id, tablas) {
  shiny::moduleServer(id, function(input, output, session) {
    aplicados <- shiny::reactiveVal(list())
    datos <- shiny::reactive(.FiltrarDatosTrilla(tablas, aplicados()))
    ids_selectores <- c("sucursales", "tipos", "calidades")
    ids_rangos <- c("entradas", "cortes", "tiquetes", "embarques")
    rangos_iniciales <- list(entradas = tablas$entradas$RegNro, cortes = tablas$cortes$CorNum,
                             tiquetes = tablas$entradas$RBscTiqNro, embarques = tablas$entradas$CodigoEmbarque)
    lapply(ids_selectores, function(campo) {
      anterior <- shiny::reactiveVal("__todos__")
      shiny::observeEvent(input[[campo]], {
        valores <- input[[campo]]
        if ("__todos__" %in% valores && length(valores) > 1L) {
          valores <- if ("__todos__" %in% anterior()) setdiff(valores, "__todos__") else "__todos__"
          racafeForms::racafeUpdateSelect(session, campo, selected = valores)
        }
        anterior(valores)
      }, ignoreNULL = FALSE)
    })
    codigos <- function(id) {
      if (!identical(input[[paste0(id, "_todos")]], FALSE)) return(NULL)
      limites <- suppressWarnings(as.numeric(c(input[[paste0(id, "_desde")]], input[[paste0(id, "_hasta")]])))
      if (length(limites) != 2L || any(!is.finite(limites)) || any(limites < 0 | limites != floor(limites)) ||
          limites[1L] > limites[2L]) stop("Revisa el rango de ", id, ".", call. = FALSE)
      limites
    }
    rango <- function(id) {
      if (!isTRUE(input[[paste0("usar_", id)]])) return(NULL)
      fechas <- input[[id]]
      if (length(fechas) != 2L || anyNA(fechas) || fechas[1L] > fechas[2L]) stop("Revisa el rango de fechas.")
      fechas
    }
    seleccion <- function(id) {
      valores <- setdiff(as.character(input[[id]]), "__todos__")
      if (length(valores)) valores else NULL
    }
    shiny::observeEvent(input$aplicar, {
      tryCatch(
        aplicados(list(sucursales = seleccion("sucursales"), entradas = codigos("entradas"),
                       cortes = codigos("cortes"), tiquetes = codigos("tiquetes"),
                       embarques = if ("CodigoEmbarque" %in% names(tablas$entradas)) codigos("embarques"),
                       tipos = seleccion("tipos"), calidades = seleccion("calidades"),
                       fechas_entrada = rango("fechas_entrada"), fechas_corte = rango("fechas_corte"))),
        error = function(error) shiny::showNotification(conditionMessage(error), type = "error")
      )
    })
    shiny::observeEvent(input$restablecer, {
      aplicados(list())
      for (campo in ids_selectores) racafeForms::racafeUpdateSelect(session, campo, selected = "__todos__")
      for (campo in ids_rangos) {
        racafeForms::racafeUpdateSwitch(session, paste0(campo, "_todos"), value = TRUE)
        valores <- suppressWarnings(as.numeric(rangos_iniciales[[campo]]))
        valores <- valores[is.finite(valores)]
        if (length(valores)) {
          racafeForms::racafeUpdateNumeric(session, paste0(campo, "_desde"), value = min(valores))
          racafeForms::racafeUpdateNumeric(session, paste0(campo, "_hasta"), value = max(valores))
        }
      }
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
