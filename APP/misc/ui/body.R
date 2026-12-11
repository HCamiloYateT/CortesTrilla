# Contenido ----

.CuerpoUI <- function() {
  inicio <- bs4Dash::bs4TabItem(tabName = "inicio", InicioUI("inicio"))
  tablas <- c(entradas = "entradas", masa = "composicion_recibo",
              asignacion = "detalle_cortes", barridos = "barridos")
  vistas <- lapply(names(.vistas), function(id) {
    ficha <- .vistas[[id]]
    contenido <- if (is.null(.datos_trilla)) {
      "Datos aún no publicados."
    } else {
      filas <- nrow(.datos_trilla$tablas[[tablas[[id]]]])
      sprintf("Datos cargados · %s registros", format(filas, big.mark = ".", trim = TRUE))
    }
    bs4Dash::bs4TabItem(tabName = id, shiny::tags$main(
      class = "cortes-vista",
      shiny::h1(ficha$titulo),
      racafeForms::racafePanel("Vista en preparación", shiny::p(ficha$descripcion), shiny::p(contenido))
    ))
  })
  bs4Dash::bs4DashBody(.recursos, shiny::tags$head(shiny::tags$link(rel = "stylesheet", href = "cortes.css")),
                      do.call(bs4Dash::bs4TabItems, c(list(inicio), vistas)))
}
