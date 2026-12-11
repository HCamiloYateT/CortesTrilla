# Contenido ----

.CuerpoUI <- function() {
  inicio <- bs4Dash::bs4TabItem(tabName = "inicio", InicioUI("inicio"))
  vistas <- lapply(names(.vistas), function(id) {
    ficha <- .vistas[[id]]
    bs4Dash::bs4TabItem(tabName = id, shiny::tags$main(
      class = "cortes-vista",
      shiny::h1(ficha$titulo),
      racafeForms::racafePanel("Vista en preparación", shiny::p(ficha$descripcion))
    ))
  })
  bs4Dash::bs4DashBody(.recursos, shiny::tags$head(shiny::tags$link(rel = "stylesheet", href = "cortes.css")),
                      do.call(bs4Dash::bs4TabItems, c(list(inicio), vistas)))
}
