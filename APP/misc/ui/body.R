# Contenido ----

.CuerpoUI <- function() {
  inicio <- bs4Dash::bs4TabItem(tabName = "inicio", InicioUI("inicio"))
  vistas <- lapply(names(.paginas), function(id) {
    bs4Dash::bs4TabItem(tabName = id, shiny::tags$main(
      class = "cortes-vista", shiny::h1(.paginas[[id]]), VistaTrillaUI(id)
    ))
  })
  bs4Dash::bs4DashBody(.recursos, shiny::tags$head(shiny::tags$link(rel = "stylesheet", href = "cortes.css")),
                      do.call(bs4Dash::bs4TabItems, c(list(inicio), vistas)))
}
