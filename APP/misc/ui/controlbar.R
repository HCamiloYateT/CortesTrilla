# Filtros generales ----

.ControlbarUI <- function() {
  bs4Dash::bs4DashControlbar(id = "contexto", skin = "light", overlay = TRUE, width = "360px",
                            shiny::div(class = "p-3", shiny::h2("Filtros generales", class = "h5"),
                                       FiltrosTrillaUI("filtros", .datos_trilla$tablas)))
}
