# Panel contextual ----

.ControlbarUI <- function() {
  bs4Dash::bs4DashControlbar(id = "contexto", skin = "light", overlay = TRUE, width = "320px",
                            shiny::h2("Fuentes del proceso", class = "h5 px-3 pt-3"),
                            shiny::tags$dl(
                              shiny::tags$dt("REGTRN"), shiny::tags$dd("Recibo y evaluación de entradas"),
                              shiny::tags$dt("CORDET"), shiny::tags$dd("Asignación de entradas a cortes"),
                              shiny::tags$dt("CORTRLL"), shiny::tags$dd("Resultados y revisiones de cortes")
                            ))
}
