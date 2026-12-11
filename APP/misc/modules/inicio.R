# Inicio ----

InicioUI <- function(id) {
  ns <- shiny::NS(id)
  shiny::tags$main(
    class = "cortes-vista",
    shiny::h1("Cortes de trilla"),
    shiny::p(class = "cortes-intro",
             "Análisis del café desde la recepción hasta la liquidación del corte de barrido."),
    shiny::tags$div(class = "cortes-vistas", lapply(names(.vistas), function(vista) {
      racafeModulos::TarjetaUI(ns(vista))
    }))
  )
}

InicioServer <- function(id, navegar) {
  shiny::moduleServer(id, function(input, output, session) {
    lapply(names(.vistas), function(vista) {
      ficha <- .vistas[[vista]]
      tarjeta <- racafeModulos::Tarjeta(vista, titulo = ficha$titulo, valor = "",
                                        descripcion = ficha$descripcion, icono = ficha$icono,
                                        boton = TRUE, etiqueta_boton = paste("Abrir", ficha$titulo))
      shiny::observeEvent(tarjeta$accion(), navegar(vista))
    })
    invisible(NULL)
  })
}
