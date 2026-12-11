# Navegación y datos compartidos ----

function(input, output, session) {
  entrada_dirigida <- shiny::reactiveVal("")
  navegar <- function(vista) bs4Dash::updatebs4TabItems(session, "navegacion", selected = vista)
  InicioServer("inicio", navegar = navegar)
  datos <- FiltrosTrillaServer("filtros", .datos_trilla$tablas)
  lapply(names(.paginas), VistaTrillaServer, datos = datos, entrada_dirigida = entrada_dirigida)
  shiny::observeEvent(entrada_dirigida(), navegar("entrada_individual"), ignoreInit = TRUE)
}
