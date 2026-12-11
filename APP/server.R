# Navegación desde Inicio ----

function(input, output, session) {
  InicioServer("inicio", navegar = function(vista) {
    bs4Dash::updatebs4TabItems(session, "navegacion", selected = vista)
  })
}
