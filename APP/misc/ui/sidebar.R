# Navegación lateral ----

.SidebarUI <- function() {
  inicio <- bs4Dash::bs4SidebarMenuItem("Inicio", tabName = "inicio", icon = shiny::icon("house"), selected = TRUE)
  capitulos <- lapply(names(.capitulos), function(nombre) {
    capitulo <- .capitulos[[nombre]]
    hijos <- lapply(names(capitulo$paginas), function(id) {
      bs4Dash::bs4SidebarMenuSubItem(capitulo$paginas[[id]], tabName = id)
    })
    do.call(bs4Dash::bs4SidebarMenuItem, c(list(text = nombre, icon = shiny::icon(capitulo$icono)), hijos))
  })
  menu <- do.call(bs4Dash::bs4SidebarMenu, c(list(id = "navegacion", inicio), capitulos))
  bs4Dash::bs4DashSidebar(menu, status = "danger", expandOnHover = FALSE)
}
