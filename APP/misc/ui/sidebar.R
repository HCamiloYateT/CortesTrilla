# Navegación lateral ----

.SidebarUI <- function() {
  inicio <- bs4Dash::bs4SidebarMenuItem("Inicio", tabName = "inicio", icon = shiny::icon("house"), selected = TRUE)
  vistas <- lapply(names(.vistas), function(id) {
    ficha <- .vistas[[id]]
    bs4Dash::bs4SidebarMenuItem(ficha$titulo, tabName = id, icon = shiny::icon(ficha$icono))
  })
  menu <- do.call(bs4Dash::bs4SidebarMenu, c(list(id = "navegacion", inicio), vistas))
  bs4Dash::bs4DashSidebar(menu, status = "danger", expandOnHover = FALSE)
}
