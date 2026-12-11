# Ensamble del dashboard ----

shiny::tagList(
  htmltools::suppressDependencies("ionicons", "googlefonts"),
  bs4Dash::bs4DashPage(title = .titulo, dark = FALSE, scrollToTop = TRUE,
                      preloader = racafeShiny::racafePreloader("inicio", "Cargando aplicación…",
                                                              logo = paste0(.logos, "/logo2.png")),
                      header = .EncabezadoUI(), sidebar = .SidebarUI(), body = .CuerpoUI(),
                      controlbar = .ControlbarUI(), footer = .PieUI())
)
