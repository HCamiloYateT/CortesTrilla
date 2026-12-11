# Encabezado corporativo ----

.EncabezadoUI <- function() {
  bs4Dash::bs4DashNavbar(status = "white", border = FALSE, sidebarIcon = shiny::icon("bars"),
                        controlbarIcon = shiny::icon("circle-info"),
                        title = bs4Dash::dashboardBrand(title = .titulo, href = "#",
                                                        image = paste0(.logos, "/logo2.png")))
}
