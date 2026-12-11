# Pie corporativo ----

.PieUI <- function() {
  bs4Dash::bs4DashFooter(left = "Cortes de trilla",
                        right = shiny::tags$img(src = paste0(.logos, "/logo.png"), alt = "Racafé", height = "30"),
                        fixed = TRUE)
}
