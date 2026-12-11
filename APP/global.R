# Configuración inicial ----

Sys.setenv(TZ = "America/Bogota")

.titulo <- "Cortes de trilla"
# Recursos corporativos ----

.compartido <- Sys.getenv("RACAFE_SHARED_PATH")
if (nzchar(.compartido)) {
  .recursos <- racafeForms::racafeSharedAssets(path = .compartido, prefix = "cortes-trilla")
  .logos <- attr(.recursos, "image_url")
} else {
  .compartido_url <- paste0("https://raw.githubusercontent.com/HCamiloYateT/Compartido/",
                            "7dc5f85fb0e0540b7cf3b0408a3e2329c2890584")
  .estilos_compartidos <- tryCatch(
    shiny::tags$head(shiny::includeCSS(paste0(.compartido_url, "/Styles/style.css"))),
    error = function(error) {
      message("No se pudo cargar el estilo de Compartido. Puede usar una copia local con RACAFE_SHARED_PATH.")
      NULL
    }
  )
  .recursos <- shiny::tagList(racafeForms::racafeFormsDependencies(), .estilos_compartidos)
  .logos <- paste0(.compartido_url, "/img")
  .logos_locales <- tempfile("cortes-compartido-")
  dir.create(.logos_locales)
  .descargar_logo <- function(archivo) {
    tryCatch(
      utils::download.file(paste0(.logos, "/", archivo), file.path(.logos_locales, archivo),
                           mode = "wb", quiet = TRUE) == 0L,
      warning = function(warning) FALSE,
      error = function(error) FALSE
    )
  }
  if (all(vapply(c("logo.png", "logo2.png"), .descargar_logo, logical(1)))) {
    shiny::addResourcePath("cortes-trilla-marca", .logos_locales)
    .logos <- "cortes-trilla-marca"
  }
}

# Configuración, módulos y layout ----

.modulos <- racafeCore::load_modules(path = "misc", progress = FALSE)
if (length(.modulos$fallidos)) {
  stop("No se pudieron cargar: ", paste(.modulos$fallidos, collapse = ", "), call. = FALSE)
}

# Publicación local ----

.datos_trilla <- LeerDatosTrilla()
