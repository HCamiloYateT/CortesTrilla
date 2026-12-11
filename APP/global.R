# Configuración inicial ----

Sys.setenv(TZ = "America/Bogota")

.titulo <- "Cortes de trilla"
.compartido <- Sys.getenv("RACAFE_SHARED_PATH")
if (!nzchar(.compartido)) {
  stop("Defina RACAFE_SHARED_PATH con la ruta absoluta al repositorio Compartido.", call. = FALSE)
}

# Recursos corporativos ----

.recursos <- racafeForms::racafeSharedAssets(path = .compartido, prefix = "cortes-trilla")
.logos <- attr(.recursos, "image_url")

# Configuración, módulos y layout ----

.modulos <- racafeCore::load_modules(path = "misc", progress = FALSE)
if (length(.modulos$fallidos)) {
  stop("No se pudieron cargar: ", paste(.modulos$fallidos, collapse = ", "), call. = FALSE)
}
