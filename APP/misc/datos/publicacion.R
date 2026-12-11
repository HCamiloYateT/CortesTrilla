# Lectura de datos preparados ----

LeerDatosTrilla <- function(archivo = file.path("data", "trilla.rds")) {
  if (!file.exists(archivo)) return(NULL)
  datos <- readRDS(archivo)
  requeridas <- c("entradas", "facturas", "detalle_cortes", "cortes", "composicion_recibo",
                  "composicion_asignacion", "composicion_cierre", "detalle_cortes_completo",
                  "conciliacion_cortes", "barridos", "cortes_barrido", "composicion_barrido",
                  "sucursales", "calidades", "usos_bascula")
  if (!is.list(datos) || !identical(datos$version_esquema, 1L) ||
      !all(requeridas %in% names(datos$tablas)) ||
      !all(vapply(datos$tablas[requeridas], is.data.frame, logical(1)))) {
    stop("El RDS de trilla no tiene el esquema esperado. Genérelo con DataPrep.R.", call. = FALSE)
  }
  datos
}
