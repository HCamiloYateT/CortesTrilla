# Filtros entre tablas sin multiplicar registros ----

.llave_app_entrada <- c("CiaCod", "SucCod", "RegNro")
.llave_app_corte <- c("CiaCod", "SucCod", "CorNum")

.filtrar_valores <- function(datos, campo, valores) {
  if (is.null(valores)) return(datos)
  datos[as.character(datos[[campo]]) %in% valores, , drop = FALSE]
}

.filtrar_codigo <- function(datos, campo, rango) {
  if (is.null(rango)) return(datos)
  codigo <- suppressWarnings(as.numeric(as.character(datos[[campo]])))
  datos[which(is.finite(codigo) & codigo >= rango[1L] & codigo <= rango[2L]), , drop = FALSE]
}

.filtrar_fecha <- function(datos, campo, rango) {
  if (is.null(rango)) return(datos)
  fecha <- as.Date(datos[[campo]])
  datos[which(!is.na(fecha) & fecha >= rango[1L] & fecha <= rango[2L]), , drop = FALSE]
}

.FiltrarDatosTrilla <- function(tablas, filtros = list()) {
  if (is.null(tablas)) return(NULL)
  entradas <- .filtrar_valores(tablas$entradas, "SucCod", filtros$sucursales)
  entradas <- .filtrar_codigo(entradas, "RegNro", filtros$entradas)
  entradas <- .filtrar_codigo(entradas, "RBscTiqNro", filtros$tiquetes)
  if ("CodigoEmbarque" %in% names(entradas)) {
    entradas <- .filtrar_codigo(entradas, "CodigoEmbarque", filtros$embarques)
  }
  entradas <- .filtrar_valores(entradas, "TipCaf", filtros$tipos)
  if (!is.null(filtros$calidades)) {
    calidad <- paste(entradas$TipCaf, entradas$CalCod, sep = ":")
    entradas <- entradas[calidad %in% filtros$calidades, , drop = FALSE]
  }
  entradas <- .filtrar_fecha(entradas, "RegFchEnt", filtros$fechas_entrada)

  cortes <- .filtrar_valores(tablas$cortes, "SucCod", filtros$sucursales)
  cortes <- .filtrar_codigo(cortes, "CorNum", filtros$cortes)
  cortes <- .filtrar_fecha(cortes, "CorFch", filtros$fechas_corte)
  detalle <- tablas$detalle_cortes |>
    dplyr::filter(CorTip == 1, toupper(trimws(CorDetEst)) == "AC", toupper(trimws(CorSinEnt)) == "N") |>
    dplyr::mutate(RegNro = CorEntOri)
  por_entrada <- any(!vapply(filtros[c("entradas", "tiquetes", "embarques", "tipos", "calidades", "fechas_entrada")],
                             is.null, logical(1)))
  por_corte <- !is.null(filtros$cortes) || !is.null(filtros$fechas_corte)
  por_llave <- function(datos, universo, llave) dplyr::semi_join(datos, universo, by = llave, na_matches = "never")
  if (por_entrada) cortes <- por_llave(cortes, por_llave(detalle, entradas, .llave_app_entrada), .llave_app_corte)
  if (por_corte) entradas <- por_llave(entradas, por_llave(detalle, cortes, .llave_app_corte), .llave_app_entrada)

  resultado <- tablas
  resultado$entradas <- entradas
  resultado$cortes <- cortes
  resultado$asignaciones <- por_llave(por_llave(detalle, entradas, .llave_app_entrada), cortes, .llave_app_corte)
  for (tabla in intersect(c("facturas", "factores_entradas", "composicion_recibo", "composicion_entradas"),
                         names(tablas))) {
    resultado[[tabla]] <- por_llave(tablas[[tabla]], entradas, .llave_app_entrada)
  }
  for (tabla in intersect(c("conciliacion_cortes", "composicion_cierre", "factores_cortes", "cortes_barrido"),
                         names(tablas))) {
    resultado[[tabla]] <- por_llave(tablas[[tabla]], cortes, .llave_app_corte)
  }
  resultado$barridos <- por_llave(tablas$barridos, resultado$cortes_barrido, "IdBarrido")
  resultado$composicion_barrido <- por_llave(tablas$composicion_barrido, resultado$barridos, "IdBarrido")
  resultado
}
