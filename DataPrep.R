# Preparación de entradas y conciliación de pesos ----

.llave_entrada <- c("CiaCod", "SucCod", "RegNro")

.estado_diferencia <- function(diferencia, tolerancia) {
  dplyr::case_when(
    is.na(diferencia) ~ "SIN_DATO",
    abs(diferencia) <= tolerancia ~ "CONCILIADO",
    TRUE ~ "DIFERENCIA"
  )
}

.validar_llave_entrada <- function(datos) {
  llave <- datos[.llave_entrada]
  if (anyNA(llave) || anyDuplicated(llave)) {
    stop("REGTRN debe tener una fila por compañía, sucursal y entrada, con la llave completa.", call. = FALSE)
  }
}

# Las líneas de factura se consolidan antes del cruce para conservar una fila por entrada.
PrepararEntradas <- function(regtrn, fcotrn1, tolerancia = 0.01) {
  if (!is.numeric(tolerancia) || length(tolerancia) != 1L || !is.finite(tolerancia) || tolerancia < 0) {
    stop("La tolerancia debe ser un número finito no negativo.", call. = FALSE)
  }
  .validar_llave_entrada(regtrn)
  facturas <- fcotrn1 |>
    dplyr::filter(!is.na(FCoRegAnu), toupper(trimws(FCoRegAnu)) != "S") |>
    dplyr::group_by(CiaCod, SucCod, RegNro) |>
    dplyr::summarise(
      LineasFactura = dplyr::n(),
      KilosFacturados = sum(as.numeric(FCoKls1)),
      KilosAjusteOferta = sum(as.numeric(FcoAjsOfe)),
      .groups = "drop"
    )

  regtrn |>
    dplyr::left_join(facturas, by = .llave_entrada, na_matches = "never") |>
    dplyr::mutate(
      KilosBrutos = as.numeric(RegKlsBru),
      KilosTara = as.numeric(RegTarBru),
      KilosTaraEmp = as.numeric(RegTarEmp),
      KilosImpurezas = as.numeric(RegKlsRec),
      KilosNetos = KilosBrutos - KilosTara - KilosTaraEmp - KilosImpurezas,
      KilosBonifDesc = as.numeric(RegAjtKls),
      KilosBonificacion = pmax(KilosBonifDesc, 0),
      KilosDescuento = pmax(-KilosBonifDesc, 0),
      PctBinfDesc = dplyr::if_else(KilosNetos > 0, KilosBonifDesc / KilosNetos, NA_real_),
      KilosNegoc = KilosNetos + KilosBonifDesc,
      KilosNegocSistema = as.numeric(RegKlsNeg),
      DifNegocSistema = KilosNegoc - KilosNegocSistema,
      EstadoNegocSistema = .estado_diferencia(DifNegocSistema, tolerancia),
      LineasFactura = dplyr::coalesce(LineasFactura, 0L),
      DifKilosFacturados = KilosNegoc - KilosFacturados,
      EstadoKilosFacturados = dplyr::if_else(
        LineasFactura == 0L, "SIN_FACTURA", .estado_diferencia(DifKilosFacturados, tolerancia)
      ),
      KilosNegocConAjusteOferta = KilosNegoc + KilosAjusteOferta,
      KilosAsignadosSistema = as.numeric(RegKlsAsi),
      DifAjustadoVsAsignadoSistema = KilosNegocConAjusteOferta - KilosAsignadosSistema
    )
}

# Extracción de solo lectura ----

PrepararDatosTrilla <- function(desde = as.Date("2020-01-01"), consulta = racafeBD::ConsultaSistema) {
  desde <- as.Date(desde)
  if (length(desde) != 1L || is.na(desde) || !is.finite(as.numeric(desde))) {
    stop("Indique una fecha inicial válida.", call. = FALSE)
  }
  # Se conserva el universo de compañía, sucursales y estado de la preparación anterior.
  alcance <- "CiaCod = 10 AND SucCod IN (15, 20, 26, 30, 35, 50, 55)"
  recibo <- sprintf("%s AND CEsCod = 'AC' AND RegFchEnt >= '%s'", alcance, format(desde, "%Y-%m-%d"))
  vinculo <- "r.CiaCod = t.CiaCod AND r.SucCod = t.SucCod"
  regtrn <- consulta(
    bd = "cafesys",
    query = paste("SELECT CiaCod, SucCod, RegNro, RBscTiqNro, RegFchEnt, RegHorEnt, CEsCod,",
                  "TipCaf, CalCod, RegPusCsc, RegKlsBru, RegTarBru, RegTarEmp, RegKlsRec,",
                  "RegKlsNeg, RegKlsAsi, RegPBDApl, RegAjtKls, RegBul, RegPCaDia, RegPKiDia,",
                  "EvaPorHum, EvaGrsMue, EvaGrsAlm, EvaGrsMMa, EvaGrsCon, EvaGrsPas, EvaGrsRip",
                  "FROM REGTRN WHERE", recibo)
  )
  fcotrn1 <- consulta(
    bd = "cafesys",
    query = paste("SELECT t.CiaCod, t.SucCod, t.RegNro, FCoNro, FCoRen, FCoRegAnu, FCoKls1, FcoAjsOfe,",
                  "FFtrCons, FFtrPasi, FFtrRipi, FFtrMerm, FUniCons, FUniPasi, FUniRipi",
                  "FROM FCOTRN1 t WHERE EXISTS (SELECT 1 FROM REGTRN r WHERE", vinculo,
                  "AND r.RegNro = t.RegNro AND", recibo, ")")
  )
  cordet <- consulta(
    bd = "cafesys",
    query = paste("SELECT t.CiaCod, t.SucCod, CorNum, CorDetNum, CorEntOri, CorDetKls, CorDetAjs,",
                  "CorTip, CorTipCsc, CorDetEst, CorTrsl, CorSinEnt, CorSinKls, CFtrCons, CFtrPasi, CFtrRipi, CFtrMer",
                  "FROM CORDET t WHERE EXISTS (SELECT 1 FROM REGTRN r WHERE", vinculo,
                  "AND r.RegNro = t.CorEntOri AND", recibo, ")")
  )
  cortrll <- consulta(
    bd = "syscafe",
    query = paste("SELECT CiaCod, SucCod, CorNum, CorFch, CorReg, CorRegNom, CorAjs, CorEst, TipCaf, CalCod,",
                  "CorBrrdo, CorEntIni, CorEntFnl, CTotKlsO, CPorRea, CVlrObt, CorPrmUso",
                  "FROM CORTRLL WHERE", alcance, "AND CorFch >=", sprintf("'%s'", format(desde, "%Y-%m-%d")))
  )
  entradas <- PrepararEntradas(regtrn, fcotrn1)
  list(entradas = entradas, facturas = fcotrn1, detalle_cortes = cordet, cortes = cortrll)
}
