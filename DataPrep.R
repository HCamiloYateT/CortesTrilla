# Preparación de entradas y conciliación de pesos ----

.llave_entrada <- c("CiaCod", "SucCod", "RegNro")
.llave_corte <- c("CiaCod", "SucCod", "CorNum")
.kilos_excelso_referencia <- 70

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

.dividir_peso <- function(numerador, denominador) {
  dplyr::if_else(is.finite(denominador) & denominador > 0, numerador / denominador, NA_real_)
}

.facturas_vigentes <- function(facturas) {
  dplyr::filter(facturas, !is.na(FCoRegAnu), toupper(trimws(FCoRegAnu)) != "S")
}

.factores_factura <- function(facturas) {
  campos <- c("FFtrCons", "FFtrPasi", "FFtrRipi", "FFtrMerm", "FUniCons", "FUniPasi", "FUniRipi",
              "FCoPCaNegA", "FCoPCaAutA")
  vigentes <- .facturas_vigentes(facturas)
  dplyr::bind_rows(lapply(campos, function(campo) {
    vigentes |>
      dplyr::mutate(KilosLinea = as.numeric(FCoKls1), ValorLinea = as.numeric(.data[[campo]]),
                    Valido = is.finite(KilosLinea) & KilosLinea > 0 & is.finite(ValorLinea)) |>
      dplyr::group_by(CiaCod, SucCod, RegNro) |>
      dplyr::summarise(
        KilosFacturadosValidos = sum(KilosLinea[is.finite(KilosLinea) & KilosLinea > 0]),
        KilosConFactor = sum(KilosLinea[Valido]),
        FactorFactura = .dividir_peso(sum(KilosLinea[Valido] * ValorLinea[Valido]), KilosConFactor),
        .groups = "drop"
      ) |>
      dplyr::mutate(Campo = campo, CoberturaFactor = .dividir_peso(KilosConFactor, KilosFacturadosValidos))
  }))
}

# Las líneas de factura se consolidan antes del cruce para conservar una fila por entrada.
PrepararEntradas <- function(regtrn, fcotrn1, tolerancia = 0.01) {
  if (!is.numeric(tolerancia) || length(tolerancia) != 1L || !is.finite(tolerancia) || tolerancia < 0) {
    stop("La tolerancia debe ser un número finito no negativo.", call. = FALSE)
  }
  .validar_llave_entrada(regtrn)
  facturas <- .facturas_vigentes(fcotrn1) |>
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
      PctTara = .dividir_peso(KilosTara, KilosBrutos),
      PctTaraEmp = .dividir_peso(KilosTaraEmp, KilosBrutos),
      PctImpurezas = .dividir_peso(KilosImpurezas, KilosBrutos),
      PctDescuentoFisico = .dividir_peso(KilosBrutos - KilosNetos, KilosBrutos),
      KilosBonifDesc = as.numeric(RegAjtKls),
      KilosBonificacion = pmax(KilosBonifDesc, 0),
      KilosDescuento = pmax(-KilosBonifDesc, 0),
      CategoriaEntrada = dplyr::case_when(
        KilosBonifDesc > 0 ~ "Bonificación", KilosBonifDesc < 0 ~ "Descuento",
        KilosBonifDesc == 0 ~ "Sin ajuste", TRUE ~ "Sin dato"
      ),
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

# Conciliación del detalle ----

.detalle_elegible <- function(detalle) {
  detalle |>
    dplyr::filter(!is.na(CorNum), CorTip == 1,
                  toupper(trimws(CorSinEnt)) == "N", toupper(trimws(CorDetEst)) == "AC") |>
    dplyr::mutate(KilosAsignadosNetos = as.numeric(CorDetKls) + as.numeric(CorDetAjs))
}

.conciliar_asignacion <- function(entradas, detalle, tolerancia) {
  vinculos <- detalle |>
    dplyr::group_by(CiaCod, SucCod, RegNro = CorEntOri) |>
    dplyr::summarise(FilasDetalle = dplyr::n(), .groups = "drop")
  asignaciones <- .detalle_elegible(detalle) |>
    dplyr::group_by(CiaCod, SucCod, RegNro = CorEntOri) |>
    dplyr::summarise(
      CortesConAsignacion = dplyr::n_distinct(CorNum, na.rm = TRUE),
      KilosBaseDetalle = sum(as.numeric(CorDetKls)),
      KilosAjusteDetalle = sum(as.numeric(CorDetAjs)),
      KilosNetosAsignadosDetalle = sum(KilosAsignadosNetos),
      .groups = "drop"
    )
  entradas |>
    dplyr::left_join(vinculos, by = .llave_entrada, na_matches = "never", relationship = "one-to-one") |>
    dplyr::left_join(asignaciones, by = .llave_entrada, na_matches = "never", relationship = "one-to-one") |>
    dplyr::mutate(
      FilasDetalle = dplyr::coalesce(FilasDetalle, 0L),
      EstadoVinculoCorte = dplyr::case_when(
        FilasDetalle == 0L ~ "SIN_VINCULO",
        is.na(CortesConAsignacion) | CortesConAsignacion == 0L ~ "SIN_DETALLE_ELEGIBLE",
        TRUE ~ "VINCULADO"
      ),
      CortesConAsignacion = dplyr::coalesce(CortesConAsignacion, 0L),
      DifAsignacionSistema = KilosAsignadosSistema - KilosNetosAsignadosDetalle,
      EstadoAsignacionSistema = .estado_diferencia(DifAsignacionSistema, tolerancia)
    )
}

.conciliar_cortes <- function(cierre, detalle, tolerancia) {
  # El balance usa detalles activos del tipo de trilla, incluidos los registros sin entrada.
  asignaciones <- detalle |>
    dplyr::filter(CorTip == 1, toupper(trimws(CorDetEst)) == "AC") |>
    dplyr::group_by(CiaCod, SucCod, CorNum) |>
    dplyr::summarise(
      FilasDetalleCorte = dplyr::n(),
      KilosBaseDetalleCorte = sum(as.numeric(CorDetKls)),
      KilosAjusteDetalleCorte = sum(as.numeric(CorDetAjs)),
      KilosSinEntradaCorte = sum(as.numeric(CorSinKls)),
      .groups = "drop"
    )
  cierre |>
    dplyr::group_by(CiaCod, SucCod, CorNum) |>
    dplyr::summarise(
      Revision = dplyr::first(Revision), CierreConfirmado = dplyr::first(CierreConfirmado),
      EstadoComposicion = dplyr::first(EstadoComposicion),
      KilosRealesCierre = sum(KilosRealesCorte), .groups = "drop"
    ) |>
    dplyr::full_join(asignaciones, by = .llave_corte, na_matches = "never", relationship = "one-to-one") |>
    dplyr::mutate(
      KilosNetosDetalleCorte = KilosBaseDetalleCorte + KilosAjusteDetalleCorte,
      DifDetalleVsCierre = KilosNetosDetalleCorte - KilosRealesCierre,
      EstadoBalanceCorte = .estado_diferencia(DifDetalleVsCierre, tolerancia)
    )
}

.factores_por_corte <- function(detalle, factores) {
  campos <- stats::setNames(c("FFtrCons", "FFtrPasi", "FFtrRipi", "FFtrMerm"),
                           c("CFtrCons", "CFtrPasi", "CFtrRipi", "CFtrMer"))
  aportes <- .detalle_elegible(detalle) |>
    dplyr::mutate(RegNro = CorEntOri, KilosBase = as.numeric(CorDetKls))
  dplyr::bind_rows(lapply(names(campos), function(campo) {
    referencia <- factores |>
      dplyr::filter(Campo == campos[[campo]]) |>
      dplyr::select(dplyr::all_of(.llave_entrada), FactorFactura)
    aportes |>
      dplyr::left_join(referencia, by = .llave_entrada, na_matches = "never", relationship = "many-to-one") |>
      dplyr::mutate(FactorDetalle = as.numeric(.data[[campo]]),
                    ParValido = is.finite(FactorDetalle) & is.finite(FactorFactura),
                    Base = dplyr::if_else(is.finite(KilosBase) & KilosBase > 0, KilosBase, 0),
                    Neto = dplyr::if_else(is.finite(KilosAsignadosNetos) & KilosAsignadosNetos > 0,
                                          KilosAsignadosNetos, 0)) |>
      dplyr::group_by(CiaCod, SucCod, CorNum) |>
      dplyr::summarise(
        KilosBaseComparados = sum(Base[ParValido]), KilosNetosComparados = sum(Neto[ParValido]),
        CoberturaBase = .dividir_peso(KilosBaseComparados, sum(Base)),
        CoberturaNeta = .dividir_peso(KilosNetosComparados, sum(Neto)),
        DiferenciaFactorBase = .dividir_peso(
          sum(Base[ParValido] * (FactorFactura[ParValido] - FactorDetalle[ParValido])), KilosBaseComparados
        ),
        DiferenciaFactorNeto = .dividir_peso(
          sum(Neto[ParValido] * (FactorFactura[ParValido] - FactorDetalle[ParValido])), KilosNetosComparados
        ),
        .groups = "drop"
      ) |>
      dplyr::mutate(CampoDetalle = campo, CampoFactura = campos[[campo]])
  }))
}

# Composición por momento ----

.componentes <- c("Excelso", "Consumo", "Pasilla", "Ripio", "Merma")

.composicion_recibo <- function(entradas) {
  muestra <- as.numeric(entradas$EvaGrsMue)
  base <- dplyr::if_else(is.finite(muestra) & muestra > 0, muestra, NA_real_)
  gramos <- list(entradas$EvaGrsMMa, entradas$EvaGrsCon, entradas$EvaGrsPas,
                 entradas$EvaGrsRip, muestra - as.numeric(entradas$EvaGrsAlm))
  dplyr::bind_rows(lapply(seq_along(.componentes), function(i) {
    pct <- 100 * as.numeric(gramos[[i]]) / base
    dplyr::mutate(entradas[.llave_entrada], Componente = .componentes[i],
                  GramosMuestra = as.numeric(gramos[[i]]), PctRecibo = pct,
                  KilosEstimadosRecibo = entradas$KilosNetos * pct / 100)
  }))
}

.composicion_entradas <- function(entradas, recibo) {
  fisico <- recibo |>
    dplyr::left_join(entradas[c(.llave_entrada, "KilosNetos", "KilosNegoc", "EvaGrsMue")],
                     by = .llave_entrada, relationship = "many-to-one") |>
    dplyr::group_by(CiaCod, SucCod, RegNro) |>
    dplyr::mutate(
      ProporcionAntes = PctRecibo / 100,
      DiferenciaMuestra = sum(GramosMuestra) - as.numeric(EvaGrsMue),
      EstadoMuestra = dplyr::case_when(
        !is.finite(EvaGrsMue) | EvaGrsMue <= 0 ~ "MUESTRA_INVALIDA",
        any(!is.finite(GramosMuestra) | GramosMuestra < 0) ~ "GRAMOS_INVALIDOS",
        abs(DiferenciaMuestra) > 0.01 ~ "MUESTRA_NO_CONCILIA",
        TRUE ~ "CONCILIADO"
      ),
      KilosDespues = dplyr::if_else(
        Componente == "Merma", KilosNegoc - sum(KilosEstimadosRecibo[Componente != "Merma"]),
        KilosEstimadosRecibo
      ),
      ProporcionDespues = .dividir_peso(KilosDespues, KilosNegoc)
    ) |>
    dplyr::ungroup()

  antes <- fisico |>
    dplyr::transmute(CiaCod, SucCod, RegNro, Componente, Momento = "Antes de bonificar o descontar",
                     KilosBase = KilosNetos, TipoKilosBase = "Físico", KilosComponente = KilosEstimadosRecibo,
                     Proporcion = ProporcionAntes, Origen = "Estimado de recibo", Estado = EstadoMuestra,
                     DiferenciaMuestra,
                     FactorRendimiento = dplyr::if_else(
                       Componente == "Excelso", .dividir_peso(.kilos_excelso_referencia, Proporcion), NA_real_
                     ))
  despues <- fisico |>
    dplyr::transmute(CiaCod, SucCod, RegNro, Componente, Momento = "Después de bonificar o descontar",
                     KilosBase = KilosNegoc, TipoKilosBase = "Negociado", KilosComponente = KilosDespues,
                     Proporcion = ProporcionDespues, Origen = "Calculado sobre estimación de recibo",
                     Estado = dplyr::case_when(
                       EstadoMuestra != "CONCILIADO" ~ EstadoMuestra,
                       !is.finite(Proporcion) | Proporcion < 0 | Proporcion > 1 ~ "COMPOSICION_COMERCIAL_INVALIDA",
                       TRUE ~ "CONCILIADO"
                     ),
                     DiferenciaMuestra, EfectoNegociacionKilos = KilosDespues - KilosEstimadosRecibo,
                     FactorRendimiento = dplyr::if_else(
                       Componente == "Excelso", .dividir_peso(.kilos_excelso_referencia, Proporcion), NA_real_
                     ))
  dplyr::bind_rows(antes, despues)
}

.composicion_asignacion <- function(detalle, entradas, recibo) {
  pesos <- entradas[c(.llave_entrada, "KilosNetos", "KilosNegoc", "KilosBonifDesc")]
  .detalle_elegible(detalle) |>
    dplyr::mutate(RegNro = CorEntOri) |>
    dplyr::inner_join(pesos, by = .llave_entrada, na_matches = "never", relationship = "many-to-one") |>
    dplyr::inner_join(recibo, by = .llave_entrada, na_matches = "never", relationship = "many-to-many") |>
    dplyr::mutate(
      FraccionAsignada = dplyr::if_else(KilosNegoc > 0, as.numeric(CorDetKls) / KilosNegoc, NA_real_),
      KilosFisicosProrrateados = KilosNetos * FraccionAsignada,
      KilosBonifDescAsignados = KilosBonifDesc * FraccionAsignada,
      KilosEstimadosDesdeRecibo = KilosFisicosProrrateados * PctRecibo / 100,
      ProporcionSobreFisicoAsignado = .dividir_peso(KilosEstimadosDesdeRecibo, KilosFisicosProrrateados),
      ProporcionSobreBaseAsignada = .dividir_peso(KilosEstimadosDesdeRecibo, as.numeric(CorDetKls)),
      PctEstimadoSobreAsignado = dplyr::if_else(
        KilosAsignadosNetos > 0, 100 * KilosEstimadosDesdeRecibo / KilosAsignadosNetos, NA_real_
      )
    )
}

.composicion_cierre <- function(cortes, tolerancia = 0.01) {
  cortes |>
    dplyr::mutate(
      Revision = as.numeric(CorAjs),
      Componente = match(toupper(trimws(CorRegNom)), c("PERGAMINO", "CONSUMO", "PASILLA", "RIPIO", "MERMA")),
      Componente = dplyr::if_else(toupper(trimws(CorRegNom)) == "EXCELSO", 1L, Componente)
    ) |>
    dplyr::group_by(CiaCod, SucCod, CorNum) |>
    dplyr::filter(is.finite(Revision) & Revision == max(c(Revision, -Inf), na.rm = TRUE)) |>
    dplyr::filter(!is.na(Componente)) |>
    dplyr::mutate(
      # El corte auditado confirma cierre en estos dos estados, incluso con fecha final centinela.
      CierreConfirmado = all(CorEst == 2 & CorLiqFnl == 2, na.rm = FALSE),
      ComponentesUnicos = dplyr::n() == length(.componentes) && !anyDuplicated(Componente),
      PctReportado = as.numeric(CPorRea),
      KilosReportados = as.numeric(CTotKlsO),
      EstadoComposicion = dplyr::case_when(
        is.na(CierreConfirmado) ~ "CIERRE_SIN_DATO",
        !CierreConfirmado ~ "SIN_CIERRE",
        !ComponentesUnicos ~ "COMPONENTES_INCOMPLETOS_O_REPETIDOS",
        any(!is.finite(PctReportado) | PctReportado < 0 | PctReportado > 100) ~ "PORCENTAJES_INVALIDOS",
        abs(sum(PctReportado) - 100) > tolerancia ~ "PORCENTAJES_NO_CONCILIAN",
        TRUE ~ "CONCILIADO"
      ),
      Momento = "Real",
      PctRealCorte = dplyr::if_else(EstadoComposicion == "CONCILIADO", PctReportado, NA_real_),
      KilosRealesCorte = dplyr::if_else(
        EstadoComposicion == "CONCILIADO" & is.finite(KilosReportados) & KilosReportados >= 0,
        KilosReportados, NA_real_
      ),
      Componente = .componentes[Componente]
    ) |>
    dplyr::ungroup()
}

# Barridos y correspondencia con cortes parciales ----

.preparar_barridos <- function(cierre) {
  cierre <- cierre |> dplyr::filter(is.na(CorEst) | CorEst != 3)
  parciales <- cierre |>
    dplyr::group_by(CiaCod, SucCod, CorNum) |>
    dplyr::summarise(
      CorFch = if (dplyr::n_distinct(CorFch) == 1L) as.Date(dplyr::first(CorFch)) else as.Date(NA),
      Indicador = if (dplyr::n_distinct(CorBrrdo) == 1L) toupper(trimws(dplyr::first(CorBrrdo))) else NA_character_,
      .groups = "drop"
    ) |>
    dplyr::group_by(CiaCod, SucCod) |>
    dplyr::arrange(CorFch, CorNum, .by_group = TRUE) |>
    dplyr::mutate(
      Indicador = dplyr::if_else(!is.na(CorFch) & Indicador %in% c("N", "S"), Indicador, "?"),
      Anterior = dplyr::lag(Indicador, default = "?"),
      InicioConfirmado = Indicador == "N" & Anterior == "S",
      InicioGrupo = dplyr::row_number() == 1L | InicioConfirmado | Indicador == "?" | Anterior == "?",
      Grupo = cumsum(InicioGrupo)
    ) |>
    dplyr::ungroup()
  barridos <- parciales |>
    dplyr::group_by(CiaCod, SucCod, Grupo) |>
    dplyr::summarise(
      PrimerCorNum = dplyr::first(CorNum), UltimoCorNum = dplyr::last(CorNum),
      FechaInicio = dplyr::first(CorFch), FechaFin = dplyr::last(CorFch),
      CortesParciales = dplyr::n(), InicioConfirmado = dplyr::first(InicioConfirmado),
      IncluyeN = any(Indicador == "N"), TerminaEnS = dplyr::last(Indicador) == "S",
      IndicadorInvalido = any(Indicador == "?"), .groups = "drop"
    ) |>
    dplyr::group_by(CiaCod, SucCod) |>
    dplyr::mutate(
      IdBarrido = paste(CiaCod, SucCod, PrimerCorNum, sep = "-"),
      EstadoBarrido = dplyr::case_when(
        IndicadorInvalido ~ "REVISAR_INDICADOR",
        !IncluyeN ~ "SOLO_CIERRE",
        !InicioConfirmado ~ "INICIO_NO_VERIFICADO",
        !TerminaEnS ~ "EN_CURSO",
        !dplyr::lead(InicioConfirmado, default = FALSE) ~ "CIERRE_AL_LIMITE",
        TRUE ~ "COMPLETO"
      )
    ) |>
    dplyr::ungroup()
  mapa <- parciales |>
    dplyr::left_join(barridos[c("CiaCod", "SucCod", "Grupo", "IdBarrido")],
                     by = c("CiaCod", "SucCod", "Grupo"), relationship = "many-to-one") |>
    dplyr::select(CiaCod, SucCod, CorNum, CorFch, Indicador, IdBarrido)
  composicion <- cierre |>
    dplyr::inner_join(mapa[c(.llave_corte, "IdBarrido")], by = .llave_corte, relationship = "many-to-one") |>
    dplyr::group_by(IdBarrido, Componente) |>
    dplyr::summarise(
      CortesConKilos = dplyr::n_distinct(CorNum[!is.na(KilosRealesCorte)]),
      KilosComponente = sum(KilosRealesCorte), .groups = "drop"
    ) |>
    dplyr::left_join(barridos[c("IdBarrido", "CortesParciales")], by = "IdBarrido", relationship = "many-to-one") |>
    dplyr::group_by(IdBarrido) |>
    dplyr::mutate(
      ComposicionDisponible = dplyr::n() == length(.componentes) && all(CortesConKilos == CortesParciales),
      KilosBarrido = dplyr::if_else(ComposicionDisponible, sum(KilosComponente), NA_real_),
      PctRealBarrido = dplyr::if_else(KilosBarrido > 0, 100 * KilosComponente / KilosBarrido, NA_real_)
    ) |>
    dplyr::ungroup()
  list(barridos = barridos, cortes_barrido = mapa, composicion_barrido = composicion)
}

# Extracción de solo lectura ----

# Las llaves son numéricas y se consultan en lotes para limitar el tamaño del SQL.
.consultar_por_llaves <- function(llaves, campo, tabla, consulta, columnas) {
  llaves <- unique(llaves[c("CiaCod", "SucCod", campo)])
  if (!nrow(llaves)) return(NULL)
  if (anyNA(llaves) || !all(vapply(llaves, function(x) all(grepl("^[0-9]+$", as.character(x))), logical(1)))) {
    stop("La consulta por lote recibió llaves inválidas.", call. = FALSE)
  }
  grupos <- split(llaves, list(llaves$CiaCod, llaves$SucCod), drop = TRUE)
  dplyr::bind_rows(lapply(grupos, function(grupo) {
    lotes <- split(grupo[[campo]], (seq_len(nrow(grupo)) - 1L) %/% 500L)
    dplyr::bind_rows(lapply(lotes, function(codigos) {
      consulta(bd = "cafesys", query = sprintf(
        "SELECT %s FROM %s t WHERE t.CiaCod = %s AND t.SucCod = %s AND t.%s IN (%s)",
        columnas, tabla, grupo$CiaCod[1L], grupo$SucCod[1L], campo, paste(codigos, collapse = ", ")
      ))
    }))
  }))
}

PrepararDatosTrilla <- function(desde = as.Date("2020-01-01"), consulta = racafeBD::ConsultaSistema) {
  desde <- as.Date(desde)
  if (length(desde) != 1L || is.na(desde) || !is.finite(as.numeric(desde))) {
    stop("Indique una fecha inicial válida.", call. = FALSE)
  }
  # Se incluye Arenales en el universo auditado. Trilladora 12 queda fuera.
  alcance <- "CiaCod = 10 AND SucCod IN (15, 20, 26, 30, 32, 35, 50, 55)"
  recibo <- sprintf("%s AND CEsCod = 'AC' AND RegFchEnt >= '%s'", alcance, format(desde, "%Y-%m-%d"))
  vinculo <- "r.CiaCod = t.CiaCod AND r.SucCod = t.SucCod"
  columnas_entrada <- paste(
    "CiaCod, SucCod, RegNro, RBscTiqNro, RegFchEnt, RegHorEnt, CEsCod, TipCaf, CalCod, RegPusCsc,",
    "RegKlsBru, RegTarBru, RegTarEmp, RegKlsRec, RegKlsNeg, RegKlsAsi, RegPBDApl, RegAjtKls,",
    "RegBul, RegPCaDia, RegPKiDia, EvaPorHum, EvaGrsMue, EvaGrsAlm, EvaGrsMMa, EvaGrsCon, EvaGrsPas, EvaGrsRip"
  )
  columnas_factura <- paste(
    "t.CiaCod, t.SucCod, t.RegNro, FCoNro, FCoRen, FCoRegAnu, FCoKls1, FcoAjsOfe,",
    "FFtrCons, FFtrPasi, FFtrRipi, FFtrMerm, FUniCons, FUniPasi, FUniRipi,",
    "FCoPCaNegA, FCoPCaAutA, FCoFchRed, FCoValA, FcoOfeOri"
  )
  regtrn <- consulta(bd = "cafesys", query = paste("SELECT", columnas_entrada, "FROM REGTRN WHERE", recibo))
  fcotrn1 <- consulta(
    bd = "cafesys",
    query = paste("SELECT", columnas_factura, "FROM FCOTRN1 t WHERE EXISTS (SELECT 1 FROM REGTRN r WHERE",
                  vinculo, "AND r.RegNro = t.RegNro AND", recibo, ")")
  )
  calidades <- consulta(bd = "cafesys", query = "SELECT TipCaf, CalCod, CalNom FROM CALTRN")
  usos <- consulta(bd = "cafesys", query = "SELECT CiaCod, PusCsc, PusUso FROM BSCUSO WHERE CiaCod = 10")
  sucursales <- data.frame(
    SucCod = c(15L, 20L, 26L, 30L, 32L, 35L, 50L, 55L),
    Sucursal = c("Bogotá Bachué", "Medellín", "Popayán", "Armenia", "Arenales", "Pereira", "Bucaramanga", "Huila")
  )
  columnas_detalle <- paste(
    "t.CiaCod, t.SucCod, CorNum, CorDetNum, CorEntOri, CorDetKls, CorDetAjs,",
    "CorTip, CorTipCsc, CorDetEst, CorTrsl, CorSinEnt, CorSinKls, CFtrCons, CFtrPasi, CFtrRipi, CFtrMer"
  )
  cordet <- consulta(
    bd = "cafesys",
    query = paste("SELECT", columnas_detalle,
                  "FROM CORDET t WHERE EXISTS (SELECT 1 FROM REGTRN r WHERE", vinculo,
                  "AND r.RegNro = t.CorEntOri AND", recibo, ")")
  )
  cortrll <- consulta(
    bd = "syscafe",
    query = paste("SELECT CiaCod, SucCod, CorNum, CorFch, CorReg, CorRegNom, CorAjs, CorEst, TipCaf, CalCod,",
                  "CorBrrdo, CorEntIni, CorEntFnl, CorEstTri, CorLiqFnl, CTotKlsO, CPorRea, CVlrObt, CorPrmUso",
                  "FROM CORTRLL WHERE", alcance, "AND CorFch >=", sprintf("'%s'", format(desde, "%Y-%m-%d")))
  )
  detalle_completo <- .consultar_por_llaves(cortrll, "CorNum", "CORDET", consulta, columnas_detalle)
  if (is.null(detalle_completo)) detalle_completo <- cordet[0, ]

  # Un corte del periodo puede incorporar entradas que no cumplen la ventana inicial de recibo.
  detalle_historico <- detalle_completo |>
    dplyr::filter(!is.na(CorEntOri), CorEntOri > 0, toupper(trimws(CorSinEnt)) == "N") |>
    dplyr::mutate(RegNro = CorEntOri) |>
    dplyr::anti_join(regtrn, by = .llave_entrada, na_matches = "never")
  llaves_historicas <- unique(detalle_historico[.llave_entrada])
  historicas <- .consultar_por_llaves(llaves_historicas, "RegNro", "REGTRN", consulta, columnas_entrada)
  facturas_historicas <- .consultar_por_llaves(llaves_historicas, "RegNro", "FCOTRN1", consulta, columnas_factura)
  regtrn <- dplyr::bind_rows(regtrn, historicas)
  fcotrn1 <- dplyr::bind_rows(fcotrn1, facturas_historicas)
  cordet <- dplyr::bind_rows(cordet, dplyr::select(detalle_historico, -RegNro))
  incidencias <- llaves_historicas |>
    dplyr::anti_join(regtrn, by = .llave_entrada, na_matches = "never") |>
    dplyr::mutate(Incidencia = "ENTRADA_ORIGEN_NO_ENCONTRADA")
  regtrn <- regtrn |>
    dplyr::left_join(sucursales, by = "SucCod", relationship = "many-to-one") |>
    dplyr::left_join(unique(calidades), by = c("TipCaf", "CalCod"),
                     na_matches = "never", relationship = "many-to-one") |>
    dplyr::left_join(unique(usos), by = c("CiaCod", "RegPusCsc" = "PusCsc"),
                     na_matches = "never", relationship = "many-to-one") |>
    dplyr::mutate(CalNom = trimws(CalNom), FactorUso = as.numeric(PusUso))
  entradas <- .conciliar_asignacion(PrepararEntradas(regtrn, fcotrn1), cordet, tolerancia = 0.01)
  recibo <- .composicion_recibo(entradas)
  cierre <- .composicion_cierre(cortrll)
  factores <- .factores_factura(fcotrn1)
  tablas <- list(entradas = entradas, facturas = fcotrn1, detalle_cortes = cordet, cortes = cortrll,
       composicion_recibo = recibo, composicion_entradas = .composicion_entradas(entradas, recibo),
       factores_entradas = factores, factores_cortes = .factores_por_corte(detalle_completo, factores),
       incidencias = incidencias,
       composicion_asignacion = .composicion_asignacion(cordet, entradas, recibo),
       composicion_cierre = cierre, detalle_cortes_completo = detalle_completo,
       conciliacion_cortes = .conciliar_cortes(cierre, detalle_completo, tolerancia = 0.01),
       sucursales = sucursales, calidades = calidades, usos_bascula = usos)
  c(tablas, .preparar_barridos(cierre))
}

# Publicación para Shiny ----

PublicarDatosTrilla <- function(archivo = file.path("APP", "data", "trilla.rds"),
                               desde = as.Date("2020-01-01"), consulta = racafeBD::ConsultaSistema) {
  datos <- PrepararDatosTrilla(desde, consulta)
  publicacion <- list(
    version_esquema = 1L, fecha_generacion = Sys.time(), desde = as.Date(desde),
    orden_barridos = c("CiaCod", "SucCod", "CorFch", "CorNum"),
    tablas = datos
  )
  directorio <- dirname(archivo)
  if (!dir.exists(directorio)) dir.create(directorio, recursive = TRUE)
  temporal <- tempfile(".trilla-", tmpdir = directorio, fileext = ".rds")
  on.exit(unlink(temporal), add = TRUE)
  saveRDS(publicacion, temporal)
  if (!file.rename(temporal, archivo)) {
    stop("No se pudo publicar el RDS en ", archivo, call. = FALSE)
  }
  message("Datos de trilla publicados en ", normalizePath(archivo))
  invisible(publicacion)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) > 2L) stop("Uso: Rscript DataPrep.R [archivo.rds] [AAAA-MM-DD]", call. = FALSE)
  if (!length(args)) PublicarDatosTrilla()
  if (length(args) == 1L) PublicarDatosTrilla(archivo = args[1L])
  if (length(args) == 2L) PublicarDatosTrilla(archivo = args[1L], desde = args[2L])
}
