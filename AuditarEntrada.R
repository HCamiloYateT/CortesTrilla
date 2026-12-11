# Ejecutar desde CortesTrilla, con SYS_UID y SYS_PWD configurados:
# Rscript AuditarEntrada.R 20 56414
# Rscript AuditarEntrada.R 20 56414 --solo-archivos
# También se puede cargar con source("AuditarEntrada.R").
# Los resultados se imprimen en consola. Las consultas SQL son de lectura.

auditar_entrada <- function(sucursal, entrada, cia = 10, proyecto = ".",
                            solo_archivos = FALSE, consulta = NULL) {
  entero <- function(x) {
    x <- as.character(x)
    if (length(x) != 1L || is.na(x) || !grepl("^[0-9]{1,15}$", x)) {
      stop("Sucursal, entrada y compañía deben ser enteros positivos.")
    }
    if (as.numeric(x) <= 0) stop("La llave debe ser positiva.")
    sub("^0+(?=[0-9])", "", x, perl = TRUE)
  }
  sucursal <- entero(sucursal)
  entrada <- entero(entrada)
  cia <- entero(cia)
  if (!dir.exists(proyecto)) stop("La carpeta del proyecto no existe.")
  if (is.null(consulta) && !solo_archivos) {
    paquete <- if (requireNamespace("racafeBD", quietly = TRUE)) "racafeBD" else "racafe"
    consulta <- getExportedValue(paquete, "ConsultaSistema")
  }

  cat("Auditoría de entrada", entrada, "| Sucursal", sucursal, "| Compañía", cia, "\n")
  tablas <- list()
  registro <- list()
  auditar_fuente <- function(nombre, origen, alcance, obtener, omitir = FALSE) {
    estado <- "ok"
    mensaje <- ""
    resultado <- NULL
    if (omitir) {
      estado <- "omitido"
      mensaje <- "No hay archivo o llave disponible para este cruce."
    } else {
      resultado <- tryCatch(obtener(), error = function(e) {
        estado <<- "error"
        mensaje <<- conditionMessage(e)
        NULL
      })
      if (estado == "ok" && !is.data.frame(resultado)) {
        estado <- "error"
        mensaje <- "La consulta no devolvió un data.frame."
        resultado <- NULL
      }
      if (estado == "ok" && nrow(resultado) == 0L) estado <- "sin_filas"
    }
    if (!is.null(resultado)) tablas[[nombre]] <<- resultado
    registro[[nombre]] <<- data.frame(
      tabla = nombre, origen = origen, alcance = alcance, estado = estado,
      filas = if (is.null(resultado)) NA_integer_ else nrow(resultado),
      mensaje = mensaje
    )
    cat("\n--- ", nombre, " [", origen, "] ---\n", alcance, "\n", sep = "")
    if (estado == "ok") {
      print(as.data.frame(resultado), row.names = FALSE, max = max(1, nrow(resultado) * ncol(resultado)))
    } else {
      cat(estado, if (nzchar(mensaje)) paste0(" — ", mensaje), "\n", sep = "")
    }
    resultado
  }

  valores <- function(datos, columna) unique(as.character(datos[[columna]]))
  literal <- function(x) paste0("N'", gsub("'", "''", as.character(x), fixed = TRUE), "'")
  en <- function(columna, x) {
    x <- unique(x[!is.na(x) & nzchar(x)])
    if (!length(x)) return("1 = 0")
    paste0(columna, " IN (", paste(literal(x), collapse = ", "), ")")
  }
  pares <- function(datos, columnas, destino = columnas) {
    if (is.null(datos) || !all(columnas %in% names(datos))) return("1 = 0")
    llaves <- unique(datos[stats::complete.cases(datos[columnas]), columnas, drop = FALSE])
    if (!nrow(llaves)) return("1 = 0")
    # EXISTS conserva el grano de la tabla consultada, incluso con llaves repetidas.
    filas <- vapply(seq_len(nrow(llaves)), function(i) {
      paste0("(", paste(literal(unlist(llaves[i, , drop = FALSE])), collapse = ", "), ")")
    }, character(1))
    paste0("EXISTS (SELECT 1 FROM (VALUES ", paste(filas, collapse = ", "),
           ") k(a, b) WHERE ", destino[1], " = k.a AND ", destino[2], " = k.b)")
  }
  sql <- function(tabla, bd, donde, alcance, columnas = "*", nombre = tabla) {
    auditar_fuente(nombre, bd, alcance, function() {
      consulta(bd = bd, query = paste("SELECT", columnas, "FROM", tabla, "WHERE", donde))
    }, omitir = solo_archivos || identical(donde, "1 = 0"))
  }
  compania <- paste("CiaCod =", cia)
  suc <- paste("SucCod =", sucursal)
  reg <- paste(compania, "AND", suc, "AND RegNro =", entrada)
  cortes <- detalle <- recibo <- NULL

  if (!solo_archivos) {
    recibo <- sql("REGTRN", "cafesys", reg, "Entrada original")
    sql("FCOTRN1", "cafesys", reg, "Facturas y ajustes, incluidas las anuladas")
    detalle <- sql("CORDET", "cafesys", paste(compania, "AND", suc, "AND CorEntOri =", entrada),
                   "Coincidencia por sucursal y entrada de origen registrada, todos los tipos")
    cornum <- valores(detalle, "CorNum")
    cortes <- sql("CORTRLL", "syscafe",
                  if (length(cornum)) paste(compania, "AND", suc, "AND", en("CorNum", cornum)) else "1 = 0",
                  "Cortes vinculados por CORDET, todos los estados y revisiones")
    sql("CORTRLL", "syscafe",
        paste(compania, "AND", suc, "AND", entrada, "BETWEEN CorEntIni AND CorEntFnl"),
        "Cortes cuyo rango contiene la entrada. Coincidencia de rango sin vínculo confirmado.",
        nombre = "CORTRLL_por_rango")

    sql("CALTRN", "cafesys", pares(recibo, c("TipCaf", "CalCod")), "Calidad y tipo de café")
    sql("BSCUSO", "cafesys", paste(compania, "AND", en("PusCsc", valores(recibo, "RegPusCsc"))),
        "Factor de uso de la entrada")
    sql("CNDTRN", "cafesys", en("CndCed", valores(recibo, "CndCed")), "Conductor",
        "CndCed, CndRazSoc")
    personas <- sql("NPERSONA", "syscafe",
                    en("PerCod", unlist(lapply(c("PrvNit", "AsoCed", "RegDueCed"),
                                             function(campo) valores(recibo, campo)))),
                    "Proveedor, asociado y dueño", "PerCod, PerTip, PerTipPer, PerRazSoc, CiuCodSt2")
    auditar_fuente("ANDIVIPOLA", "CargarDatos", "Municipios de la entrada y de las personas", function() {
      paquete <- if (requireNamespace("racafeBD", quietly = TRUE)) "racafeBD" else "racafe"
      datos <- getExportedValue(paquete, "CargarDatos")("ANDIVIPOLA")
      datos[as.character(datos$CodMpio) %in% c(valores(recibo, "RegCiuC"),
                                                valores(personas, "CiuCodSt2")), , drop = FALSE]
    }, omitir = !nrow(as.data.frame(recibo)))

    fechas <- valores(recibo, "RegFchEnt")
    precios <- sql("EXPHOTR2", "syscafe", en("HTFec", fechas), "Precio de carga en la fecha de recibo")
    sql("EXPHOTRA", "syscafe", en("HTFec", fechas), "Cabecera del precio de carga en fecha de recibo")
    sql("EXPFACON", "syscafe", en("FactSec", valores(precios, "FactSec")), "Factores del precio de carga")

    # El código de preparación usa órdenes y pedidos como contexto mensual de la sucursal.
    meses <- unique(substr(valores(cortes, "CorFch"), 1L, 7L))
    meses <- meses[!is.na(meses) & grepl("^[0-9]{4}-(0[1-9]|1[0-2])$", meses)]
    ordenes <- sql("ORDTRLL", "cafesys",
                   if (length(meses)) paste(suc, "AND", en("CONVERT(char(7), COTrFec, 120)", meses)) else "1 = 0",
                   "Contexto comercial por sucursal y mes de corte; no asignación de la entrada")
    lotes <- sql("LOTORD", "cafesys",
                 paste(compania, "AND", suc, "AND", en("COTrCod", valores(ordenes, "COTrCod"))),
                 "Lotes de las órdenes del contexto mensual")
    exp_lotes <- sql("EXPLOT1", "syscafe",
                     paste(compania, "AND", suc, "AND", en("LotCod", valores(lotes, "CLotCod"))),
                     "Pedidos y líneas de los lotes del contexto")
    lineas <- sql("EXPPEDI1", "syscafe",
                  paste(compania, "AND", pares(exp_lotes, c("PdcCod", "PdcLin"))),
                  "Líneas de pedido del contexto")
    pedidos <- en("PdcCod", valores(exp_lotes, "PdcCod"))
    sql("EXPPEDID", "syscafe", paste(compania, "AND", pedidos), "Cabeceras de pedido del contexto")
    sql("TEXPPSAN", "syscafe", paste(compania, "AND", pedidos), "Anulaciones de pedido del contexto")
    sql("NMARCAS", "syscafe", en("MrcCod", valores(lineas, "MrcCod")), "Marcas de las líneas")
    sql("NTIPPROD", "syscafe", paste(compania, "AND", en("LinProCod", valores(lineas, "LinProCod"))),
        "Líneas de producto del contexto")
    sql("NLINEANE", "syscafe",
        paste(compania, "AND", en("LinNegCod", c(valores(lineas, "LinNegCod"), valores(lotes, "CLotLinNeg")))),
        "Líneas de negocio del contexto")
    comercial <- sql("NMARCOM", "syscafe", en("MCCod", valores(lineas, "MCCod")), "Marcas comerciales")
    sql("NPREPARA", "syscafe", en("CodPre", valores(comercial, "CodPre")), "Preparaciones comerciales")
  }

  auditar_fuente("filtros_preparacion", "reglas del código", "Elegibilidad de filas fuente", function() {
    revisar <- function(datos, campos, calcular) {
      if (is.null(datos) || !all(campos %in% names(datos))) return(datos)
      calcular(datos)
    }
    entrada_etl <- revisar(recibo, c("CEsCod", "RegFchEnt", "RegKlsBru", "RegTarBru",
                                    "RegTarEmp", "RegKlsRec"), function(d) {
      d$KilosNetosETL <- with(d, RegKlsBru - RegTarBru - RegTarEmp - RegKlsRec)
      d$PasaFiltroETL <- with(d, CEsCod == "AC" & as.Date(RegFchEnt) >= "2015-01-01" &
                                   KilosNetosETL > 0)
      d[c("SucCod", "RegNro", "KilosNetosETL", "PasaFiltroETL")]
    })
    entrada_etl
  }, omitir = is.null(recibo))

  leer_local <- function(archivo, filtrar) {
    ruta <- file.path(proyecto, archivo)
    auditar_fuente(archivo, "archivo local", "Cruce sobre el archivo disponible", function() {
      datos <- readxl::read_xlsx(ruta, sheet = 1L)
      filtrar(datos)
    }, omitir = !file.exists(ruta))
  }
  coincide <- function(datos, columna, llave) {
    if (!columna %in% names(datos)) stop("Falta la columna ", columna)
    as.character(datos[[columna]]) %in% llave
  }
  for (archivo in c("Entradas.xlsx", "DataEntradas.xlsx")) {
    leer_local(archivo, function(d) {
      d[coincide(d, "SucCod", sucursal) & coincide(d, "RegNro", entrada), , drop = FALSE]
    })
  }
  leer_local("Cortes.xlsx", function(d) {
    directo <- coincide(d, "CorNum", valores(detalle, "CorNum"))
    rango <- with(d, !is.na(CorEntIni) & !is.na(CorEntFnl) &
                    as.numeric(entrada) >= CorEntIni & as.numeric(entrada) <= CorEntFnl)
    d$VinculoCORDET <- directo
    d$CoincideRango <- rango
    d[coincide(d, "SucCod", sucursal) & (directo | rango), , drop = FALSE]
  })
  nombres_sucursal <- c("15" = "BACHUE", "20" = "MEDELLIN", "26" = "POPAYAN",
                        "30" = "ARMENIA", "32" = "ARENALES", "35" = "PEREIRA",
                        "50" = "BUCARAMANGA", "55" = "HUILA")
  normalizar <- function(x) toupper(trimws(iconv(x, to = "ASCII//TRANSLIT")))
  cortes_locales <- valores(tablas[["DataEntradas.xlsx"]], "CorNum")
  ids_confirmados <- c(valores(detalle, "CorNum"), cortes_locales)
  ids_confirmados <- ids_confirmados[!is.na(ids_confirmados) & nzchar(ids_confirmados)]
  for (archivo in c("data_modelo.csv", "data_train.csv", "data_test.csv")) {
    ruta <- file.path(proyecto, "data", archivo)
    auditar_fuente(archivo, "archivo local", "Cortes históricos confirmados en la preparación", function() {
      d <- read.csv(ruta, check.names = FALSE, colClasses = "character")
      misma_sucursal <- if ("SucCod" %in% names(d)) {
        coincide(d, "SucCod", sucursal)
      } else {
        normalizar(d$Sucursal) %in% unname(nombres_sucursal[sucursal])
      }
      d[misma_sucursal & coincide(d, "CorNum", ids_confirmados), , drop = FALSE]
    }, omitir = !file.exists(ruta) || !length(ids_confirmados))
  }
  fechas_locales <- unique(c(valores(tablas[["REGTRN"]], "RegFchEnt"),
                            valores(tablas[["DataEntradas.xlsx"]], "RegFchEnt")))
  leer_local("EventosClimaticos 1.xlsx", function(d) {
    fechas <- as.Date(d$Fecha)
    anteriores <- lapply(as.Date(substr(fechas_locales, 1L, 10L)), function(f) {
      candidatas <- which(!is.na(fechas) & fechas <= f)
      if (length(candidatas)) candidatas[which.max(fechas[candidatas])] else integer()
    })
    d[unique(unlist(anteriores, use.names = FALSE)), , drop = FALSE]
  })

  resumen <- do.call(rbind, registro)
  cat("\n--- Resumen ---\n")
  print(resumen[c("tabla", "origen", "estado", "filas")], row.names = FALSE)
  invisible(resumen)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (!(length(args) == 2L || (length(args) == 3L && args[3] == "--solo-archivos"))) {
    stop("Uso: Rscript AuditarEntrada.R SUCURSAL ENTRADA [--solo-archivos]")
  }
  auditar_entrada(args[1], args[2], solo_archivos = length(args) == 3L)
}
