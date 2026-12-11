# Vistas del proceso ----

.vistas <- list(
  entradas = list(titulo = "Entradas", icono = "truck",
                  descripcion = "Pesos de recibo, calidad, evaluación de la muestra y liquidación comercial."),
  masa = list(titulo = "Masa de entradas", icono = "layer-group",
              descripcion = "Composición por calidad y perfil estadístico según los kilos aportados."),
  asignacion = list(titulo = "Asignación a cortes", icono = "link",
                    descripcion = "Detalle de las asignaciones, kilos aportados y ajustes de cada entrada."),
  barridos = list(titulo = "Cortes de barrido", icono = "chart-pie",
                  descripcion = "Composición física y liquidación de barridos históricos e hipotéticos.")
)

# Capítulos del sidebar ----

.capitulos <- list(
  Entradas = list(icono = "truck", paginas = c(
    entradas = "Generalidades", entrada_individual = "Consulta individual", masa = "Análisis de masas",
    facturacion = "Facturación y factores de liquidación", pendientes = "Pendientes de asignación",
    valoracion = "Valoración de materia prima"
  )),
  "Cortes de trilla" = list(icono = "layer-group", paginas = c(
    cortes = "Generalidades", ultimo_barrido = "Último barrido a barrido", asignacion = "Cortes parciales",
    barridos = "Cortes de barrido", composicion = "Composición", liquidaciones = "Liquidaciones y valoraciones"
  )),
  "Modelos de estimación" = list(icono = "chart-line", paginas = c(
    desempeno = "Desempeño del modelo", estimacion_sucursal = "Estimación por sucursal",
    estimacion_pendientes = "Estimación de pendientes", simulacion = "Simulación de cortes"
  ))
)

.paginas <- unlist(lapply(.capitulos, function(x) x$paginas), use.names = FALSE)
names(.paginas) <- unlist(lapply(.capitulos, function(x) names(x$paginas)), use.names = FALSE)
