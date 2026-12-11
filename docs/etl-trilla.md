# ETL de entradas y cortes de trilla

## Datos y cálculos del RDS

| Resultado | Fuente y regla |
|---|---|
| `entradas` | `REGTRN` por compañía, sucursal y entrada. Conserva los pesos fuente, resta taras e impurezas para obtener el peso físico y agrega `RegAjtKls` para obtener el peso negociado calculado. |
| `facturas` | Líneas originales de `FCOTRN1`, incluidas anuladas, con kilos, ajustes, factores, precios negociados y autorizados y campos de referencia comercial. |
| `factores_entradas` | Factores y precios observados por entrada y campo. Promedio ponderado por los kilos positivos de las líneas vigentes con valor disponible. Conserva cobertura, denominador y campo de origen. |
| `factores_cortes` | Diferencia entre el factor de factura y el de `CORDET` sobre los mismos aportes válidos, ponderada por kilos base y netos por separado. Conserva la cobertura de cada comparación. |
| `composicion_entradas` | Momentos **Antes de bonificar o descontar** y **Después de bonificar o descontar**, con proporciones de 0 a 1. La merma posterior es un residuo comercial. Conserva diferencias de muestra y estados sin normalizar porcentajes. |
| `composicion_asignacion` | `CORDET` vinculado por `CorEntOri`. Prorratea kilos físicos y ajuste de recibo por la fracción utilizada. Expone proporciones sobre kilos físicos, base negociada y base ajustada. |
| `composicion_cierre` | Momento **Real** en `CORTRLL`. Conserva los porcentajes reportados por el sistema y valida la composición de la revisión vigente. |
| `incidencias` | Claves de origen identificadas en el detalle de los cortes del período que no pudieron recuperarse en `REGTRN`. |

Los recibos activos desde la fecha inicial definen la consulta inicial. El detalle completo de los
cortes del período incorpora las entradas de origen que quedaron fuera de esa consulta y sus facturas.
El archivo conserva nombres y escalas de las tablas existentes para que las vistas actuales sigan
leyendo publicaciones anteriores.

## Comparación con las preparaciones anteriores

- Ambas versiones anteriores relacionan entradas con `CORDET` por sucursal y `CorEntOri`, y el
  detalle con `CORTRLL` por sucursal y `CorNum`. El ETL actual conserva compañía en ambas llaves.
- Se recuperan el factor de rendimiento de recibo y los promedios ponderados de factura.
  La cobertura permite distinguir un factor observado en parte de las líneas.
- El armado anterior reemplazaba factores faltantes con agregados diarios y redondeaba la fracción
  asignada. La publicación actual conserva los faltantes y calcula la fracción a precisión completa.
- Los cortes de barrido conservan la transición S → N y los S consecutivos. El orden de fecha y número
  es provisional hasta verificar la secuencia operativa en el sistema.

## Validaciones pendientes

La fecha económica, las dimensiones de los factores diarios, la vigencia de parámetros teóricos,
el ponderador de liquidación, la disponibilidad de inventario y los estados efectivos de negociación
requieren fuentes operativas verificadas. Para comparar contra el libro de cálculo y reproducir su
valoración faltan `Calculadora.xlsx` e `Informe.docx`. El RDS actual es una fotografía de la extracción
y su fecha de generación. Un histórico de vigencias requiere evidencia de cuándo cambió cada dato.
