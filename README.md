# Cortes de trilla

Esqueleto Shiny para navegar entre entradas, masa de entradas, asignación a cortes y cortes de barrido.

## Ejecutar la aplicación

Instala `shiny` y `bs4Dash`, los paquetes `racafeCore`, `racafeShiny` y `racafeForms` de
[Libreria-Racafe](https://github.com/HCamiloYateT/Libreria-Racafe), y
[racafeModulos](https://github.com/HCamiloYateT/racafeModulos) con sus dependencias.
Desde la raíz de CortesTrilla:

```r
shiny::runApp("APP")
```

La app carga estilos y logos desde una revisión fija de Compartido. Para trabajar con los recursos
sin conexión, define `RACAFE_SHARED_PATH` con la ruta absoluta a un checkout local antes de arrancar.

El layout sigue la separación de `global.R`, `ui.R`, `server.R` y `misc/ui/` de CRM_Diferenciados
y PlantillaBs4Dash. Las vistas se definen en `APP/misc/config/vistas.R` y las tarjetas de navegación
en `APP/misc/modules/inicio.R`. Esta versión inicia sin conexión a bases de datos.

## Preparar y publicar los datos

Con `racafeBD`, `dplyr` y las credenciales de lectura configuradas, ejecuta desde la raíz:

```sh
Rscript DataPrep.R
```

La salida es `APP/data/trilla.rds`. También puedes indicar la ruta de salida y la fecha inicial
como argumentos. Shiny lee el archivo al arrancar, sin abrir conexiones a la base de datos.

El RDS conserva entradas, facturas, detalle vinculado por entrada, detalle completo por corte,
cortes y revisiones, composición en cada momento, conciliación por corte y correspondencia
de parciales a barridos. Los porcentajes están en escala de 0 a 100. Los barridos se reconstruyen
por fecha y número de corte dentro de cada sucursal. Los límites del histórico y los indicadores
inválidos quedan identificados en `EstadoBarrido`. El saldo disponible de inventario todavía
requiere su fuente propia.

Consulta el [diccionario y el estado del ETL](docs/etl-trilla.md).

## Navegación y filtros

Inicio conserva sus accesos a entradas, masas, asignaciones y barridos. El sidebar agrupa las vistas
en Entradas, Cortes de trilla y Modelos de estimación. El controlbar mantiene la selección aplicada
durante la sesión y permite restablecerla. Los filtros de corte relacionan entradas por el detalle
activo de trilla. El resultado real que se muestra corresponde a la masa completa de cada corte.

Las vistas de valoración y estimación indican sus fuentes pendientes. La fecha de tiquete, procedencia,
personas e inventario requieren datos adicionales en el RDS.

Los códigos de entrada, corte y tiquete se filtran con rangos inclusivos. El control de
embarques utiliza `entradas$CodigoEmbarque` cuando la publicación incluye ese campo.
