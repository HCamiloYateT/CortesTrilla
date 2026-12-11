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
