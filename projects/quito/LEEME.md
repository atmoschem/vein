# Inventario de emisiones vehiculares en ruta de Quito, 2024 y 2025

Este proyecto de VEIN contiene los scripts con los que se calculó el inventario de emisiones vehiculares en ruta del Distrito Metropolitano de Quito (DMQ) para 2024 y la proyección 2025 (informe de noviembre de 2026). Con los mismos datos de entrada, los scripts reproducen las cifras publicadas.

English summary: scripts of the Quito on-road emission inventory for 2024 and 2025. The two large inputs (SUMO network and WRF domain) are not in the repository, see "Datos que no están en el repositorio". Run `QUITO_YEAR=2024 Rscript run_inventory.R` and check the run with `QUITO_YEAR=2024 Rscript scripts/validate.R`.

## Versiones

- R 4.5.3.
- vein 2.1.0, compilado en r-universe desde el commit `5254f326` de `atmoschem/vein`. Para instalar esa misma versión:

```r
remotes::install_github("atmoschem/vein@5254f326")
```

- Paquetes: sf, data.table, eixport, cptcity, ggplot2, readxl, ncdf4 y units.

## Datos que no están en el repositorio

Dos archivos pesan demasiado para el repositorio. Hay que pedirlos a Sergio Ibarra-Espinosa (sibarrae@umd.edu) y copiarlos en estas carpetas del proyecto:

| Archivo | Tamaño | Contenido |
|---|---:|---|
| `network/net_sumo_v2.gpkg` | 39 MB | Red vial de la simulación SUMO del DMQ: 149 218 tramos y 14 870 km, con el flujo de la hora base por grupo (`pc`, `lcv`, `trucks`, `bus`, `mc`, `taxi`), la velocidad en hora pico (`ps`), la velocidad con vía libre (`ffs`) y la capacidad |
| `wrf/wrfinput_d04` | 82 MB | Dominio 4 de WRF, 141 x 141 celdas de 0,98 km². Define la grilla de `post/grids` y del NetCDF |

Para comprobar que son los mismos archivos del inventario publicado (`sha256sum` en Linux o macOS, `tools::md5sum()` en R):

```text
sha256  301b42b857804057deca82802f0a7cef63a35b2f61bcee353fdc38523fe2c65e  network/net_sumo_v2.gpkg
sha256  ceb23511242283b18b1011a1c17c2f46ee00e98e435745d80a5fda981a455477  wrf/wrfinput_d04
md5     7311c22980de0fdc6971f60a8e85df04  network/net_sumo_v2.gpkg
md5     631c7e4603b09e3a3a33b5c3c22af82e  wrf/wrfinput_d04
```

`net_sumo_v2.gpkg` sale de la simulación SUMO del DMQ (`quito_dmq_sin_filtrar_guayasamin_fix.net.xml`, generado con netconvert 1.27.1). La exportación de SUMO trae los flujos de cada tramo con la geometría en coordenadas locales de SUMO. `config/georef_net_sumo.R` la georreferencia con el `netOffset` y la proyección que SUMO escribe en el encabezado del `.net.xml` (`<location netOffset="-701839.49,82599.75" ...>`) y la pasa a EPSG:31986. Solo cambia la geometría: los tramos, su orden y sus atributos quedan iguales. Así se hizo el archivo del inventario publicado.

El resto de los datos de entrada está en el repositorio, en `config/inventory_ecuador_2026.xlsx` (sha256 `b887ca0e3cec65fdfdf65e8db54d1daff3d68b553f77cd95ca1b290714f7e513`, md5 `7be17674cf6095350a81eaf9d98a36be`): la flota de referencia nacional (INEC ESTRA 2024, 62 tipos de vehículo, modelos 1960 a 2026), las ventas de combustible de EP Petroecuador para Quito (`UF = "QU"`, 2024 y 2025), la temperatura de junio, la tabla de normas Euro, los perfiles horarios y el kilometraje por edad.

`network/synthetic_quito.gpkg` es una red sintética de 1 614 tramos con las mismas columnas. Sirve para probar la cadena (cambiar `net_file` en `scripts/02_main_network.R`), pero no reproduce el inventario y también necesita `wrf/wrfinput_d04` en los pasos 09 y 10.

## Cómo correr el inventario

Conviene correr cada año en una copia aparte del proyecto, como se hizo para el inventario publicado. Desde una terminal, dentro de la carpeta del proyecto:

```bash
QUITO_YEAR=2024 Rscript run_inventory.R > run_2024.log 2>&1
QUITO_YEAR=2024 Rscript scripts/validate.R
```

Desde R o RStudio, con el directorio de trabajo en la carpeta del proyecto:

```r
Sys.setenv(QUITO_YEAR = "2025")
source("run_inventory.R")
source("scripts/validate.R")
```

`QUITO_YEAR` define el año en todos los pasos; si no se define, el año es 2024. `run_inventory.R` corre los pasos 01 a 11, que producen los resultados publicados. `main_split.R` agrega los pasos 12 (mecanismo químico) y 13 (archivos wrfchemi), que necesitan los demás archivos `wrfinput` de WRF. `main.R` tiene la misma cadena en un solo archivo.

Cada año usó entre 35 y 50 GB de RAM y tardó unos 2,4 días con 40 núcleos lógicos. Las dos corridas se hicieron en paralelo en un servidor de 80.

## Pasos

| Paso | Scripts | Qué hace |
|---|---|---|
| 01 | `01_main_config.R` y `config/config.R` | Lee el libro de entrada y deja los 40 años de modelo más recientes. En 2025 usa la cohorte de 2024 para los modelos 2025, porque la matriculación de 2025 estaba incompleta |
| 02 | `02_main_network.R` y `net.R` | Prepara la red |
| 03 | `03_main_traffic.R` y `traffic.R` | Reparte el flujo de cada grupo de la red por tipo, combustible y edad, con las proporciones de la flota y curvas de supervivencia, y calcula la velocidad de cada hora con curvas BPR |
| 04 | `04_main_fuel.R` y `fuel_eval_eea.R` | Calcula el consumo, obtiene `k_G` y `k_D` con las ventas de Quito, escala el tráfico y conserva la velocidad base |
| 05 | `05_main_exhaust.R`, `hot_exhaust_eea.R` y `cold_start_eea.R` | Escape con motor caliente y arranque en frío (EMEP/EEA), con corrección por calidad del combustible y deterioro. El CO2 sale del consumo por balance de carbono |
| 06 | `06_main_evaporatives.R` | Evaporación de gasolina |
| 07 | `07_main_paved_roads.R` y `paved_roads.R` | Polvo de vías pavimentadas (AP-42) |
| 08 | `08_main_wear.R` | Desgaste de frenos y neumáticos |
| 09 | `09_main_post.R` y `post.R` | Tablas, emisiones por tramo y por celda |
| 10 | `10_main_nc.R` y `nc.R` | NetCDF horario |
| 11 | `11_main_plots.R` | Figuras |

## Resultados esperados

Totales anuales (día típico por 365), en t/año:

| Contaminante | 2024 | 2025 |
|---|---:|---:|
| CO2 | 2 939 724 | 2 829 293 |
| CO | 31 760 | 29 657 |
| NOx | 8 894 | 8 719 |
| NO | 7 890 | 7 715 |
| NO2 | 1 004 | 1 004 |
| HC | 1 488 | 1 400 |
| NMHC | 1 504 | 1 416 |
| PM2,5 | 3 355 | 3 315 |
| PM10 | 12 430 | 12 271 |

Los factores de ajuste son `k_D` = 2,963 y `k_G` = 4,489 en 2024, y `k_D` = 2,993 y `k_G` = 4,188 en 2025. El consumo calculado es igual al vendido (diésel: 379,55 y 381,30 millones de litros; gasolina: 803,50 y 755,56 millones de litros) y el CO2 es igual al carbono de ese combustible.

`scripts/validate.R` compara una corrida con estos valores, con dos decimales, y revisa el cierre de combustible, la relación entre CO2 y consumo, que NO + NO2 sea igual a NOx, que no haya valores negativos y el NetCDF.

## Decisiones de método

- El PM10 incluye las partículas de escape, que miden menos de 2,5 µm, en las emisiones por tramo y por celda, en el NetCDF y en las tablas `csv/emissions_by_*.csv`. En la tabla larga `post/DF/emissions.csv.gz` el escape aparece una sola vez, como `PM`.
- Los taxis se reparten dentro del flujo `pc` de la red, y el tráfico diario que define el polvo de la vía cuenta solo los tipos `PC`. La columna `taxi` de la red (10 % de `pc`) no se usa. Con `options(quito.taxi_network_flow = TRUE)` antes de correr, los taxis toman `net$taxi` y entran en el tráfico diario del polvo. Esa opción cambia los resultados y no se usó en el inventario publicado.
- La velocidad de cada tramo se calcula con el flujo antes del ajuste por combustible y no cambia al escalar el tráfico.
- La hoja `euro` asigna la norma por fila de edad desde el modelo 2025 en los dos años, así que en 2024 los modelos 2016, 2001 y 1999 quedan con la norma del año siguiente. Las cifras publicadas incluyen este desfase. El informe estima que deja el CO, los NOx y los hidrocarburos de 2024 entre 3 % y 7 % por debajo, sin efecto en el CO2.
- No se aplica la corrección por revisión técnica vehicular (`IM <- FALSE`). El año es un día típico multiplicado por 365, sin perfiles mensuales.

## Salidas

- `post/nc/emissions_AAAA.nc`: emisiones horarias de un día típico en la grilla de WRF, en g/(h·km²).
- `csv/emissions_by_veh.csv`, `csv/emissions_by_fuel.csv` y `csv/emissions_by_age.csv`: toneladas por día típico; se multiplican por 365 para el año.
- `post/DF/emissions.csv.gz`: gramos por tipo de vehículo, edad, hora, proceso y contaminante.
- `post/streets/*.rds` y `post/grids/*.rds`: emisiones por tramo (g/h) y por celda (g/(h·km²)).
