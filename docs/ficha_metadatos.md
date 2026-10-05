# Ficha de trazabilidad y metadatos

## Identificación del conjunto de datos

| Campo | Valor |
|---|---|
| Sistema evaluado | Fresadora industrial instrumentada |
| Conjunto de datos | AI4I 2020 Predictive Maintenance Dataset |
| Fuente | UCI Machine Learning Repository, dataset id 601 |
| DOI | 10.24432/C5HS5C |
| Licencia | CC BY 4.0 |
| Naturaleza | Sintético, generado para reflejar datos reales de mantenimiento predictivo industrial |
| Registros | 10,000 |
| Archivo | `data/raw/ai4i2020.csv` |

## Variables

| Variable | Descripción | Unidad | Tipo | Rango nominal | Condiciones de adquisición |
|---|---|---|---|---|---|
| Air temperature | Temperatura del aire ambiente en la celda | K | Continua | 295.3 – 304.5 K | Muestreo por ciclo de maquinado |
| Process temperature | Temperatura en la zona de corte | K | Continua | 305.7 – 313.8 K | Termopar; misma base temporal que la anterior |
| Rotational speed | Velocidad angular del husillo | rpm | Continua | 1168 – 2886 rpm | Encoder del husillo; potencia de referencia 2860 W |
| Torque | Par aplicado en el husillo | N·m | Continua | 3.8 – 76.6 N·m | Sensor de par; sin valores negativos por construcción |
| Tool wear | Tiempo acumulado de uso de la herramienta | min | Continua | 0 – 253 min | Contador acumulado; se reinicia al cambiar herramienta |
| Type | Variante de calidad del producto | — | Categórica nominal | L / M / H | Etiqueta de la orden de producción |

Los rangos declarados fueron verificados contra la ejecución real
(`output/tables/03_resumen_descriptivo.csv`) y coinciden con los valores
mínimo y máximo observados en las 10,000 lecturas.

## Variables derivadas (calculadas en `06_validacion_fisica.R`)

| Variable | Definición | Unidad | Banda de operación observada |
|---|---|---|---|
| Potencia mecánica | P = par × velocidad angular | W | 3515 – 8998 W sin falla de potencia |
| Salto térmico | Temperatura de proceso − temperatura de aire | K | 7.6 – 12.1 K |

## Nota sobre la naturaleza del dato

El conjunto es sintético por diseño: los autores lo publicaron porque los
datos reales de mantenimiento predictivo rara vez son divulgables. Esto debe
declararse explícitamente en el reporte. La consecuencia metodológica es que
algunas variables fueron construidas por caminata aleatoria normalizada, lo
que condiciona la interpretación del diagnóstico de normalidad: un ajuste
gaussiano casi perfecto en esas variables refleja el modelo generador y no
necesariamente el comportamiento físico de un husillo real.
