# Proyecto Integrador — Estadística Aplicada al Análisis de Datos de Sistemas Electrónicos (ING-2603)

**Sistema:** fresadora industrial instrumentada (AI4I 2020 Predictive Maintenance Dataset)
**Docente:** M.C. Jesús Leonel Arce Valdez — **Periodo:** agosto 2026 – enero 2027
**Equipo XX:** _(completar integrantes)_
**Repositorio:** https://github.com/danilopert-ui/proyecto-integrador-ing2603

Repositorio único del proyecto: cada avance se agrega sobre el anterior sin modificarlo,
y cada entrega queda marcada con una etiqueta de versión en git.

## 1. Cómo reproducir los resultados

1. Abrir `proyecto-integrador.Rproj` en RStudio (fija el directorio raíz).
2. Ejecutar en la consola el avance deseado:

```r
source("R/run_all.R")                      # Avance 1: EDA y outliers
source("R/Proyecto_Avance2_EquipoXX.R")    # Avance 2: inferencia y pruebas de hipótesis
source("R/Proyecto_Final_EquipoXX.R")      # ENTREGA FINAL: U1 + U2 + U3 en un solo script
```

**Para la entrega final y la defensa basta el último script**: integra la caracterización,
la inferencia, el modelado predictivo y la propuesta de optimización, y regenera todas las
tablas y figuras del reporte final en `output/final/` y los datos procesados en
`data/processed/datos_procesados.csv` (tarda de 2 a 3 minutos).

Cada script instala los paquetes que falten la primera vez. Las salidas se regeneran
completas en `output/` (Avance 1) y `output/avance2/` (Avance 2).

## 2. Organización del repositorio

```
proyecto-integrador-ing2603/
├── proyecto-integrador.Rproj      Proyecto de RStudio
├── README.md                      Esta bitácora
├── CHANGELOG.md                   Registro de cambios por versión
├── config.R                       Parámetros del Avance 1
├── data/
│   ├── raw/ai4i2020.csv           Datos originales, solo lectura
│   └── processed/                 Datos depurados (generados)
├── R/
│   ├── 00_setup.R … 06_*.R        Avance 1 (EDA, outliers, validación física)
│   ├── run_all.R                  Ejecuta el Avance 1 completo
│   ├── Proyecto_Avance2_EquipoXX.R  Avance 2 (script autocontenido)
│   └── Proyecto_Final_EquipoXX.R    Entrega final (U1 + U2 + U3)
├── output/
│   ├── figs/, tables/             Salidas del Avance 1 (generadas)
│   ├── avance2/figs, tables/      Salidas del Avance 2 (generadas)
│   └── final/figs, tables/        Salidas de la entrega final (generadas)
└── docs/
    ├── ficha_metadatos.md
    ├── reporte_avance1.docx
    └── Proyecto_Avance2_EquipoXX.docx
```

## 3. Bitácora de trazabilidad

| Elemento | Control aplicado |
|---|---|
| Datos de entrada | `data/raw/ai4i2020.csv` sin modificar; ningún script escribe en `data/raw/`. Fuente: UCI id 601, DOI 10.24432/C5HS5C, CC BY 4.0 |
| Semilla | `set.seed(2026)` en ambos avances; gobierna los submuestreos para Shapiro-Wilk |
| Rutas | Relativas a la raíz del `.Rproj`; sin rutas absolutas |
| Entorno | Versión de R y de cada paquete registrada en `*/99_sessionInfo.txt` en cada ejecución |
| Versiones | Git; etiquetas `v1.0-avance1`, `v2.0-avance2` y `v3.0-final` marcan cada entrega |
| Salidas | No se versionan: son regenerables a partir de datos + código (ver `.gitignore`) |

### Calidad de etiquetas detectada en el Avance 2

De 339 fallas registradas, 9 no tienen modo asignado y 23 tienen más de un modo; además,
18 de las 19 banderas de falla aleatoria (RNF) aparecen con `Machine failure = 0`.
Estos registros se excluyen solo del ANOVA por modo de falla (H3), y la decisión queda
documentada en `output/avance2/tables/00_calidad_etiquetas.csv`.

## 4. Control de versiones

```bash
git log --oneline --decorate     # historial
git checkout v1.0-avance1        # estado exacto entregado en el Avance 1
git checkout v2.0-avance2        # estado exacto entregado en el Avance 2
git checkout v3.0-final          # estado exacto de la entrega final
```
