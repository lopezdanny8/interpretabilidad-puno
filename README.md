# Interpretabilidad de modelos: ¿quién recibe capacitación agraria en Puno?

Ejemplo del tema **Interpretabilidad de modelos**, curso Ciencia de Datos 2026-II (FINESI – UNA Puno).
Autor: Danny Christian Lopez Pajsi (230406).

## Pregunta
¿Qué características distinguen a los productores agropecuarios de Puno que reciben capacitación, y cómo actúa cada una?

## Datos
- **Fuente:** Encuesta Nacional Agropecuaria (ENA) del INEI, años 2014–2019 y 2022–2025.
- `data/base_capacitacion.rds`: una fila por productor de todo el Perú (335 653), ya construida desde los microdatos. Cómo se construyó: `R/00_construir_base_referencia.R` (solo referencia, necesita la base DuckDB completa).
- `data/puno.csv`: se crea con `R/01_datos.R`; 16 427 productores de Puno con datos completos.
- Variable respuesta: `capacitado` (pregunta P701). Se excluye 2021 porque ese año no se preguntó lengua materna, seguro ni cuenta de ahorro.

## Cómo reproducirlo
1. Instala R (4.3 o más) y [Positron](https://positron.posit.co/).
2. En R: `install.packages(c("ranger", "rpart", "ggplot2"))`
3. En Positron: **File → Open Folder** y elige esta carpeta (la carpeta debe ser el directorio de trabajo).
4. Ejecuta los scripts en orden o todo junto: `source("R/ejecutar_todo.R")` (unos 4 minutos).

Los gráficos quedan en `figuras/` y las tablas en `resultados/`.

## Scripts y diapositivas
| Script | Qué hace | Diapositivas |
|---|---|---|
| `01_datos.R` | Filtra Puno, limpia y guarda `puno.csv` | 6 |
| `02_exploracion.R` | % ponderado de capacitados por año | 2–4 |
| `03_modelos.R` | Logística, árbol, bosque; sustituto global | 7–9 |
| `04_importancia.R` | Impureza con ruido, permutación, Rashomon | 10–13 |
| `05_efectos.R` | PDP, ICE, estadístico H, ALE | 14–20 |
| `06_locales.R` | SHAP, LIME, contrafactual | 21–26 |

## Resultados principales
- El % ponderado de capacitados cae de 15,1 % (2014) a 4,4 % (2025).
- AUC en prueba: logística 0,752, árbol 0,619, bosque 0,755.
- El árbol sustituto imita al bosque con fidelidad 0,726; su primera regla es la asociatividad.
- La importancia por **impureza** pone una variable de puro ruido en primer lugar; la de **permutación** señala asociatividad, año y cultivo permanente.
- Las curvas ICE muestran que la caída en el tiempo es mucho mayor en los productores asociados.
- SHAP explica un caso: de 0,116 (base) a 0,803; la asociatividad aporta +0,32.

## Alcance
Son **asociaciones**, no causas. Que el modelo asocie la asociatividad con la capacitación no prueba que asociarse haga que un productor reciba capacitación. Los hallazgos son hipótesis para estudiar con un diseño adecuado.
