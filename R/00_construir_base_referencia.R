# REFERENCIA (no hace falta ejecutarlo): así se creó data/base_capacitacion.rds
# a partir de los microdatos de la ENA del INEI. Requiere la base DuckDB completa.
# =============================================================================
# 01 - Base de productores para el estudio de capacitacion agraria (ENA 2014-2025)
# Lee las tablas crudas de la base DuckDB (solo lectura), une los capitulos por
# productor y guarda una fila por productor con el objetivo (P701) y predictores.
# =============================================================================
suppressPackageStartupMessages({ library(DBI); library(duckdb); library(dplyr) })

args  <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grep("^--file=", args)])
raiz   <- normalizePath(file.path(dirname(script), ".."))
dir.create(file.path(raiz, "data"), showWarnings = FALSE)

fuente <- normalizePath(file.path(raiz, "data", "ena_capacitacion.duckdb"))
con <- dbConnect(duckdb(), dbdir = ":memory:")
dbExecute(con, sprintf("ATTACH '%s' AS src (READ_ONLY)", gsub("\\\\", "/", fuente)))
q <- function(sql) dbGetQuery(con, sql)
x <- function(sql) invisible(dbExecute(con, sql))

# llave normalizada del productor
x(r"(CREATE MACRO nk(v) AS coalesce(ltrim(regexp_replace(trim(CAST(v AS VARCHAR)), '\.0$', ''), '0'), ''))")
ID_H  <- "concat_ws('|', CAST(CAST(ANIO AS INTEGER) AS VARCHAR), nk(CCDD), nk(CCPP), nk(CCDI), nk(CONGLOMERADO), nk(NSELUA), nk(NSEGM), nk(ID_PROD), nk(UA))"
ID_25 <- "concat_ws('|', CAST(CAST(ANIO AS INTEGER) AS VARCHAR), nk(CCDD), nk(CCPP), nk(CCDI), '', '', nk(NSEGM), nk(ID_PROD), nk(UA))"

# un capitulo = filas historicas (2014-2024, incluye 2021) + tabla 2025
capitulo <- function(nombre, cols, filtro_h, tabla25, filtro25 = "TRUE") {
  c <- paste(cols, collapse = ", ")
  x(sprintf("CREATE TABLE %s AS
    SELECT %s AS id, CAST(ANIO AS INTEGER) AS anio, %s FROM src.hist WHERE %s
    UNION ALL BY NAME
    SELECT %s AS id, CAST(ANIO AS INTEGER) AS anio, %s FROM src.%s WHERE %s",
    nombre, ID_H, c, filtro_h, ID_25, c, tabla25, filtro25))
  n <- q(sprintf("SELECT count(*) n, count(DISTINCT id) d FROM %s", nombre))
  message(sprintf("%-10s %9s filas  %9s productores", nombre, format(n$n, big.mark = ","), format(n$d, big.mark = ",")))
}

# poblacion: productores que respondieron el modulo de capacitacion (Cap. 700)
x(sprintf("CREATE TABLE c700 AS
  SELECT %s AS id, CAST(ANIO AS INTEGER) AS anio, CCDD, REGION,
         coalesce(FACTOR, FACTOR_PRODUCTOR) AS factor, P701, P704, P707_1
    FROM src.hist WHERE P701 IS NOT NULL
  UNION ALL BY NAME
  SELECT %s AS id, CAST(ANIO AS INTEGER) AS anio, CCDD, REGION,
         FACTOR_PRODUCTOR AS factor, P701, P704, P707_1
    FROM src.e25_cap700 WHERE P701 IS NOT NULL", ID_H, ID_25))

capitulo("cult", c("P203", "P204_TIPO", "P212", "P214"), "P203 IS NOT NULL", "e25_cap200ab", "P203 IS NOT NULL")
capitulo("insu", c("P236", "P238", "P240"), "P236 IS NOT NULL OR P238 IS NOT NULL OR P240 IS NOT NULL",
         "e25_cap200e", "P236 IS NOT NULL OR P238 IS NOT NULL OR P240 IS NOT NULL")
capitulo("c800", "P801", "P801 IS NOT NULL", "e25_cap800")
capitulo("c900", c("P905", "P907"), "P905 IS NOT NULL OR P907 IS NOT NULL", "e25_cap900",
         "P905 IS NOT NULL OR P907 IS NOT NULL")
capitulo("c1100", c("P1103", "P1104_A", "P1105", "P1106"), "P1102 = 1", "e25_cap1100", "P1102 = 1")

x("CREATE TABLE base AS
WITH k AS (SELECT id, count(*) n_cultivos,
                  max(CASE WHEN P212 BETWEEN 2 AND 7 THEN 1 ELSE 0 END) usa_riego,
                  max(CASE WHEN P214 = 1 THEN 1 ELSE 0 END) semilla_certificada,
                  max(CASE WHEN P204_TIPO IN (2,3) THEN 1 ELSE 0 END) cultivo_permanente
             FROM cult GROUP BY 1),
     i AS (SELECT id, max(CASE WHEN P236=1 THEN 1 WHEN P236 IS NOT NULL THEN 0 END) usa_abono,
                      max(CASE WHEN P238=1 THEN 1 WHEN P238 IS NOT NULL THEN 0 END) usa_fertilizante,
                      max(CASE WHEN P240=1 THEN 1 WHEN P240 IS NOT NULL THEN 0 END) usa_plaguicida
             FROM insu GROUP BY 1),
     a AS (SELECT id, any_value(P801) P801 FROM c800 GROUP BY 1),
     f AS (SELECT id, any_value(P905) P905, any_value(P907) P907 FROM c900 GROUP BY 1),
     p AS (SELECT id, any_value(P1103) P1103, any_value(P1104_A) P1104_A,
                  any_value(P1105) P1105, any_value(P1106) P1106 FROM c1100 GROUP BY 1),
     b AS (SELECT id, any_value(anio) anio, any_value(CCDD) CCDD, any_value(REGION) REGION,
                  any_value(factor) factor, any_value(P701) P701, any_value(P704) P704,
                  any_value(P707_1) P707_1 FROM c700 GROUP BY 1)
SELECT b.id, b.anio, b.factor,
       CASE WHEN b.P701 = 1 THEN 1 ELSE 0 END AS capacitado,
       CASE WHEN b.P704 = 1 THEN 1 WHEN b.P704 IS NOT NULL THEN 0 END AS asistencia_tecnica,
       CASE b.REGION WHEN 1 THEN 'Costa' WHEN 2 THEN 'Sierra' WHEN 3 THEN 'Selva' END AS region,
       lpad(nk(b.CCDD), 2, '0') AS dpto,
       CASE WHEN p.P1103 = 2 THEN 1 WHEN p.P1103 IS NOT NULL THEN 0 END AS mujer,
       p.P1104_A AS edad,
       CASE WHEN p.P1105 <= 10 THEN p.P1105 END AS educacion,
       CASE WHEN p.P1106 IN (1,2,3) THEN 1 WHEN p.P1106 IS NOT NULL THEN 0 END AS lengua_nativa,
       CASE WHEN a.P801 = 1 THEN 1 WHEN a.P801 IS NOT NULL THEN 0 END AS asociatividad,
       CASE WHEN f.P905 = 1 THEN 1 WHEN f.P905 IS NOT NULL THEN 0 END AS seguro_agrario,
       CASE WHEN f.P907 = 1 THEN 1 WHEN f.P907 IS NOT NULL THEN 0 END AS cuenta_ahorro,
       CASE WHEN b.P707_1 = 1 THEN 1 WHEN b.P707_1 IS NOT NULL THEN 0 END AS usa_info_agro,
       coalesce(k.n_cultivos, 0) n_cultivos, coalesce(k.usa_riego, 0) usa_riego,
       coalesce(k.semilla_certificada, 0) semilla_certificada, coalesce(k.cultivo_permanente, 0) cultivo_permanente,
       coalesce(i.usa_abono, 0) usa_abono, coalesce(i.usa_fertilizante, 0) usa_fertilizante,
       coalesce(i.usa_plaguicida, 0) usa_plaguicida
  FROM b LEFT JOIN k USING (id) LEFT JOIN i USING (id) LEFT JOIN a USING (id)
         LEFT JOIN f USING (id) LEFT JOIN p USING (id)")

d <- q("SELECT * FROM base")
message("Base: ", format(nrow(d), big.mark = ","), " productores; ids unicos: ", format(n_distinct(d$id), big.mark = ","))

# cobertura (% con dato) por anio para cada variable
vars <- setdiff(names(d), c("id", "anio"))
cob <- d |> group_by(anio) |> summarise(n = n(), across(all_of(vars), ~ round(100 * mean(!is.na(.x)), 1)))
print(as.data.frame(t(cob)), right = TRUE)
print(d |> group_by(anio) |> summarise(n = n(), pct_capacitado = round(100 * weighted.mean(capacitado, factor, na.rm = TRUE), 1)))

saveRDS(d, file.path(raiz, "data", "base_capacitacion.rds"))
saveRDS(cob, file.path(raiz, "data", "cobertura.rds"))
dbDisconnect(con, shutdown = TRUE)
