# ============================================================
# ETAPA 1 - Preparacion de datos (ENTIC Hogares 2024)
# ------------------------------------------------------------
# Archivos a adjuntar (se eligen en ventanas con file.choose()):
#   - Microdatos del DANE: datos_entic2024.csv
#   - Diccionario:         ANEXO_B.xlsx
# Salida: datos_procesados/  (base_personas, base_internet y
#         base_usuarios_ia en .rds y .csv, mas equivalencias.csv)
#         resultados/01_calidad/
# Esta etapa tambien crea las variables derivadas y las variables
# del diseno muestral aproximado, para que las demas etapas solo
# lean las bases.
# ============================================================

# Si falta algun paquete: install.packages(c("readxl", "dplyr"))
library(readxl)
library(dplyr)

# Parametros
IND4 <- c("ia_consultas", "ia_academico_laboral",
          "ia_multimedia", "ia_software")
IND5 <- c(IND4, "razon_uso_ia")
HABILIDADES <- sprintf("habilidad_%02d", 1:13)
COD_SABE <- 1   # habilidades: 1 = lo hace, 2 = pide ayuda, 3 = no lo hace

# Cortes de horas diarias (cuantiles ponderados de usuarias de IA: 4, 6, 10)
HORAS_CORTES <- c(0, 4, 6, 10, Inf)
HORAS_ETIQ   <- c("1-4 h", "5-6 h", "7-10 h", "11+ h")

CARPETA_DATOS <- "datos_procesados"
out <- "resultados/01_calidad"
dir.create(CARPETA_DATOS, showWarnings = FALSE)
dir.create(out, recursive = TRUE, showWarnings = FALSE)


# 1. Carga ---------------------------------------------------

# ---- ARCHIVO 1 DE 2 ------------------------------------------
# >>> SUBIR AQUI: datos_entic2024.csv  (microdatos ENTIC 2024, DANE)
# Al correr esta linea se abre una ventana: busca y elige ese CSV.
cat("Selecciona los microdatos: datos_entic2024.csv\n")
RUTA_MICRODATOS <- file.choose()

# ---- ARCHIVO 2 DE 2 ------------------------------------------
# >>> SUBIR AQUI: ANEXO_B.xlsx  (diccionario de datos, hoja
#     "Diseño base de Datos")
# Se abre otra ventana: busca y elige ese XLSX.
cat("Selecciona el diccionario: ANEXO_B.xlsx\n")
RUTA_DICCIONARIO <- file.choose()

if (tolower(tools::file_ext(RUTA_MICRODATOS)) %in% c("xlsx", "xls")) {
  # todo como texto; con archivos grandes puede tardar varios minutos
  base_original <- as.data.frame(read_excel(RUTA_MICRODATOS, sheet = 1,
                                            col_types = "text"))
} else {
  # separador ; y decimal ,
  base_original <- read.csv2(RUTA_MICRODATOS, header = TRUE,
                             check.names = FALSE, stringsAsFactors = FALSE)
}
cat("Dimensiones de la base original:", dim(base_original), "\n")

diccionario <- read_excel(RUTA_DICCIONARIO,
                          sheet = "Diseño base de Datos", skip = 3)


# 2. Nombres y equivalencias ---------------------------------

names(base_original) <- tolower(trimws(names(base_original)))

dic <- data.frame(
  codigo = tolower(trimws(as.character(
    diccionario$`Nombre de la variable o la columna`))),
  descripcion = as.character(
    diccionario$`Descripción de la variable o la columna`)
)
dic <- dic[!is.na(dic$codigo) & dic$codigo != "na" &
             !is.na(dic$descripcion), ]
dic <- dic[!duplicated(dic$codigo), ]


# 3. Variables del proyecto (nombre nuevo = codigo DANE) -----

variables <- c(
  id_encuesta           = "uid_encuesta",
  id_hogar              = "uuid",
  id_persona            = "uuid_1",
  factor_expansion      = "fex_c",
  departamento          = "p1r1c1",
  municipio             = "p2r1c1",
  area                  = "p3r1c1",
  sexo                  = "iii4r1c1",
  edad                  = "iii7r1c1",
  nivel_educativo       = "iii10r1c1",
  actividad_principal   = "iii14r1c1",
  ingreso_hogar         = "ii4r1c1",
  hogar_pc_escritorio   = "ii7r4c1",
  hogar_portatil        = "ii7r5c1",
  hogar_tableta         = "ii7r6c1",
  hogar_internet        = "ii10r1c1",
  frecuencia_internet   = "iv5r1c1",
  horas_internet        = "iv6r1c1",
  acceso_pc_escritorio  = "iv7r1c1",
  acceso_portatil       = "iv7r2c1",
  acceso_smartphone     = "iv7r3c1",
  acceso_tableta        = "iv7r4c1",
  usa_ia                = "iv10r30c1",
  ia_consultas          = "iv11ar1c1",
  ia_academico_laboral  = "iv11ar2c1",
  ia_multimedia         = "iv11ar3c1",
  ia_software           = "iv11ar4c1",
  razon_uso_ia          = "iv11br1c1",
  razon_no_uso_ia       = "iv11cr1c1"
)
variables <- c(variables,
               setNames(paste0("iv4r", 1:13, "c1"), HABILIDADES))

faltantes_vars <- setdiff(unname(variables), names(base_original))
if (length(faltantes_vars) > 0) {
  stop("Estas variables no existen en la base: ",
       paste(faltantes_vars, collapse = ", "))
}

base_inicial <- base_original[, unname(variables), drop = FALSE]
names(base_inicial) <- names(variables)
cat("Base inicial:", dim(base_inicial), "\n")


# 4. Recodificacion ------------------------------------------

a_numero <- function(x) {
  suppressWarnings(as.numeric(gsub(",", ".", as.character(x))))
}
# Si = 1, No = 2  ->  Si = 1, No = 0; otro codigo = NA
a_binaria <- function(x) {
  x <- a_numero(x)
  ifelse(x == 1, 1L, ifelse(x == 2, 0L, NA_integer_))
}

base_inicial$factor_expansion <- a_numero(base_inicial$factor_expansion)
base_inicial$edad             <- a_numero(base_inicial$edad)
base_inicial$horas_internet   <- a_numero(base_inicial$horas_internet)

vars_binarias <- c("usa_ia", IND4,
                   "hogar_pc_escritorio", "hogar_portatil",
                   "hogar_tableta", "hogar_internet",
                   "acceso_pc_escritorio", "acceso_portatil",
                   "acceso_smartphone", "acceso_tableta")
base_inicial[vars_binarias] <- lapply(base_inicial[vars_binarias],
                                      a_binaria)

vars_numericas <- c("departamento", "municipio", "area", "sexo",
                    "nivel_educativo", "actividad_principal",
                    "ingreso_hogar", "frecuencia_internet",
                    "razon_uso_ia", "razon_no_uso_ia")
base_inicial[vars_numericas] <- lapply(base_inicial[vars_numericas],
                                       a_numero)
base_inicial[HABILIDADES] <- lapply(base_inicial[HABILIDADES], a_numero)


# 5. Variables derivadas -------------------------------------

# Nivel educativo (iii10r1c1): 1-3 hasta primaria, 4 secundaria, 5 media,
# 6-9 tecnico/tecnologico, 10 univ. sin titulo, 11 univ. con titulo,
# 12-17 posgrado
MAPA_EDUC <- c("1" = "1 Hasta primaria", "2" = "1 Hasta primaria",
               "3" = "1 Hasta primaria",
               "4" = "2 Basica secundaria",
               "5" = "3 Media",
               "6" = "4 Tecnico/tecnologico", "7" = "4 Tecnico/tecnologico",
               "8" = "4 Tecnico/tecnologico", "9" = "4 Tecnico/tecnologico",
               "10" = "5 Universitario sin titulo",
               "11" = "6 Universitario con titulo",
               "12" = "7 Posgrado", "13" = "7 Posgrado",
               "14" = "7 Posgrado", "15" = "7 Posgrado",
               "16" = "7 Posgrado", "17" = "7 Posgrado")

# Acceso por dispositivo (iv7r*c1): segun el diccionario solo se pregunta
# a quien usa el dispositivo, asi que el NA se lee como "no lo usa".
nivel_acceso <- function(x) {
  factor(ifelse(is.na(x), "No usa el dispositivo",
                ifelse(x == 1, "Lo usa para internet",
                       "Lo usa, no para internet")),
         levels = c("Lo usa para internet", "Lo usa, no para internet",
                    "No usa el dispositivo"))
}

b <- base_inicial
b$grupo_edad <- cut(b$edad, c(4, 11, 17, 24, 34, 44, 59, Inf),
                    labels = c("5-11", "12-17", "18-24", "25-34",
                               "35-44", "45-59", "60+"))
b$area2  <- factor(ifelse(b$area == 1, "Cabecera",
                          "Centros poblados y rural disperso"))
b$sexo_f <- factor(b$sexo, levels = c(1, 2), labels = c("Hombre", "Mujer"))
b$educ_f <- factor(MAPA_EDUC[as.character(b$nivel_educativo)])

# actividad principal: solo se pregunta a personas de 12 o mas anios
act <- ifelse(is.na(b$actividad_principal), "0",
              as.character(b$actividad_principal))
b$act_f <- factor(act, levels = c(as.character(1:6), "0"),
                  labels = c("Trabajando", "Buscando trabajo",
                             "Estudiando", "Oficios del hogar",
                             "Incapacitado permanente", "Pensionado",
                             "Menor de 12 anios"))
b$ingreso_f <- factor(b$ingreso_hogar, levels = 1:7,
                      labels = c("0-200 mil", "200 mil-1,3 M",
                                 "1,3-2,6 M", "2,6-4 M", "4-8 M",
                                 "8-10 M", "Mas de 10 M"))

b$pc_f             <- factor(b$hogar_pc_escritorio, levels = 0:1,
                             labels = c("No", "Si"))
b$portatil_f       <- factor(b$hogar_portatil, levels = 0:1,
                             labels = c("No", "Si"))
b$tableta_f        <- factor(b$hogar_tableta, levels = 0:1,
                             labels = c("No", "Si"))
b$internet_hogar_f <- factor(b$hogar_internet, levels = 0:1,
                             labels = c("No", "Si"))

b$freq2 <- factor(ifelse(b$frecuencia_internet == 1, "Diaria", "No diaria"),
                  levels = c("Diaria", "No diaria"))

# horas diarias: solo existen para quien usa internet todos los dias
h <- as.character(cut(b$horas_internet, HORAS_CORTES, labels = HORAS_ETIQ))
h[b$frecuencia_internet != 1] <- "No diario"
b$horas_cat <- factor(h, levels = c("No diario", HORAS_ETIQ))

b$acc_pc_f         <- nivel_acceso(b$acceso_pc_escritorio)
b$acc_portatil_f   <- nivel_acceso(b$acceso_portatil)
b$acc_smartphone_f <- nivel_acceso(b$acceso_smartphone)
b$acc_tableta_f    <- nivel_acceso(b$acceso_tableta)

b$hab_n_sabe <- rowSums(b[, HABILIDADES] == COD_SABE)
b$hab_grupo  <- cut(b$hab_n_sabe, c(-1, 4, 8, 12, 13),
                    labels = c("0-4", "5-8", "9-12", "13"))
b$depto_f    <- factor(b$departamento)

# Region (agrupacion del DANE en el boletin de la GEIH por regiones; no es una
# agrupacion de la ENTIC). Codigos DIVIPOLA del departamento (p1r1c1).
REGIONES <- list(
  "Caribe"   = c(8, 13, 20, 23, 70, 47, 44),     # Atlantico, Bolivar, Cesar,
                                                 # Cordoba, Sucre, Magdalena,
                                                 # La Guajira
  "Oriental" = c(54, 68, 15, 25, 50),            # N. de Santander, Santander,
                                                 # Boyaca, Cundinamarca, Meta
  "Central"  = c(17, 66, 63, 73, 41, 18, 5),     # Caldas, Risaralda, Quindio,
                                                 # Tolima, Huila, Caqueta,
                                                 # Antioquia
  "Pacifica" = c(27, 19, 52, 76),                # Choco, Cauca, Narino, Valle
  "Orinoquia, Amazonia e Insular" =
             c(81, 85, 86, 91, 94, 95, 97, 99, 88),  # Arauca, Casanare,
                                                 # Putumayo, Amazonas, Guainia,
                                                 # Guaviare, Vaupes, Vichada,
                                                 # San Andres
  "Bogota D.C." = 11)
mapa_region <- setNames(rep(names(REGIONES), lengths(REGIONES)),
                        unlist(REGIONES))
b$region_f <- factor(unname(mapa_region[as.character(b$departamento)]),
                     levels = names(REGIONES))
# Todos los departamentos deben quedar asignados (33 en total)
if (anyNA(b$region_f[!is.na(b$departamento)]))
  stop("Hay departamentos sin region: ",
       paste(sort(unique(b$departamento[is.na(b$region_f)])), collapse = ", "))
stopifnot(length(mapa_region) == 33)
b$numero_usos <- rowSums(b[, IND4])   # NA para quien no usa IA

# Diseno muestral aproximado (el microdato no trae estrato ni segmento):
#  - capitales (municipio que termina en 001): estrato propio y
#    conglomerado = hogar
#  - resto: estrato = departamento, UPM = municipio
b$capital       <- grepl("001$", as.character(b$municipio))
b$estrato_aprox <- ifelse(b$capital, paste0("cap_", b$municipio),
                          paste0("dep_", b$departamento))
b$psu_aprox     <- ifelse(b$capital, paste0("hog_", b$id_hogar),
                          paste0("mun_", b$municipio))
base_inicial <- b


# 6. Bases de analisis ---------------------------------------

# personas de 5 o mas anios
base_personas <- base_inicial %>% filter(!is.na(edad), edad >= 5)
# usuarias de internet (frecuencia 1 a 4)
base_internet <- base_personas %>% filter(frecuencia_internet %in% 1:4)
# usuarias de IA
base_usuarios_ia <- base_internet %>% filter(usa_ia == 1)

cat("\nRegistros por base:\n")
print(c(original = nrow(base_original), personas = nrow(base_personas),
        internet = nrow(base_internet),
        usuarios_ia = nrow(base_usuarios_ia)))


# 7. Control de calidad --------------------------------------

cat("\n==== CONTROL DE CALIDAD ====\n")

cat("\nusa_ia entre usuarias de internet:\n")
print(table(base_internet$usa_ia, useNA = "ifany"))
for (v in IND4) {
  cat("\n", v, "\n")
  print(table(base_usuarios_ia[[v]], useNA = "ifany"))
}

resumen_na <- data.frame(
  variable = names(base_usuarios_ia),
  n_na     = sapply(base_usuarios_ia, function(x) sum(is.na(x))),
  pct_na   = round(100 * sapply(base_usuarios_ia,
                                function(x) mean(is.na(x))), 2),
  n_unicos = sapply(base_usuarios_ia,
                    function(x) length(unique(na.omit(x)))),
  row.names = NULL
)
cat("\nVariables con faltantes o constantes (base_usuarios_ia):\n")
print(resumen_na[resumen_na$n_na > 0 | resumen_na$n_unicos <= 1, ],
      row.names = FALSE)
write.csv2(resumen_na, file.path(out, "01_faltantes_usuarias_ia.csv"),
           row.names = FALSE)

cat("\nIDs de persona duplicados:",
    sum(duplicated(base_personas$id_persona)), "\n")
cat("Rango de edad (usuarias de IA):",
    range(base_usuarios_ia$edad), "\n")
cat("Usuarias de IA con NA en algun indicador de finalidad:",
    sum(!complete.cases(base_usuarios_ia[, IND5])), "\n")

# NA estructurales (saltos del cuestionario, no falta de respuesta)
cat("\nNA en horas_internet por frecuencia_internet:\n")
print(table(freq = base_usuarios_ia$frecuencia_internet,
            horas_NA = is.na(base_usuarios_ia$horas_internet)))
cat("\nNA en actividad_principal: edad maxima con NA =",
    suppressWarnings(max(base_usuarios_ia$edad[
      is.na(base_usuarios_ia$actividad_principal)])), "\n")
cat("\nNA en acceso_pc_escritorio segun tenencia en el hogar:\n")
print(table(hogar = base_usuarios_ia$hogar_pc_escritorio,
            acceso_NA = is.na(base_usuarios_ia$acceso_pc_escritorio)))
cat("\nNA en acceso_portatil segun tenencia en el hogar:\n")
print(table(hogar = base_usuarios_ia$hogar_portatil,
            acceso_NA = is.na(base_usuarios_ia$acceso_portatil)))
cat("\nNA en acceso_tableta segun tenencia en el hogar:\n")
print(table(hogar = base_usuarios_ia$hogar_tableta,
            acceso_NA = is.na(base_usuarios_ia$acceso_tableta)))

# efecto de diseno por ponderacion (Kish)
w <- base_usuarios_ia$factor_expansion
cat("\nResumen del factor de expansion (usuarias de IA):\n")
print(summary(w))
deff_kish <- length(w) * sum(w^2) / sum(w)^2
cat("Efecto de diseno por ponderacion (Kish):", round(deff_kish, 2),
    "| n efectivo aprox.:", round(length(w) / deff_kish), "\n")


# 8. Guardar -------------------------------------------------

# Region: usuarias de IA por region (para decidir si la region sirve como
# covariable; conviene que cada region tenga bastantes usuarias)
cat("\nUsuarias de IA por region:\n")
print(table(base_usuarios_ia$region_f, useNA = "ifany"))
cat("\nUsuarias de IA por departamento dentro de cada region:\n")
print(table(base_usuarios_ia$region_f, base_usuarios_ia$departamento))

guardar_base <- function(x, nombre) {
  saveRDS(x, file.path(CARPETA_DATOS, paste0(nombre, ".rds")))
  write.csv2(x, file.path(CARPETA_DATOS, paste0(nombre, ".csv")),
             row.names = FALSE, na = "")
}
guardar_base(base_personas,    "base_personas")
guardar_base(base_internet,    "base_internet")
guardar_base(base_usuarios_ia, "base_usuarios_ia")

equivalencias <- data.frame(nombre_nuevo = names(variables),
                            codigo_dane  = unname(variables))
equivalencias$descripcion_dane <-
  dic$descripcion[match(equivalencias$codigo_dane, dic$codigo)]
write.csv2(equivalencias, file.path(CARPETA_DATOS, "equivalencias.csv"),
           row.names = FALSE)

cat("\nBases creadas en:", normalizePath(CARPETA_DATOS), "\n")
