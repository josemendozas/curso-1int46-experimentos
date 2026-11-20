# =============================================================
# Curso 1INT46 - Bloque III - Semana 5
# VERSION DOCENTE (SIN BLANCOS)
# Audit / correspondence experiment simulado - Lima, Peru
#
# Diseno: correspondence study al estilo Bertrand-Mullainathan
# (2004), inspirado en Galarza y Yamada (2014, World Development,
# 58, 83-94), quienes enviaron 4,820 CVs ficticios a 1,205 avisos
# reales en Lima y hallaron que candidatos con senal white reciben
# 15.9% de callbacks vs 8.8% de candidatos con senal indigena
# (brecha de 7.1 pp, whites reciben 70-120% mas callbacks).
#
# En esta simulacion:
#   - 200 avisos, 2 CVs por aviso (400 aplicaciones).
#   - Aleatorizamos DENTRO del aviso cual CV lleva senal white
#     y cual lleva senal indigena. Los CVs son equivalentes en
#     calidad; solo cambia la senal identitaria (apellido + foto).
#   - Outcome: callback (0/1) del reclutador.
#   - Parametros calibrados aproximadamente al paper: p_indigena
#     de base ~12%, efecto de la senal white en log-odds ~0.7
#     (equivale a la brecha 7 pp del paper con esa base).
#
# Nota: el paper original usa 4 CVs por aviso con diseno factorial
# 2x2 raza x atractivo. Simplificamos a 2 CVs por aviso para hacer
# el ejercicio didactico manejable en clase.
# =============================================================


# ---- 0. Paquetes y semilla ------------------------------------

pkgs <- c("dplyr", "tidyr", "tibble", "ggplot2", "broom", "knitr",
          "sandwich", "lmtest", "readxl", "writexl")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(dplyr)
library(tidyr)
library(tibble)
library(ggplot2)
library(broom)
library(knitr)
library(sandwich)   # vcovCL para SE clusterizado
library(lmtest)     # coeftest para reportar con nuevo vcov
library(readxl)     # leer .xlsx
library(writexl)    # escribir .xlsx

set.seed(1946)

# Ruta donde guardaremos y leeremos el Excel. Se guarda en el mismo
# folder que este script, sin importar desde donde se ejecute.
if (requireNamespace("rstudioapi", quietly = TRUE) &&
    rstudioapi::isAvailable()) {
  # En RStudio: usa la ruta del archivo activo
  script_dir <- dirname(rstudioapi::getActiveDocumentContext()$path)
} else if (!is.null(sys.frames()[[1]]$ofile)) {
  # Con Rscript: usa la ruta del script
  script_dir <- dirname(normalizePath(sys.frames()[[1]]$ofile))
} else {
  # Fallback: directorio de trabajo actual
  script_dir <- getwd()
}
setwd(script_dir)
ARCHIVO_EXCEL <- file.path(script_dir, "datos_audit_simulados.xlsx")
cat(sprintf("Directorio de trabajo: %s\n", script_dir))


# ---- 1. Parametros del diseno ---------------------------------

n_avisos       <- 200
alpha_baseline <- -2.0      # baseline en log-odds; equivale a ~12% de callback
tau            <- 0.6       # efecto de la senal white (log-odds); calibrado a ~7 pp
beta_cv        <- 0.5       # efecto marginal de calidad del CV
sigma_aviso    <- 0.5       # SD del efecto aleatorio por aviso

n_apps <- 2 * n_avisos


# ---- 2. Simular avisos y sectores -----------------------------

# 3 categorias de puesto siguiendo Galarza-Yamada: profesional,
# tecnico, unskilled. Las probabilidades reflejan la mezcla
# aproximada que ellos reportan de vacantes en Aptitus.

sectores <- c("Profesional", "Tecnico", "Unskilled")
prob_sec <- c(0.35, 0.30, 0.35)

avisos <- tibble(
  id_aviso     = 1:n_avisos,
  sector       = sample(sectores, n_avisos, replace = TRUE, prob = prob_sec),
  efecto_aviso = rnorm(n_avisos, mean = 0, sd = sigma_aviso)
)

table(avisos$sector)


# ---- 3. Duplicar avisos y aleatorizar dentro del aviso --------

# Cada aviso recibe 2 CVs equivalentes en calidad. Dentro del
# aviso, aleatorizamos cual lleva senal white (1) y cual lleva
# senal indigena (0). La aleatorizacion within-aviso garantiza
# balance perfecto en covariables del aviso (sector, dificultad).

apps <- avisos %>%
  slice(rep(1:n(), each = 2)) %>%
  mutate(id_app = 1:n_apps) %>%
  group_by(id_aviso) %>%
  mutate(
    candidato_white = sample(c(0, 1))
  ) %>%
  ungroup()

# Verificacion: cada aviso tiene exactamente un 0 y un 1
apps %>%
  group_by(id_aviso) %>%
  summarise(suma = sum(candidato_white), .groups = "drop") %>%
  count(suma) %>%
  kable()


# ---- 4. Calidad de CV como covariable auxiliar ----------------

# La calidad del CV se genera independiente del tratamiento
# (todos los CVs son equivalentes en promedio; el ruido normal
# captura variacion residual). Balance verificable por diseno.

apps <- apps %>%
  mutate(
    cv_calidad = rnorm(n(), 0, 1)
  )

apps %>%
  group_by(candidato_white) %>%
  summarise(
    media_cv = mean(cv_calidad),
    sd_cv    = sd(cv_calidad),
    .groups = "drop"
  ) %>%
  kable(digits = 3)


# ---- 5. Simular callback binario ------------------------------

# Modelo generador (link logit):
#   P(callback) = plogis(alpha + tau * white + beta_cv * cv_calidad
#                        + beta_sector[sector] + eta_aviso)

# Efectos de sector en log-odds. Galarza-Yamada reportan callback
# global 12.34%, con unskilled 17%, profesional 11.5%, tecnico 8.8%.
# Estos beta_sector aproximan esa jerarquia.
beta_sector <- c(
  "Profesional" = -0.10,
  "Tecnico"     = -0.35,
  "Unskilled"   =  0.35
)

apps <- apps %>%
  mutate(
    lp = alpha_baseline + tau * candidato_white +
         beta_cv * cv_calidad + beta_sector[sector] + efecto_aviso,
    callback = rbinom(n(), 1, plogis(lp))
  )

cat(sprintf("\nTasa de callback global: %.3f\n", mean(apps$callback)))


# ---- 5b. Exportar la base simulada a Excel ---------------------

# Guardamos la base simulada en un .xlsx para que los alumnos
# puedan abrirla en Excel/LibreOffice y ver la estructura antes
# del analisis. En un correspondence real, este seria el archivo
# que llegaria del proveedor de datos.

# Nos quedamos solo con las columnas relevantes para el analisis
apps_export <- apps %>%
  select(id_aviso, id_app, sector, candidato_white,
         cv_calidad, callback) %>%
  arrange(id_aviso, id_app)

writexl::write_xlsx(apps_export, path = ARCHIVO_EXCEL)
cat("\n=========================================================\n")
cat(sprintf("Base exportada a:\n  %s\n", normalizePath(ARCHIVO_EXCEL)))
cat("=========================================================\n")
cat("Abrilo en Excel/LibreOffice para revisar la estructura.\n")
cat(sprintf("Columnas: %s\n", paste(names(apps_export), collapse = ", ")))
cat(sprintf("Filas: %d (200 avisos x 2 CVs = 400 aplicaciones)\n", nrow(apps_export)))


# ---- 5c. Cargar la base desde Excel ----------------------------

# En un flujo real de trabajo, aca abririamos el archivo que nos
# mando el proveedor. Lo hacemos ahora para simular ese paso.
# A partir de aqui, todo el analisis usa 'apps_leido' (del Excel).

apps_leido <- readxl::read_excel(ARCHIVO_EXCEL)

cat(sprintf("\nBase leida desde Excel: %d filas, %d columnas\n",
            nrow(apps_leido), ncol(apps_leido)))
print(head(apps_leido, 6))

# Usamos 'apps_leido' de aqui en adelante para el analisis.
# Sobrescribimos 'apps' para mantener el resto del codigo intacto.
apps <- apps_leido


# ---- 6. Analisis descriptivo por celda ------------------------

tabla_cb <- apps %>%
  group_by(sector, candidato_white) %>%
  summarise(
    n         = n(),
    tasa_cb   = mean(callback),
    sd_cb     = sd(callback),
    .groups = "drop"
  )
kable(tabla_cb, digits = 3)

# Diferencia por sector (white - indigena)
gap_sector <- tabla_cb %>%
  select(sector, candidato_white, tasa_cb) %>%
  pivot_wider(names_from = candidato_white, values_from = tasa_cb,
              names_prefix = "grupo_") %>%
  mutate(
    gap = grupo_1 - grupo_0
  )
kable(gap_sector, digits = 3)


# ---- 7. Regresion probit con SE clusterizado por aviso --------

# Galarza-Yamada usan MPL (linear probability model) en su paper.
# Aqui usamos probit por robustez cuando la tasa base es baja
# (~12%). El aviso es la unidad de clustering: dos aplicaciones
# al mismo aviso comparten el efecto_aviso.

modelo_probit <- glm(
  callback ~ candidato_white + cv_calidad + sector,
  family = binomial(link = "probit"),
  data   = apps
)

vcov_cluster <- vcovCL(modelo_probit, cluster = ~ id_aviso, type = "HC1")
ct           <- coeftest(modelo_probit, vcov. = vcov_cluster)

resultado_probit <- tidy(ct, conf.int = TRUE)
kable(resultado_probit, digits = 3)


# ---- 8. Heterogeneidad por sector -----------------------------

# Interaccion candidato_white x sector. Galarza-Yamada reportan
# que la discriminacion es mayor en profesionales que en unskilled
# (aunque la brecha absoluta de 8.8 pp es similar entre profesional
# y unskilled en su Tabla 1).

modelo_het <- glm(
  callback ~ candidato_white * sector + cv_calidad,
  family = binomial(link = "probit"),
  data   = apps
)

vcov_het <- vcovCL(modelo_het, cluster = ~ id_aviso, type = "HC1")
ct_het   <- coeftest(modelo_het, vcov. = vcov_het)

tidy(ct_het, conf.int = TRUE) %>%
  filter(grepl("candidato_white", term)) %>%
  kable(digits = 3)


# ---- 9. Test de permutacion dentro del aviso ------------------

# Robustez no parametrica. Bajo la hipotesis nula de "sin
# discriminacion", el rol de candidato_white es intercambiable
# dentro de cada aviso.

B <- 1000

obs <- mean(apps$callback[apps$candidato_white == 1]) -
       mean(apps$callback[apps$candidato_white == 0])
cat(sprintf("\nDiferencia observada de tasa de callback: %.4f\n", obs))

perm_diffs <- numeric(B)
for (b in 1:B) {
  perm <- apps %>%
    group_by(id_aviso) %>%
    mutate(white_perm = sample(candidato_white)) %>%
    ungroup()
  perm_diffs[b] <- mean(perm$callback[perm$white_perm == 1]) -
                   mean(perm$callback[perm$white_perm == 0])
}

p_perm <- mean(abs(perm_diffs) >= abs(obs))
cat(sprintf("p-valor de permutacion (dos colas): %.4f\n", p_perm))


# ---- 10. Forest plot de efecto por sector ---------------------

efectos_sector <- apps %>%
  group_by(sector, candidato_white) %>%
  summarise(
    n_apps = n(),
    tasa   = mean(callback),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = candidato_white, values_from = c(n_apps, tasa),
              names_sep = "_") %>%
  mutate(
    diff  = tasa_1 - tasa_0,
    se    = sqrt(tasa_1 * (1 - tasa_1) / n_apps_1 +
                 tasa_0 * (1 - tasa_0) / n_apps_0),
    conf.low  = diff - 1.96 * se,
    conf.high = diff + 1.96 * se
  ) %>%
  arrange(desc(diff))

kable(efectos_sector, digits = 3)

grafico <- ggplot(efectos_sector, aes(x = diff, y = reorder(sector, diff))) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
  geom_errorbarh(
    aes(xmin = conf.low, xmax = conf.high),
    height = 0.2, color = "#1E4266"
  ) +
  geom_point(size = 3.5, color = "#1E4266") +
  labs(
    title    = "Efecto de la senal white por categoria de puesto",
    subtitle = "IC 95 % binomial (no clusterizado)",
    x        = "Diferencia en tasa de callback",
    y        = NULL
  ) +
  theme_minimal()

print(grafico)


# ---- 11. Cierre -----------------------------------------------

cat("\nScript docente completado.\n")
cat("Los alumnos rellenan la version en blancos (ejercicio-audit.R).\n")
cat("Comparar el ATE observado con el reportado por Galarza-Yamada:\n")
cat("  - Ellos: brecha 7.1 pp (whites 15.9% vs indigenas 8.8%).\n")
cat("  - Aqui: brecha entre 5 y 12 pp segun la realizacion aleatoria.\n")
cat("  - Con set.seed(1946) la brecha simulada es cercana a 12 pp,\n")
cat("    algo mas alta que el paper porque el efecto aleatorio\n")
cat("    por aviso (sigma_aviso=0.5) amplifica la varianza dentro\n")
cat("    de muestra. Cambiar set.seed muestra el rango de variacion.\n")
