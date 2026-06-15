# =============================================================================
# ANÁLISIS: Acceso a la Beca BAES y Pobreza Multidimensional
# Fuente: Encuesta CASEN 2024

# =============================================================================

library(dplyr)
library(tidyr)
library(haven)
library(ggplot2)
library(pROC)
library(car)   # vif()


# =============================================================================
# 1. CARGA DE DATOS
# =============================================================================

load("casen_2024.RData")


# =============================================================================
# 2. PREPROCESAMIENTO
# =============================================================================

# --- 2.1 Selección de variables ---

columnas_utiles <- c(
  "sexo",             # Sociodemográfica
  "edad",             # Sociodemográfica
  "pco1",             # Parentesco con jefe de hogar
  "pobreza_multi_2015",
  "qaut",             # Quintil autónomo
  "e3",               # Asiste actualmente
  "e6a_asiste",       # Nivel educacional que cursa
  "e12e"              # Recibe beneficio JUNAEB
)

casen_2024_educacion <- casen_2024[, columnas_utiles]

# --- 2.2 Filtro: solo educación superior en pregrado (niveles 12 y 13) ---

casen_2024_ed_sup <- casen_2024_educacion %>%
  filter(as.vector(e6a_asiste) >= 12 & as.vector(e6a_asiste) <= 13,
         e3 == 1)

# --- 2.3 Renombrar variables ---

casen_2024_ed_sup <- casen_2024_ed_sup %>%
  rename(
    sexo               = sexo,
    edad               = edad,
    parentesco_jefe    = pco1,
    pobreza_multi_2015 = pobreza_multi_2015,
    quintil_autonomo   = qaut,
    asiste_actualmente = e3,
    nivel_actual       = e6a_asiste,
    recibe_junaeb      = e12e
  )

# --- 2.4 Variables derivadas ---

casen_2024_ed_sup <- casen_2024_ed_sup %>%
  mutate(
    # Jefatura de hogar: 1 = es jefe, 2 = no es jefe
    es_jefe = ifelse(parentesco_jefe == 1, 1, 2),
    
    # Tramo etario para educación superior
    edad_cat = case_when(
      edad >= 17 & edad <= 24 ~ "1",
      edad >= 25 & edad <= 29 ~ "2",
      edad >= 30              ~ "3",
      TRUE                    ~ NA_character_
    ),
    edad_cat = factor(edad_cat, levels = c("1", "2", "3"),
                      labels = c("17-24", "25-29", "30+"))
  )

# --- 2.5 Revisión de valores faltantes ---

cat("\n=== Valores faltantes por variable ===\n")
for (var in names(casen_2024_ed_sup)) {
  cat(sprintf("  %-22s: %d NAs\n", var, sum(is.na(casen_2024_ed_sup[[var]]))))
}


# =============================================================================
# 3. ANÁLISIS DESCRIPTIVO
# =============================================================================

# --- 3.1 Distribución de la variable dependiente ---

cat("\n=== Distribución de recibe_junaeb ===\n")
print(table(casen_2024_ed_sup$recibe_junaeb, useNA = "ifany"))

# --- 3.2 Tabla cruzada: pobreza multidimensional × JUNAEB (para H1) ---

cat("\n=== [H1] Tabla cruzada: pobreza_multi_2015 × recibe_junaeb ===\n")
print(table(casen_2024_ed_sup$pobreza_multi_2015,
            casen_2024_ed_sup$recibe_junaeb, useNA = "ifany"))

cat("\n=== [H1] Porcentajes por fila ===\n")
print(round(
  prop.table(table(casen_2024_ed_sup$pobreza_multi_2015,
                   casen_2024_ed_sup$recibe_junaeb), margin = 1) * 100, 1
))

# --- 3.3 Tabla cruzada: jefatura × JUNAEB (para H2) ---

cat("\n=== [H2] Tabla cruzada: es_jefe × recibe_junaeb ===\n")
print(table(casen_2024_ed_sup$es_jefe,
            casen_2024_ed_sup$recibe_junaeb, useNA = "ifany"))

cat("\n=== [H2] Porcentajes por fila ===\n")
print(round(
  prop.table(table(casen_2024_ed_sup$es_jefe,
                   casen_2024_ed_sup$recibe_junaeb), margin = 1) * 100, 1
))

# --- 3.4 Tests de chi-cuadrado ---

datos_h1 <- casen_2024_ed_sup %>%
  filter(recibe_junaeb %in% c(1, 2), pobreza_multi_2015 %in% c(0, 1))

cat("\n=== [H1] Chi-cuadrado: pobreza_multi_2015 × recibe_junaeb ===\n")
print(chisq.test(datos_h1$pobreza_multi_2015, datos_h1$recibe_junaeb))

datos_h2 <- casen_2024_ed_sup %>%
  filter(recibe_junaeb %in% c(1, 2), es_jefe %in% c(1, 2))

cat("\n=== [H2] Chi-cuadrado: es_jefe × recibe_junaeb ===\n")
print(chisq.test(datos_h2$es_jefe, datos_h2$recibe_junaeb))


# =============================================================================
# 4. VISUALIZACIONES DESCRIPTIVAS
# =============================================================================

tema_paper <- theme_minimal(base_size = 16) +
  theme(
    legend.position    = "bottom",
    plot.title         = element_text(size = 20, face = "bold"),
    plot.subtitle      = element_text(size = 14),
    axis.title         = element_text(size = 16, face = "bold"),
    axis.text          = element_text(size = 14, color = "black"),
    legend.title       = element_text(size = 14, face = "bold"),
    legend.text        = element_text(size = 14)
  )

colores_junaeb <- c("Con JUNAEB" = "#4A6FA5", "Sin JUNAEB" = "#FEC60D")

# --- Figura 1: JUNAEB por quintil autónomo ---

fig1 <- casen_2024_ed_sup %>%
  filter(recibe_junaeb %in% c(1, 2)) %>%
  drop_na(quintil_autonomo) %>%
  mutate(junaeb = factor(recibe_junaeb, levels = c(1, 2),
                         labels = c("Con JUNAEB", "Sin JUNAEB"))) %>%
  ggplot(aes(x = factor(quintil_autonomo), fill = junaeb)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = colores_junaeb) +
  labs(title = "Proporción de beneficiarios JUNAEB por Quintil",
       x = "Quintil autónomo", y = "Porcentaje", fill = "Estado beca") +
  tema_paper

ggsave("fig1_junaeb_por_quintil.png", plot = fig1, width = 10, height = 7)

# --- Figura 2 [H1]: JUNAEB por pobreza multidimensional ---

fig2 <- casen_2024_ed_sup %>%
  filter(recibe_junaeb %in% c(1, 2)) %>%
  drop_na(pobreza_multi_2015) %>%
  mutate(
    pobreza = factor(pobreza_multi_2015, levels = c(0, 1),
                     labels = c("No pobre", "Pobre")),
    junaeb  = factor(recibe_junaeb, levels = c(1, 2),
                     labels = c("Con JUNAEB", "Sin JUNAEB"))
  ) %>%
  ggplot(aes(x = pobreza, fill = junaeb)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = colores_junaeb) +
  labs(title = "Acceso a JUNAEB según Pobreza Multidimensional",
       x = "Condición de pobreza", y = "Porcentaje", fill = "Estado beca") +
  tema_paper

ggsave("fig2_junaeb_por_pobreza.png", plot = fig2, width = 10, height = 7)

# --- Figura 3 [H2]: JUNAEB por jefatura de hogar y tramo de edad ---

fig3 <- casen_2024_ed_sup %>%
  filter(recibe_junaeb %in% c(1, 2)) %>%
  drop_na(es_jefe, edad_cat) %>%
  mutate(
    jefatura = factor(es_jefe, levels = c(1, 2), labels = c("Sí", "No")),
    junaeb   = factor(recibe_junaeb, levels = c(1, 2),
                      labels = c("Con JUNAEB", "Sin JUNAEB"))
  ) %>%
  ggplot(aes(x = jefatura, fill = junaeb)) +
  geom_bar(position = "fill") +
  facet_wrap(~ edad_cat) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = colores_junaeb) +
  labs(title = "Acceso a JUNAEB según Jefatura de Hogar y Tramo de Edad",
       subtitle = "Análisis descriptivo basado en CASEN 2024",
       x = "¿El estudiante es jefe de hogar?",
       y = "Porcentaje", fill = "Estado beca") +
  tema_paper +
  theme(
    strip.text       = element_text(size = 16, face = "bold", color = "darkblue"),
    strip.background = element_rect(fill = "gray95", color = NA)
  )

ggsave("fig3_junaeb_por_jefatura.png", plot = fig3, width = 10, height = 7)


# =============================================================================
# 5. MODELAMIENTO
# =============================================================================

# --- 5.1 Dataset para modelos ---
# recibe_junaeb: 1 = Sí tiene JUNAEB, 0 = No tiene JUNAEB
table(casen_2024_ed_sup$recibe_junaeb)

casen_modelo <- casen_2024_ed_sup %>%
  filter(recibe_junaeb %in% c(1, 2)) %>%
  mutate(recibe_junaeb = ifelse(recibe_junaeb == 1, 1, 0))

table(casen_modelo$recibe_junaeb)
# ---------------------------------------------------------------------------
# Modelo 1 — H1: pobreza multidimensional como único predictor
# ---------------------------------------------------------------------------

mod1 <- glm(recibe_junaeb ~ as.factor(pobreza_multi_2015),
            data = casen_modelo, family = binomial)

cat("\n=== [H1] Modelo 1: pobreza multidimensional ===\n")
print(summary(mod1))


# ---------------------------------------------------------------------------
# Modelo 2
# ---------------------------------------------------------------------------

mod2 <- glm(recibe_junaeb ~ as.factor(pobreza_multi_2015) + 
              as.factor(quintil_autonomo) + as.factor(sexo) + 
              as.factor(nivel_actual) +as.factor(es_jefe) + as.factor(edad_cat)
            , data = casen_modelo, family = binomial)

print(summary(mod2))


# =============================================================================
# 6. DIAGNÓSTICOS
# =============================================================================

# Función auxiliar para imprimir diagnósticos de un modelo
diagnosticos <- function(mod, nombre) {
  
  cat(sprintf("\n========== Diagnósticos: %s ==========\n", nombre))
  
  # EPV
  eventos   <- sum(mod$y == 1, na.rm = TRUE)
  n_vars    <- length(coef(mod)) - 1
  cat(sprintf("  Eventos (Y=1): %d | Variables: %d | EPV: %.1f\n",
              eventos, n_vars, eventos / n_vars))
  
  # Pseudo-R² de McFadden
  pr2 <- 1 - (mod$deviance / mod$null.deviance)
  cat(sprintf("  Pseudo-R² McFadden: %.4f\n", pr2))
  
  # Odds Ratios
  cat("\n  Odds Ratios (IC 95%):\n")
  print(round(exp(cbind(OR = coef(mod), suppressMessages(confint(mod)))), 3))
  
  # AUC
  roc_obj <- roc(response = mod$y, predictor = mod$fitted.values, quiet = TRUE)
  ci_auc  <- ci.auc(roc_obj)
  cat(sprintf("\n  AUC: %.3f  (IC 95%%: %.3f – %.3f)\n",
              auc(roc_obj), ci_auc[1], ci_auc[3]))
  
  # VIF (solo si tiene más de un predictor)
  if (length(coef(mod)) > 2) {
    cat("\n  VIF:\n")
    print(round(vif(mod), 2))
  }
  
  invisible(roc_obj)
}

roc_m1   <- diagnosticos(mod1,    "Modelo 1")
roc_m2 <- diagnosticos(mod2, "Modelo 2")

# =============================================================================
# 7. FIGURAS DE DIAGNÓSTICO
# =============================================================================

# --- Función auxiliar para guardar curva ROC ---

guardar_roc <- function(roc_obj, archivo, titulo) {
  png(archivo, width = 800, height = 600, res = 120)
  plot(roc_obj,
       main            = titulo,
       col             = "#4A6FA5",
       lwd             = 3,
       legacy.axes     = TRUE,
       print.auc       = TRUE,
       auc.polygon     = TRUE,
       auc.polygon.col = rgb(74/255, 111/255, 165/255, alpha = 0.2))
  dev.off()
}

guardar_roc(roc_m1,  "fig4a_roc_mod1.png", "Curva ROC — Modelo 1")
guardar_roc(roc_m2, "fig4c_roc_mod2.png", "Curva ROC — Modelo 2")

# --- Función auxiliar para guardar gráficos de diagnóstico ---

guardar_diagnostico <- function(mod, archivo, titulo) {
  png(archivo, width = 1000, height = 500, res = 120)
  par(mfrow = c(1, 2))
  
  plot(residuals(mod, type = "deviance"),
       main = paste("Residuos de Devianza\n", titulo),
       ylab = "Residuos", xlab = "Índice de observación",
       col = "darkgray", pch = 16, cex = 0.6)
  abline(h = 0, col = "red", lty = 2)
  
  plot(cooks.distance(mod),
       type = "h",
       main = paste("Distancias de Cook\n", titulo),
       ylab = "Distancia", xlab = "Índice de observación",
       col = "darkred")
  abline(h = 4 / length(mod$y), col = "blue", lty = 2)
  
  dev.off()
  par(mfrow = c(1, 1))
}

guardar_diagnostico(mod1,    "fig5a_diag_mod1.png", "Mod1")
guardar_diagnostico(mod2,    "fig5b_diag_mod2.png", "Mod2")


# =============================================================================
# 8. INFORMACIÓN DE SESIÓN (reproducibilidad)
# =============================================================================

cat("\n=== sessionInfo ===\n")
print(sessionInfo())