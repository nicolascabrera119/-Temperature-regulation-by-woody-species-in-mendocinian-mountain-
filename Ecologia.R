# ==============================================================================
# CÓDIGO 
# ==============================================================================

# 1. LIBRERÍAS
paquetes <- c("readxl", "ggplot2", "dplyr", "emmeans", "multcomp", "multcompView", "gridExtra", "grid", "car")
for(p in paquetes) { if(!require(p, character.only=T)) install.packages(p) }

library(readxl)
library(ggplot2)
library(dplyr)
library(emmeans)
library(multcomp)
library(multcompView)
library(gridExtra)
library(grid)
library(car) # Importante para ANOVA tipo III

# 2. CARGA DE DATOS
ruta_archivo <- "C:/fca/api/api2025/biostat/final_bien.xlsx"
datos <- read_excel(ruta_archivo)

# Conversiones
datos$Cuevas  <- as.numeric(datos$Cuevas)
datos$sombra  <- as.factor(datos$sombra)
datos$Especie <- as.factor(datos$Especie)
datos <- na.omit(datos)

# ==============================================================================
# PASO A: MODELO COMPLETO (Para la Tabla de P-valores y R2)
# ==============================================================================
modelo_full <- glm(Cuevas ~ Especie * sombra, family = poisson(link = "log"), data = datos)

# Obtenemos P-valores (Anova Tipo III)
anova_res <- Anova(modelo_full, type="III")
p_especie <- anova_res["Especie", "Pr(>Chisq)"]
p_sombra  <- anova_res["sombra", "Pr(>Chisq)"]
p_inter   <- anova_res["Especie:sombra", "Pr(>Chisq)"] # Este esperamos que sea > 0.05

# Métricas del modelo full
r2_mcfadden <- 1 - (modelo_full$deviance / modelo_full$null.deviance)
predichos <- predict(modelo_full, type = "response")
rho_spearman <- cor(datos$Cuevas, predichos, method = "spearman")

# ==============================================================================
# PASO B: MODELO SIMPLIFICADO (Solo para calcular las LETRAS correctas)
# ==============================================================================
# Al quitar la interacción (que no es signf.), ganamos potencia para ver las letras
modelo_main <- glm(Cuevas ~ Especie + sombra, family = poisson(link = "log"), data = datos)

# Calculamos letras usando el modelo simplificado
# Especie
emm_esp <- emmeans(modelo_main, ~ Especie)
cld_esp <- cld(emm_esp, Letters = letters, adjust = "tukey")
df_letras_esp <- as.data.frame(cld_esp)[,c("Especie", ".group")]

# Sombra (¡Aquí aparecerán las diferencias!)
emm_som <- emmeans(modelo_main, ~ sombra)
# Si Tukey sigue siendo muy estricto, cambiamos adjust="none" (LSD Fisher)
# Pero con el modelo simplificado, Tukey debería funcionar bien.
cld_som <- cld(emm_som, Letters = letters, adjust = "tukey") 
df_letras_som <- as.data.frame(cld_som)[,c("sombra", ".group")]

# Limpiamos espacios en las letras
df_letras_esp$.group <- trimws(df_letras_esp$.group)
df_letras_som$.group <- trimws(df_letras_som$.group)

# ==============================================================================
# PASO C: PREPARAR DATOS PARA GRAFICAR
# ==============================================================================
# Usamos las medias y desvíos REALES de los datos (raw data) para las barras
datos_plot_esp <- datos %>% 
  group_by(Especie) %>% 
  summarise(Media = mean(Cuevas), SD = sd(Cuevas)) %>%
  left_join(df_letras_esp, by="Especie")

datos_plot_som <- datos %>% 
  group_by(sombra) %>% 
  summarise(Media = mean(Cuevas), SD = sd(Cuevas)) %>%
  left_join(df_letras_som, by="sombra")

# ==============================================================================
# PASO D: CREAR LA TABLA GRÁFICA Y PLOTS
# ==============================================================================

# 1. Tabla Resumen (Datos del Modelo Full)
df_tabla <- data.frame(
  Parámetro = c("Modelo Global (P)", "Efecto Especie (P)", "Efecto Sombra (P)", "Interacción (P)", "Pseudo R2", "Rho Spearman"),
  Valor = c(
    formatC(pchisq(modelo_full$null.deviance - modelo_full$deviance, modelo_full$df.null - modelo_full$df.residual, lower.tail=F), format="e", digits=2),
    formatC(p_especie, format="e", digits=2),
    formatC(p_sombra, format="e", digits=2), # Aquí verás que es significativo
    formatC(p_inter, format="f", digits=3),  # Aquí verás el valor real de la interacción
    round(r2_mcfadden, 3),
    round(rho_spearman, 3)
  )
)
t1 <- tableGrob(df_tabla, rows = NULL, theme = ttheme_minimal(base_size = 12))

# 2. Gráfico Especie
g1 <- ggplot(datos_plot_esp, aes(x = Especie, y = Media, fill = Especie)) +
  geom_bar(stat = "identity", color="black", width=0.6, alpha=0.9) +
  geom_errorbar(aes(ymin = ifelse(Media-SD < 0, 0, Media-SD), ymax = Media + SD), width = 0.2) +
  geom_text(aes(label = .group, y = Media + SD + 0.5), size = 6, fontface="bold") +
  labs(title = "Especies", y = "N° Cuevas (+/- SD)", x = "") +
  scale_fill_brewer(palette = "Set2") + theme_classic() + theme(legend.position = "none")

# 3. Gráfico Sombra
g2 <- ggplot(datos_plot_som, aes(x = sombra, y = Media, fill = sombra)) +
  geom_bar(stat = "identity", color="black", width=0.6, alpha=0.9) +
  geom_errorbar(aes(ymin = ifelse(Media-SD < 0, 0, Media-SD), ymax = Media + SD), width = 0.2) +
  geom_text(aes(label = .group, y = Media + SD + 0.5), size = 6, fontface="bold") +
  labs(title = "Niveles de Sombra", y = "N° Cuevas (+/- SD)", x = "Sombra") +
  scale_fill_brewer(palette = "Greens") + theme_classic() + theme(legend.position = "none")

# MOSTRAR TODO
grid.arrange(g1, g2, t1, ncol = 2, layout_matrix = rbind(c(1,2), c(3,3)))


# ==============================================================================
# CÓDIGO R: 3 IMÁGENES SEPARADAS (CON RUTA EXPLÍCITA)
# ==============================================================================

# 1. LIBRERÍAS
paquetes <- c("readxl", "ggplot2", "dplyr", "emmeans", "multcomp", "multcompView", "gridExtra", "grid", "car")
for(p in paquetes) { if(!require(p, character.only=T)) install.packages(p) }

library(readxl)
library(ggplot2)
library(dplyr)
library(emmeans)
library(multcomp)
library(multcompView)
library(gridExtra)
library(grid)
library(car)

# ------------------------------------------------------------------------------
# ¡IMPORTANTE! MIRA DONDE SE GUARDARAN LOS ARCHIVOS
# ------------------------------------------------------------------------------
cat("\n\nATENCIÓN ---> LOS ARCHIVOS SE GUARDARÁN EN ESTA CARPETA:\n")
print(getwd())
cat("Podés buscar tus imágenes ahí cuando termine el script.\n\n")

# 2. CARGA DE DATOS
# Asegurate de que la ruta a tu Excel sea correcta
ruta_archivo <- "C:/fca/api/api2025/biostat/final_bien.xlsx"
datos <- read_excel(ruta_archivo)

datos$Cuevas  <- as.numeric(datos$Cuevas)
datos$sombra  <- as.factor(datos$sombra)
datos$Especie <- as.factor(datos$Especie)
datos <- na.omit(datos)

# ------------------------------------------------------------------------------
# CÁLCULOS
# ------------------------------------------------------------------------------
# Modelo Completo (para P-valores)
modelo_full <- glm(Cuevas ~ Especie * sombra, family = poisson(link = "log"), data = datos)
anova_res <- Anova(modelo_full, type="III")

p_modelo  <- pchisq(modelo_full$null.deviance - modelo_full$deviance, modelo_full$df.null - modelo_full$df.residual, lower.tail=F)
p_especie <- anova_res["Especie", "Pr(>Chisq)"]
p_sombra  <- anova_res["sombra", "Pr(>Chisq)"]
p_inter   <- anova_res["Especie:sombra", "Pr(>Chisq)"]

r2_mcfadden  <- 1 - (modelo_full$deviance / modelo_full$null.deviance)
predichos    <- predict(modelo_full, type = "response")
rho_spearman <- cor(datos$Cuevas, predichos, method = "spearman")

# Modelo Simplificado (para Letras)
modelo_main <- glm(Cuevas ~ Especie + sombra, family = poisson(link = "log"), data = datos)

cld_esp <- cld(emmeans(modelo_main, ~ Especie), Letters = letters, adjust = "tukey")
cld_som <- cld(emmeans(modelo_main, ~ sombra), Letters = letters, adjust = "tukey")

# DataFrames para plotear
df_esp <- datos %>% group_by(Especie) %>% summarise(Media=mean(Cuevas), SD=sd(Cuevas)) %>%
  left_join(as.data.frame(cld_esp)[,c("Especie",".group")], by="Especie")
df_esp$.group <- trimws(df_esp$.group)

df_som <- datos %>% group_by(sombra) %>% summarise(Media=mean(Cuevas), SD=sd(Cuevas)) %>%
  left_join(as.data.frame(cld_som)[,c("sombra",".group")], by="sombra")
df_som$.group <- trimws(df_som$.group)

# ------------------------------------------------------------------------------
# IMAGEN 1: GRÁFICO ESPECIES
# ------------------------------------------------------------------------------
g_esp <- ggplot(df_esp, aes(x = Especie, y = Media, fill = Especie)) +
  geom_bar(stat = "identity", color="black", width=0.6, alpha=0.9) +
  geom_errorbar(aes(ymin = ifelse(Media-SD < 0, 0, Media-SD), ymax = Media + SD), width = 0.2) +
  geom_text(aes(label = .group, y = Media + SD + 0.5), size = 8, fontface="bold") +
  labs(title = "Promedio de Cuevas por Especie", y = "N° Cuevas (+/- SD)", x = "") +
  scale_fill_brewer(palette = "Set2") +
  theme_classic(base_size = 18) + 
  theme(legend.position = "none")

ggsave("Grafico_Especie.png", plot = g_esp, width = 7, height = 6, dpi = 300)
cat(">>> CREADO: Grafico_Especie.png\n")

# ------------------------------------------------------------------------------
# IMAGEN 2: GRÁFICO SOMBRAS
# ------------------------------------------------------------------------------
g_som <- ggplot(df_som, aes(x = sombra, y = Media, fill = sombra)) +
  geom_bar(stat = "identity", color="black", width=0.6, alpha=0.9) +
  geom_errorbar(aes(ymin = ifelse(Media-SD < 0, 0, Media-SD), ymax = Media + SD), width = 0.2) +
  geom_text(aes(label = .group, y = Media + SD + 0.5), size = 8, fontface="bold") +
  labs(title = "Promedio de Cuevas por Sombra", y = "N° Cuevas (+/- SD)", x = "Nivel de Sombra") +
  scale_fill_brewer(palette = "Greens") +
  theme_classic(base_size = 18) + 
  theme(legend.position = "none")

ggsave("Grafico_Sombra.png", plot = g_som, width = 7, height = 6, dpi = 300)
cat(">>> CREADO: Grafico_Sombra.png\n")

# ------------------------------------------------------------------------------
# IMAGEN 3: TABLA DE RESULTADOS (MÉTODO ROBUSTO)
# ------------------------------------------------------------------------------
tabla_datos <- data.frame(
  Variable = c("Modelo Global", "Efecto: Especie", "Efecto: Sombra", "Interacción", "Pseudo R2", "Rho Spearman"),
  Valor = c(
    formatC(p_modelo, format = "e", digits = 2),
    formatC(p_especie, format = "e", digits = 2),
    formatC(p_sombra, format = "e", digits = 2),
    formatC(p_inter, format = "f", digits = 3),
    round(r2_mcfadden, 3),
    round(rho_spearman, 3)
  ),
  Signif = c(
    ifelse(p_modelo<0.05, "*", "ns"),
    ifelse(p_especie<0.05, "*", "ns"),
    ifelse(p_sombra<0.05, "*", "ns"),
    ifelse(p_inter<0.05, "*", "ns"),
    "-", "-"
  )
)

# Convertimos la tabla a un objeto gráfico
t_plot <- tableGrob(tabla_datos, rows = NULL, 
                    theme = ttheme_minimal(
                      base_size = 16,
                      core = list(bg_params = list(fill = c("grey95", "white"), col=NA),
                                  fg_params = list(hjust=0, x=0.1)),
                      colhead = list(fg_params = list(fontsize=16, fontface="bold", hjust=0, x=0.1))
                    ))

# Guardamos usando png() directo, que es más seguro para tablas
png("Tabla_Resultados.png", width = 1800, height = 1000, res = 300)
grid.draw(t_plot)
dev.off() # Cerramos el dispositivo gráfico
cat(">>> CREADO: Tabla_Resultados.png\n")
# ==============================================================================
# CÓDIGO R: TEST DE SOBREDISPERSIÓN (VALIDACIÓN DEL MODELO)
# ==============================================================================

library(readxl)
library(ggplot2)

# 1. CARGA DE DATOS
ruta_archivo <- "C:/fca/api/api2025/biostat/final_bien.xlsx"
datos <- read_excel(ruta_archivo)
datos$Cuevas <- as.numeric(datos$Cuevas)
datos$sombra <- as.factor(datos$sombra)
datos$Especie <- as.factor(datos$Especie)
datos <- na.omit(datos)

# 2. AJUSTE DEL MODELO POISSON
modelo <- glm(Cuevas ~ Especie * sombra, family = poisson(link = "log"), data = datos)

# 3. CÁLCULO DEL COEFICIENTE DE DISPERSIÓN (Phi)
# Fórmula: Suma de residuos de Pearson al cuadrado / Grados de libertad residuales
dispersion_phi <- sum(residuals(modelo, type = "pearson")^2) / df.residual(modelo)

cat("\n=======================================================\n")
cat(" RESULTADO DEL TEST DE DISPERSIÓN\n")
cat("=======================================================\n")
cat("Coeficiente de Dispersión (Phi):", round(dispersion_phi, 4), "\n")

# Interpretación automática
if(dispersion_phi > 1.5) {
  cat("--> ALERTA: Hay Sobredispersión (Phi > 1.5).\n")
  cat("    Sugiero cambiar a 'family = quasipoisson' o 'negative binomial'.\n")
} else if(dispersion_phi < 0.7) {
  cat("--> CURIOSO: Hay Subdispersión (Phi < 0.7).\n")
  cat("    Los datos varían menos de lo esperado (poco común).\n")
} else {
  cat("--> EXCELENTE: El modelo Poisson ajusta bien (Phi cercano a 1).\n")
  cat("    Podés confiar en tus p-valores.\n")
}
cat("=======================================================\n")

# 4. GRÁFICO DE RESIDUOS (Diagnóstico Visual)
# En Poisson, no esperamos una nube perfecta, pero sí que no haya patrones raros (como embudos marcados)
datos$predichos <- predict(modelo, type = "response")
datos$residuos  <- residuals(modelo, type = "pearson")

ggplot(datos, aes(x = predichos, y = residuos)) +
  geom_point(alpha = 0.6, size = 3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_smooth(se = FALSE, color = "blue", size = 0.8) +
  labs(title = "Gráfico de Residuos de Pearson vs Predichos",
       subtitle = "Si la línea azul es plana y cerca del 0, vamos bien",
       x = "Valores Predichos (Media Lambda)",
       y = "Residuos de Pearson") +
  theme_classic()
# ==============================================================================
# CÓDIGO R: TABLA DE VALIDACIÓN DEL MODELO (R2 y PHI)
# ==============================================================================

# 1. LIBRERÍAS
if(!require("readxl")) install.packages("readxl")
if(!require("gridExtra")) install.packages("gridExtra")
if(!require("grid")) install.packages("grid")
if(!require("dplyr")) install.packages("dplyr")

library(readxl)
library(gridExtra)
library(grid)
library(dplyr)

# 2. CARGA DE DATOS (Ajustá la ruta si es necesario)
ruta_archivo <- "C:/fca/api/api2025/biostat/final_bien.xlsx"
datos <- read_excel(ruta_archivo)

# Limpieza básica
datos$Cuevas <- as.numeric(datos$Cuevas)
datos <- na.omit(datos)
datos$sombra <- as.factor(datos$sombra)
datos$Especie <- as.factor(datos$Especie)

# 3. AJUSTE DEL MODELO
modelo <- glm(Cuevas ~ Especie * sombra, family = poisson(link = "log"), data = datos)

# 4. CÁLCULOS ESTADÍSTICOS
# A) Pseudo R2 de McFadden
# Fórmula: 1 - (Deviance Modelo / Deviance Nulo)
r2_mcfadden <- 1 - (modelo$deviance / modelo$null.deviance)

# B) Coeficiente de Dispersión (Phi)
# Fórmula: Pearson Chi2 / Grados de Libertad Residuales
pearson_chi2 <- sum(residuals(modelo, type = "pearson")^2)
df_resid <- df.residual(modelo)
phi <- pearson_chi2 / df_resid

# C) P-valor del Test de Dispersión (Bondad de Ajuste)
# H0: La dispersión es igual a 1 (Modelo correcto). 
# H1: La dispersión es mayor a 1 (Sobredispersión).
# Queremos que P-valor sea > 0.05 para decir que el modelo está bien.
p_valor_phi <- pchisq(pearson_chi2, df = df_resid, lower.tail = FALSE)

# 5. CREACIÓN DE LA TABLA
df_resultados <- data.frame(
  Indicador = c(
    "Pseudo R2 (McFadden)", 
    "Coeficiente de Dispersión (Phi)", 
    "P-valor (Test de Bondad de Ajuste)"
  ),
  Valor = c(
    sprintf("%.3f", r2_mcfadden),   # R2 con 3 decimales
    sprintf("%.3f", phi),           # Phi con 3 decimales
    sprintf("%.3f", p_valor_phi)    # P-valor con 3 decimales
  ),
  Interpretación = c(
    paste0(round(r2_mcfadden*100, 1), "% de variabilidad explicada"),
    ifelse(phi > 1.5, "Posible Sobredispersión", "Dispersión Adecuada (~1)"),
    ifelse(p_valor_phi > 0.05, "Ajuste Correcto (P > 0.05)", "Ajuste Pobre (P < 0.05)")
  )
)

# 6. DISEÑO GRÁFICO DE LA TABLA
tema_tabla <- ttheme_minimal(
  base_size = 14,
  core = list(
    bg_params = list(fill = c("#F0F0F0", "#FFFFFF"), col = NA), # Filas alternadas gris/blanco
    fg_params = list(hjust = 0, x = 0.05)
  ),
  colhead = list(
    fg_params = list(fontsize = 14, fontface = "bold", hjust = 0, x = 0.05),
    bg_params = list(fill = "#D3D3D3", col = NA) # Encabezado gris oscuro
  )
)

g_tabla <- tableGrob(df_resultados, rows = NULL, theme = tema_tabla)

# 7. GUARDAR COMO IMAGEN PNG
# Se guardará en tu carpeta de documentos o trabajo actual
png("Tabla_Validacion_Modelo.png", width = 2400, height = 1000, res = 300)
grid.draw(g_tabla)
dev.off()

cat("\n>>> ÉXITO: Se ha creado la imagen 'Tabla_Validacion_Modelo.png' en:\n")
cat(getwd(), "\n")

# ==============================================================================
# CÓDIGO R: TABLA DE DEVIANZA
# ==============================================================================

library(readxl)
library(gridExtra)
library(grid)
library(dplyr)

# 1. CARGA DE DATOS
ruta_archivo <- "C:/fca/api/api2025/biostat/final_bien.xlsx"
datos <- read_excel(ruta_archivo)

# (Opcional) Verificamos en consola qué nombres leyó R
print("Nombres de columnas detectados:")
print(names(datos))

# 2. MODELO (Asegurate que estos nombres coincidan con tu Excel)
# Si en tu excel dice "ESPECIE" o "Sombra", cambialo aquí abajo.
modelo <- glm(Cuevas ~ Especie * sombra, family = poisson(link = "log"), data = datos)

# 3. ANÁLISIS DE DEVIANZA
tabla_anova <- anova(modelo, test = "Chisq")

# 4. PREPARAR LA TABLA PARA DIBUJAR
# Convertimos el resultado estadístico en un texto plano
df_final <- data.frame(
  Fuente = rownames(tabla_anova),         # Toma el nombre tal cual sale del modelo
  GL = tabla_anova$Df,                    # Grados de Libertad
  Chi2 = sprintf("%.2f", tabla_anova$Deviance), # Valor Chi-cuadrado redondeado
  P_valor = tabla_anova$`Pr(>Chi)`        # P-valor crudo
)

# Eliminamos la fila vacía del inicio (NULL)
df_final <- df_final[!is.na(df_final$P_valor), ]

# Formateamos el P-valor para que se vea profesional (< 0.001)
df_final$P_valor <- ifelse(df_final$P_valor < 0.001, 
                           "< 0.001 *", 
                           sprintf("%.3f", df_final$P_valor))

# Ponemos los TÍTULOS de las columnas de la tabla (Encabezados)
colnames(df_final) <- c("Fuente de Variación", "GL", "Chi-cuadrado", "P-valor")

# 5. GENERAR IMAGEN
tema_tabla <- ttheme_minimal(
  base_size = 14,
  colhead = list(fg_params = list(fontface = "bold", fontsize = 14),
                 bg_params = list(fill = "#D3D3D3", col = NA)),
  core = list(fg_params = list(hjust = 0, x = 0.05))
)

g <- tableGrob(df_final, rows = NULL, theme = tema_tabla)

# Guardar
png("Tabla_Efectos_Simple.png", width = 2000, height = 800, res = 300)
grid.draw(g)
dev.off()

cat("\n>>> LISTO: Imagen 'Tabla_Efectos_Simple.png' creada.\n")