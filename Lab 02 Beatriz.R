# Laboratorio 2: Crecimiento en vivero bajo tratamientos 
#                nutricionales e imputación de datos faltantes
# 
# Estudiante: Beatriz García Valenciano
# Fecha: 2026-04-20
# Curso: Bioestadística con R

# 1. CARGAR PAQUETES ----

library(tidyverse)  
library(readxl)     
library(janitor)    
library(naniar)     
library(mice)        
library(writexl)      
library(performance) 


# 2. IMPORTAR DATOS ----

# Verificar nombres de hojas disponibles
hojas <- excel_sheets("Lab02/datos_vivero.xlsx")
print(hojas)

# Leer la hoja "Data" (datos reales)
datos_vivero <- read_excel("Lab02/datos_vivero.xlsx", sheet = "Data")

# Exploración inicial
glimpse(datos_vivero)
names(datos_vivero)
dim(datos_vivero)


# 3. LIMPIEZA DE NOMBRES Y TEXTO ----

datos <- datos_vivero %>%
  clean_names() %>%
  mutate(across(where(is.character), str_trim))

print(names(datos))


# 4. ESTRUCTURA DEL DISEÑO EXPERIMENTAL ----

# Verificar columnas disponibles
print("Columnas disponibles:")
print(names(datos))

# Convertir fecha de Excel 
datos <- datos %>%
  mutate(
    fecha_medicion = as.Date(fecha_medicion, origin = "1899-12-30"),
    
    # Estandarizar tratamiento: minúsculas y quitar espacios
    tratamiento = str_to_lower(str_trim(tratamiento)),
    
    # Asegurar que semana sea numérica
    semana = as.numeric(semana),
    
    # Asegurar que variables numéricas sean numéricas
    altura_cm = as.numeric(altura_cm),
    diametro_base_mm = as.numeric(diametro_base_mm)
  )


# 5. ESTANDARIZAR TRATAMIENTOS ----

# Corregir inconsistencias
datos <- datos %>%
  mutate(tratamiento = case_when(
    str_detect(tratamiento, "control|ctrl|testigo") ~ "control",
    str_detect(tratamiento, "^n$|nitrogeno[^_]") ~ "nitrogeno",
    str_detect(tratamiento, "potasio|npk|n\\+p|n\\+k|n potasio|nitrogeno_potasio") ~ "nitrogeno-potasio",
    TRUE ~ tratamiento
  )) %>%
  mutate(tratamiento = factor(tratamiento, 
                              levels = c("control", "nitrogeno", "nitrogeno-potasio")))
View(datos)

# Verificación
count(datos, tratamiento, sort = TRUE) %>% print()


# 6. CONTROL DE CALIDAD ----

# 6.1 Revisar valores imposibles
datos %>% filter(altura_cm < 0 | altura_cm > 200) %>% print()

datos %>% filter(diametro_base_mm <= 0 | diametro_base_mm > 50) %>% print()

# 6.2 Reemplazar valores imposibles por NA
datos <- datos %>%
  mutate(
    altura_cm = if_else(altura_cm < 0 | altura_cm > 200, NA_real_, altura_cm),
    diametro_base_mm = if_else(diametro_base_mm <= 0 | diametro_base_mm > 50, 
                               NA_real_, diametro_base_mm)
  )

# 6.3 Revisar duplicados
duplicados <- datos %>%
  count(tratamiento, planta, semana) %>%
  filter(n > 1)

print(duplicados)
View(datos)

# 6.4 Resumen de valores faltantes antes de imputar
datos %>%
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  print()


# 7. VISUALIZACIÓN DE DATOS FALTANTES ----
# Figura 1: Mapa general de missing
fig_na_mapa <- vis_miss(datos)
print(fig_na_mapa)

# Figura 2: Cantidad de NA por variable
fig_na_var <- gg_miss_var(datos)
print(fig_na_var)

# Figura 3: Distribución de NA por semana y tratamiento
fig_na_semana <- datos %>%
  group_by(tratamiento, semana) %>%
  summarise(
    n_total = n(),
    na_altura = sum(is.na(altura_cm)),
    na_diametro = sum(is.na(diametro_base_mm)),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = starts_with("na_"), 
               names_to = "variable", 
               values_to = "n_na") %>%
  mutate(variable = recode(variable, 
                           "na_altura" = "Altura (cm)",
                           "na_diametro" = "Diámetro (mm)")) %>%
  ggplot(aes(x = semana, y = n_na, fill = variable)) +
  geom_col(position = "dodge") +
  facet_wrap(~ tratamiento, ncol = 3) +
  scale_x_continuous(breaks = 1:10) +
  theme_minimal() +
  labs(
    title = "Distribución de valores faltantes por semana y tratamiento",
    subtitle = "Antes de la imputación",
    x = "Semana",
    y = "Número de valores faltantes",
    fill = "Variable"
  )

print(fig_na_semana)

# Figura 4: Proporción de NA por semana
fig_na_prop <- datos %>%
  ggplot(aes(x = semana, fill = is.na(altura_cm))) +
  geom_bar(position = "fill") +
  facet_wrap(~ tratamiento) +
  scale_x_continuous(breaks = 1:10) +
  scale_fill_manual(values = c("FALSE" = "#2E8B57", "TRUE" = "#CD5C5C"),
                    labels = c("FALSE" = "Dato presente", "TRUE" = "Dato faltante")) +
  theme_minimal() +
  labs(
    title = "Proporción de datos faltantes en Altura por semana",
    x = "Semana",
    y = "Proporción",
    fill = "Estado"
  )

print(fig_na_prop)


# 8. CUADRO RESUMEN ANTES DE IMPUTAR ----

resumen_antes <- datos %>%
  group_by(tratamiento, semana) %>%
  summarise(
    n = n(),
    n_obs_altura = sum(!is.na(altura_cm)),
    n_obs_diametro = sum(!is.na(diametro_base_mm)),
    
    altura_media = mean(altura_cm, na.rm = TRUE),
    altura_sd = sd(altura_cm, na.rm = TRUE),
    altura_se = altura_sd / sqrt(n_obs_altura),
    
    diametro_media = mean(diametro_base_mm, na.rm = TRUE),
    diametro_sd = sd(diametro_base_mm, na.rm = TRUE),
    diametro_se = diametro_sd / sqrt(n_obs_diametro),
    
    .groups = "drop"
  )

print(head(resumen_antes, 15))


# 9. GRÁFICOS DE TRAYECTORIA ANTES DE IMPUTAR ----

# Altura
fig_altura_antes <- ggplot(resumen_antes, 
                           aes(x = semana, y = altura_media, color = tratamiento)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = altura_media - altura_se,
                    ymax = altura_media + altura_se),
                width = 0.2, alpha = 0.7) +
  scale_color_manual(values = c("control" = "#CD5C5C",
                                "nitrogeno" = "#4682B4", 
                                "nitrogeno-potasio" = "#2E8B57")) +
  scale_x_continuous(breaks = 1:10) +
  theme_minimal() +
  labs(
    title = "Trayectoria promedio de altura por tratamiento",
    subtitle = "Antes de la imputación (barras = error estándar)",
    x = "Semana",
    y = "Altura (cm)",
    color = "Tratamiento"
  )

print(fig_altura_antes)

# Diámetro
fig_diametro_antes <- ggplot(resumen_antes, 
                             aes(x = semana, y = diametro_media, color = tratamiento)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = diametro_media - diametro_se,
                    ymax = diametro_media + diametro_se),
                width = 0.2, alpha = 0.7) +
  scale_color_manual(values = c("control" = "#CD5C5C",
                                "nitrogeno" = "#4682B4", 
                                "nitrogeno-potasio" = "#2E8B57")) +
  scale_x_continuous(breaks = 1:10) +
  theme_minimal() +
  labs(
    title = "Trayectoria promedio de diámetro basal por tratamiento",
    subtitle = "Antes de la imputación (barras = error estándar)",
    x = "Semana",
    y = "Diámetro basal (mm)",
    color = "Tratamiento"
  )

print(fig_diametro_antes)


# 10. IMPUTACIÓN DE DATOS FALTANTES ----

# 10.1 Preparar variables para imputación

vars_imputar <- datos %>%
  select(altura_cm, diametro_base_mm, semana, tratamiento, planta, bloque) %>%
  mutate(
    # Convertir factores/categóricas a numéricas para mice
    tratamiento_num = as.numeric(tratamiento),
    planta_num = as.numeric(as.factor(planta)),
    bloque_num = as.numeric(as.factor(bloque))
  ) %>%
  # Seleccionar solo las variables numéricas que mice puede usar
  select(altura_cm, diametro_base_mm, semana, tratamiento_num, planta_num, bloque_num)

# Verificar estructura
cat("Variables para imputación:\n")
glimpse(vars_imputar)

# 10.2 Matriz de predictores
pred <- make.predictorMatrix(vars_imputar)
diag(pred) <- 0  # No auto-predicción

cat("\nMatriz de predictores:\n")
print(pred)

# 10.3 Ejecutar imputación PMM
set.seed(123)
imp <- mice(
  vars_imputar,
  m = 5,
  method = "pmm",
  predictorMatrix = pred,
  maxit = 10,
  seed = 123,
  printFlag = TRUE
)

# 10.4 Diagnósticos de convergencia
plot(imp)
densityplot(imp)
stripplot(imp, pch = 20, cex = 0.8)

# 10.5 Extraer base imputada
datos_pmm <- complete(imp, 1)

# 10.6 Reintegrar al data frame original
datos_imputados <- datos %>%
  select(-altura_cm, -diametro_base_mm) %>%
  bind_cols(
    datos_pmm %>% select(altura_cm, diametro_base_mm)
  ) %>%
  select(especie, tratamiento, planta, bloque, semana, fecha_medicion,
         altura_cm, diametro_base_mm)

# Verificar NA después de imputación
cat("\nNA después de imputación:\n")
datos_imputados %>%
  summarise(
    na_altura = sum(is.na(altura_cm)),
    na_diametro = sum(is.na(diametro_base_mm))
  ) %>%
  print()


# 11. COMPARACIÓN ANTES Y DESPUÉS ----

# 11.1 Cuadro 1: Número de NA
na_antes <- c(
  altura_cm = sum(is.na(datos$altura_cm)),
  diametro_base_mm = sum(is.na(datos$diametro_base_mm))
)
na_despues <- c(
  altura_cm = sum(is.na(datos_imputados$altura_cm)),
  diametro_base_mm = sum(is.na(datos_imputados$diametro_base_mm))
)

comparacion_na <- data.frame(
  variable = c("Altura (cm)", "Diámetro basal (mm)"),
  NA_antes = na_antes,
  NA_despues = na_despues,
  Diferencia = na_antes - na_despues
)

print(comparacion_na)

# 11.2 Cuadro 2: Promedios globales
comparacion_prom_global <- data.frame(
  variable = c("Altura (cm)", "Diámetro basal (mm)"),
  media_antes = c(
    mean(datos$altura_cm, na.rm = TRUE),
    mean(datos$diametro_base_mm, na.rm = TRUE)
  ),
  media_despues = c(
    mean(datos_imputados$altura_cm),
    mean(datos_imputados$diametro_base_mm)
  ),
  diferencia = c(
    mean(datos_imputados$altura_cm) - mean(datos$altura_cm, na.rm = TRUE),
    mean(datos_imputados$diametro_base_mm) - mean(datos$diametro_base_mm, na.rm = TRUE)
  )
)

print(comparacion_prom_global)


# 11.3 Cuadro 3: Promedios por tratamiento
comparacion_prom_trat <- bind_rows(
  datos %>%
    group_by(tratamiento) %>%
    summarise(
      altura = mean(altura_cm, na.rm = TRUE),
      diametro = mean(diametro_base_mm, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(momento = "Antes"),
  
  datos_imputados %>%
    group_by(tratamiento) %>%
    summarise(
      altura = mean(altura_cm),
      diametro = mean(diametro_base_mm),
      .groups = "drop"
    ) %>%
    mutate(momento = "Después")
) %>%
  pivot_longer(cols = c(altura, diametro), 
               names_to = "variable", 
               values_to = "media") %>%
  pivot_wider(names_from = momento, values_from = media) %>%
  mutate(diferencia = Después - Antes)

print(comparacion_prom_trat)

# 11.4 Figura comparativa de distribuciones
fig_comparacion_dist <- bind_rows(
  datos %>% 
    select(altura_cm, diametro_base_mm) %>%
    mutate(tipo = "Original (con NA)"),
  datos_imputados %>% 
    select(altura_cm, diametro_base_mm) %>%
    mutate(tipo = "Imputado (PMM)")
) %>%
  pivot_longer(cols = c(altura_cm, diametro_base_mm),
               names_to = "variable",
               values_to = "valor") %>%
  mutate(variable = recode(variable,
                           "altura_cm" = "Altura (cm)",
                           "diametro_base_mm" = "Diámetro basal (mm)")) %>%
  ggplot(aes(x = valor, fill = tipo)) +
  geom_density(alpha = 0.5) +
  facet_wrap(~ variable, scales = "free", ncol = 2) +
  theme_minimal() +
  labs(
    title = "Comparación de distribuciones: Original vs Imputado",
    subtitle = "Método: Emparejamiento por medias predictivas (m=5, maxit=10)",
    x = "Valor",
    y = "Densidad",
    fill = "Base de datos"
  )

print(fig_comparacion_dist)

# 11.5 Comparación de trayectorias
resumen_despues <- datos_imputados %>%
  group_by(tratamiento, semana) %>%
  summarise(
    n = n(),
    altura_media = mean(altura_cm),
    altura_sd = sd(altura_cm),
    altura_se = altura_sd / sqrt(n),
    diametro_media = mean(diametro_base_mm),
    diametro_sd = sd(diametro_base_mm),
    diametro_se = diametro_sd / sqrt(n),
    .groups = "drop"
  )

fig_comparacion_tray <- ggplot() +
  geom_line(data = resumen_antes, 
            aes(x = semana, y = altura_media, color = tratamiento),
            linetype = "dashed", alpha = 0.7) +
  geom_line(data = resumen_despues, 
            aes(x = semana, y = altura_media, color = tratamiento),
            linetype = "solid", linewidth = 1) +
  geom_point(data = resumen_despues, 
             aes(x = semana, y = altura_media, color = tratamiento),
             size = 2) +
  scale_color_manual(values = c("control" = "#CD5C5C",
                                "nitrogeno" = "#4682B4", 
                                "nitrogeno-potasio" = "#2E8B57")) +
  scale_x_discrete() +   # ← CORRECCIÓN AQUÍ
  theme_minimal() +
  labs(
    title = "Comparación de trayectorias de altura",
    subtitle = "Línea discontinua = Antes (con NA) | Línea continua = Después (imputado)",
    x = "Semana",
    y = "Altura media (cm)",
    color = "Tratamiento"
  )

print(fig_comparacion_tray)



# 12. CUADRO RESUMEN FINAL ----

resumen_final <- datos_imputados %>%
  group_by(tratamiento, semana) %>%
  summarise(
    n = n(),
    altura_media = mean(altura_cm),
    altura_sd = sd(altura_cm),
    altura_se = altura_sd / sqrt(n),
    diametro_media = mean(diametro_base_mm),
    diametro_sd = sd(diametro_base_mm),
    diametro_se = diametro_sd / sqrt(n),
    .groups = "drop"
  )

print(resumen_final)


# 13. GRÁFICOS FINALES DE TRAYECTORIA ----


# Altura con bandas de desviación estándar
fig_altura_final <- ggplot(resumen_final, 
                           aes(x = semana, y = altura_media, color = tratamiento)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_ribbon(aes(ymin = altura_media - altura_sd,
                  ymax = altura_media + altura_sd,
                  fill = tratamiento),
              alpha = 0.2, color = NA) +
  scale_color_manual(values = c("control" = "#CD5C5C",
                                "nitrogeno" = "#4682B4", 
                                "nitrogeno-potasio" = "#2E8B57")) +
  scale_fill_manual(values = c("control" = "#CD5C5C",
                               "nitrogeno" = "#4682B4", 
                               "nitrogeno-potasio" = "#2E8B57")) +
  scale_x_continuous(breaks = 1:10) +
  theme_minimal() +
  labs(
    title = "Trayectoria promedio de altura por tratamiento nutricional",
    subtitle = "Bandas = ±1 desviación estándar | Datos imputados con PMM",
    x = "Semana",
    y = "Altura media (cm)",
    color = "Tratamiento",
    fill = "Tratamiento"
  )

print(fig_altura_final)

# Diámetro basal
fig_diametro_final <- ggplot(resumen_final, 
                             aes(x = semana, y = diametro_media, color = tratamiento)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_ribbon(aes(ymin = diametro_media - diametro_sd,
                  ymax = diametro_media + diametro_sd,
                  fill = tratamiento),
              alpha = 0.2, color = NA) +
  scale_color_manual(values = c("control" = "#CD5C5C",
                                "nitrogeno" = "#4682B4", 
                                "nitrogeno-potasio" = "#2E8B57")) +
  scale_fill_manual(values = c("control" = "#CD5C5C",
                               "nitrogeno" = "#4682B4", 
                               "nitrogeno-potasio" = "#2E8B57")) +
  scale_x_continuous(breaks = 1:10) +
  theme_minimal() +
  labs(
    title = "Trayectoria promedio de diámetro basal por tratamiento nutricional",
    subtitle = "Bandas = ±1 desviación estándar | Datos imputados con PMM",
    x = "Semana",
    y = "Diámetro basal media (mm)",
    color = "Tratamiento",
    fill = "Tratamiento"
  )

print(fig_diametro_final)


# 14. ANÁLISIS ESTADÍSTICO ----

datos_imputados <- datos_imputados %>%
  mutate(
    tratamiento = factor(tratamiento, 
                         levels = c("control", "nitrogeno", "nitrogeno-potasio")),
    semana = factor(semana)
  )

# 14.1 ANOVA de una vía
datos_sem10 <- datos_imputados %>% 
  filter(as.numeric(as.character(semana)) == 10)

aov_altura_1v <- aov(altura_cm ~ tratamiento, data = datos_sem10)
aov_diametro_1v <- aov(diametro_base_mm ~ tratamiento, data = datos_sem10)

cat("\n--- ANOVA Altura (Semana 10) ---\n")
print(summary(aov_altura_1v))

cat("\n--- ANOVA Diámetro (Semana 10) ---\n")
print(summary(aov_diametro_1v))

cat("\n--- Tukey HSD Altura ---\n")
print(TukeyHSD(aov_altura_1v))

# 14.2 ANOVA de medidas repetidas
datos_imputados_num <- datos_imputados %>%
  mutate(semana_num = as.numeric(as.character(semana)))

aov_altura_2v <- aov(altura_cm ~ tratamiento * semana_num + 
                       Error(planta/semana_num), 
                     data = datos_imputados_num)

cat("\n--- ANOVA dos vías Altura (tratamiento × semana) ---\n")
print(summary(aov_altura_2v))

# 14.3 Correlación
cor_test <- cor.test(datos_imputados$altura_cm, 
                     datos_imputados$diametro_base_mm, 
                     method = "pearson")
cat("\n--- Correlación Altura vs Diámetro ---\n")
print(cor_test)

# 14.4 Regresión
modelo_lm <- lm(diametro_base_mm ~ altura_cm, data = datos_imputados)
cat("\n--- Regresión lineal ---\n")
print(summary(modelo_lm))

check_model(modelo_lm)

fig_regresion <- ggplot(datos_imputados, 
                        aes(x = altura_cm, y = diametro_base_mm)) +
  geom_point(aes(color = tratamiento), alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "black") +
  scale_color_manual(values = c("control" = "#CD5C5C",
                                "nitrogeno" = "#4682B4", 
                                "nitrogeno-potasio" = "#2E8B57")) +
  theme_minimal() +
  labs(
    title = "Relación entre altura y diámetro basal",
    subtitle = paste("r =", round(cor_test$estimate, 3), 
                     ", p =", format(cor_test$p.value, digits = 3)),
    x = "Altura (cm)",
    y = "Diámetro basal (mm)",
    color = "Tratamiento"
  )

print(fig_regresion)


# 15. INTERPRETACIÓN - INCREMENTOS ----

incrementos <- datos_imputados_num %>%
  group_by(tratamiento, planta) %>%
  summarise(
    altura_inicial = first(altura_cm[semana_num == min(semana_num)]),
    altura_final = first(altura_cm[semana_num == max(semana_num)]),
    diametro_inicial = first(diametro_base_mm[semana_num == min(semana_num)]),
    diametro_final = first(diametro_base_mm[semana_num == max(semana_num)]),
    .groups = "drop"
  ) %>%
  mutate(
    incremento_altura = altura_final - altura_inicial,
    incremento_diametro = diametro_final - diametro_inicial
  )

resumen_incrementos <- incrementos %>%
  group_by(tratamiento) %>%
  summarise(
    n = n(),
    inc_altura_media = mean(incremento_altura),
    inc_altura_se = sd(incremento_altura) / sqrt(n),
    inc_diametro_media = mean(incremento_diametro),
    inc_diametro_se = sd(incremento_diametro) / sqrt(n),
    .groups = "drop"
  )

print(resumen_incrementos)

# Gráfico de incrementos en altura
fig_incrementos_altura <- ggplot(resumen_incrementos, 
                                 aes(x = tratamiento, y = inc_altura_media, fill = tratamiento)) +
  geom_col() +
  geom_errorbar(aes(ymin = inc_altura_media - inc_altura_se,
                    ymax = inc_altura_media + inc_altura_se),
                width = 0.2) +
  scale_fill_manual(values = c("control" = "#CD5C5C",
                               "nitrogeno" = "#4682B4", 
                               "nitrogeno-potasio" = "#2E8B57")) +
  theme_minimal() +
  labs(
    title = "Incremento total en altura por tratamiento",
    subtitle = "Semana 10 - Semana 1 | Barras = error estándar",
    x = "Tratamiento",
    y = "Incremento en altura (cm)"
  )

print(fig_incrementos_altura)

# Gráfico de incrementos en diámetro
fig_incrementos_diametro <- ggplot(resumen_incrementos, 
                                   aes(x = tratamiento, y = inc_diametro_media, fill = tratamiento)) +
  geom_col() +
  geom_errorbar(aes(ymin = inc_diametro_media - inc_diametro_se,
                    ymax = inc_diametro_media + inc_diametro_se),
                width = 0.2) +
  scale_fill_manual(values = c("control" = "#CD5C5C",
                               "nitrogeno" = "#4682B4", 
                               "nitrogeno-potasio" = "#2E8B57")) +
  theme_minimal() +
  labs(
    title = "Incremento total en diámetro basal por tratamiento",
    subtitle = "Semana 10 - Semana 1 | Barras = error estándar",
    x = "Tratamiento",
    y = "Incremento en diámetro (mm)"
  )

print(fig_incrementos_diametro)

# 16. EXPORTACIÓN DE RESULTADOS ----
resultados_excel <- list(
  datos_imputados = datos_imputados,
  resumen_final = resumen_final,
  resumen_antes = resumen_antes,
  comparacion_na = comparacion_na,
  comparacion_prom_global = comparacion_prom_global,
  comparacion_prom_trat = comparacion_prom_trat,
  incrementos = incrementos,
  resumen_incrementos = resumen_incrementos
)

write_xlsx(resultados_excel, "Lab02_resultados_completos.xlsx")
write_csv(resumen_final, "Lab02_resumen_trayectorias.csv")
write_csv(comparacion_na, "Lab02_comparacion_na.csv")
write_csv(resumen_incrementos, "Lab02_incrementos.csv")


# FIN ----
