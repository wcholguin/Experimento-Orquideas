##ANÁLISIS DEL EXPERIMENTO DE GERMINACIÓN DE ORQUÍDEAS ======###
### 1. Cargar librerías necesarias
library(readxl)
library(dplyr)
library(car)
library(emmeans)
library(agricolae)
library(ggplot2)


### 2. Importar datos
Orquideas<-read_excel("Datos_Orquideas.xlsx", sheet = "Hoja1")
View(Orquideas)

# 2.1.Eliminar columnas contaminacion y observaciones
Orquideas <- Orquideas %>% select(-contaminacion, -observaciones)


#2.2 Eliminar filas 91 a 100 (si existen)
nrow(Orquideas)
Orquideas <- Orquideas[-(91:99), ]
View(Orquideas)


### 3. Exploración inicial

##Analisis DescrIptivo
summary(Orquideas)
str(Orquideas)

### 4. Convertir variables a factores
Orquideas$Tipo_Siembra<-as.factor(Orquideas$Tipo_Siembra)
Orquideas$Medio<-as.factor(Orquideas$Medio)
Orquideas$Capsula<-as.factor(Orquideas$Capsula)
str(Orquideas)
#Orquideas$contaminacion <- factor(Orquideas$contaminacion, levels = c(0,1), labels = c("No", "Sí"))

###5. Verificar el balance del diseño 

replications(tasa_germinacion~Medio*Capsula, data=Orquideas)

# 5.1.Tabla de contingencia completa (Verificación)
table(Orquideas$Medio, Orquideas$Capsula, useNA = "ifany")


# 6. Crear la variable transformada tasa_germinacion
## La tasa de germinación está en proporción (0-1). Se aplica arcoseno de la raíz cuadrada.
#Para evitar heterocedasticidad y asimetría para datos prcentuales (propociones)
Orquideas$transf_arcoseno <- asin(sqrt(Orquideas$tasa_germinacion))

###7. ANOVA###
##7.1 ANOVA con Interacción

modelo_Orqfull<-lm(transf_arcoseno~Medio * Capsula, data=Orquideas)

##7.2. Tabla ANOVA 
modelo_anovafull<-Anova(modelo_Orqfull,type=3)
modelo_anovafull

##Resumen del modelo - Tamaño de efecto e indicadores básicos adicionales
summary(modelo_Orqfull)


###8. Verificación de Supuestos

##8.1. Normalidad 

shapiro.test(modelo_Orqfull$residuals)
shapiro.test_ok<-shapiro.test(modelo_Orqfull$residuals)

if (shapiro.test_ok$p.value > 0.05) {
  cat("No se rechaza la hipótesis de normalidad (p =", shapiro.test_ok$p.value, ")\n")
} else {
  cat("Se rechaza la hipótesis de normalidad (p =", shapiro.test_ok$p.value, ")\n")
}
qqnorm(modelo_Orqfull$residuals)

ggplot(modelo_Orqfull, aes(x = modelo_Orqfull$residuals)) +
  geom_histogram(fill = "olivedrab4", color = "salmon4", binwidth = 0.01) +
  labs(title = "Histograma de residuos", x = "Residuos", y = "Frecuencia")


#############FUERA DE CLASE#############
# Gráficos de normalidad
#par(mfrow = c(1, 2))
qqnorm(residuals(modelo_Orqfull), main = "Q-Q plot de residuos")
qqline(residuals(modelo_Orqfull), col = "red")
hist(residuals(modelo_Orqfull), main = "Histograma de residuos",
     xlab = "Residuos", col = "olivedrab4", border = "salmon4")
#par(mfrow = c(1, 1))

###############################

##  8.2. Homogeneidad de varianzas
leveneTest(modelo_Orqfull)

leveneTestok<-leveneTest(modelo_Orqfull)
leveneTestok$`Pr(>F)`[1]

if (leveneTestok$`Pr(>F)`[1] > 0.05) {
  cat("No se rechaza la hipótesis que las varianzas de los grupos son iguales. (p =", leveneTestok$`Pr(>F)`[1], ")\n")
} else {
  cat("Se rechaza la hipótesis que las varianzas de los grupos son iguales (p =", leveneTestok$`Pr(>F)`[1], ")\n")
}

## 8.3. Independencia (correlación)
Orquideas$ID <- 1:nrow(Orquideas)
cor.test(Orquideas$ID,modelo_Orqfull$residuals)
cor.testok<-cor.test(Orquideas$ID,modelo_Orqfull$residuals)

if (cor.testok$p.value > 0.05) {
  cat("No se rechaza la hipótesis de independencia (p =", round(cor.testok$p.value, 4), 
      "). No hay evidencia de correlación lineal entre el orden y los residuos.\n")
} else {
  cat("Se rechaza la hipótesis de independencia (p =", round(cor.testok$p.value, 4), 
      "). Existe evidencia de correlación lineal, lo que sugiere dependencia temporal.\n")
}


plot(Orquideas$ID,modelo_Orqfull$residuals)


## Gráfico fuera de Clase - Independencia- Residuos del modelo 
residuos_df <- data.frame(
  ID = Orquideas$ID,                      # Ajusta el nombre según tu columna
  Residuos = residuals(modelo_Orqfull)
)

ggplot(residuos_df, aes(x = ID, y = Residuos)) +
  geom_point(color = "darkorange", size = 2, alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dotted", color = "blue", size = 0.8) +
  labs(
    title = "Residuos del modelo vs ID del frasco",
    x = "ID del frasco",
    y = "Residuos"
  ) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))



##El modelo cumple satisfactoriamente los supuestos de homocedasticidad e independencia. 
##La ligera falta de normalidad no compromete las inferencias debido a la robustez del ANOVA 
##y al tamaño muestral adecuado. Por lo tanto, los resultados presentados (ANOVA, contrastes, 
##grupos homogéneos) son válidos y confiables.


###9. CONTRASTES Y MEDIAS ESTIMADAS


## 9.1. Efecto principal de Medio

comparacion_Medio<-emmeans(modelo_Orqfull, pairwise~Medio, adjust="tukey") #Medio -  tasa_germinacion
comparacion_Medio

# 9.1.1 Medias Estimadas
comparacion_Medio$emmeans

# 9.1.2 Contrastes por pares
comparacion_Medio$contrasts

# 9.1.3 Intervalos de confianza para las diferencias
confint(comparacion_Medio$contrasts)

#9.1.4. Matriz de valores p (comparaciones)
pwpm(comparacion_Medio)

#9.1.5  Tamaño del efecto para las comparaciones
#eff_size(comparacion_Medio, sigma(modelo_Orqfull), edf = df.residual(modelo_Orqfull))
eff_size(comparacion_Medio,sigma(modelo_Orqfull),edf=df.residual(modelo_Orqfull))##Verificar grados de libertad residuales en tabla ANOVA


#9.1.6 Gráfico de medias con comparaciones
plot(comparacion_Medio,comparisons=TRUE)

## 9.2. Efecto principal Capsula

comparacion_Capsula<-emmeans(modelo_Orqfull, pairwise~Capsula, adjust="tukey")#Capsula -  tasa_germinacion
comparacion_Capsula

# 9.2.1 Medias Estimadas
comparacion_Capsula$emmeans

# 9.2.2 Contrastes por pares
comparacion_Capsula$contrasts

# 9.2.3 Intervalos de confianza para las diferencias
confint(comparacion_Capsula$contrasts)

#9.2.4. Matriz de valores p (comparaciones)
pwpm(comparacion_Capsula)

#9.2.5  Tamaño del efecto para las comparaciones
eff_size(comparacion_Capsula,sigma(modelo_Orqfull),edf=81)

#9.2.6 Gráfico de medias con comparaciones
plot(comparacion_Capsula,comparisons=TRUE)


## 9.3. Interacción Medio x Cápsula

# 9.3.1 Medias estimadas para cada combinación (en la escala transformada)


medias_int <- emmeans(modelo_Orqfull, ~ Medio * Capsula)# tasa_germinacion
medias_int

# 9.3.2 intervalos de confianza de las medias Nota: (necesario para gráficos)

comparacion_Med_Capsula<-emmeans(modelo_Orqfull, pairwise~Medio*Capsula, adjust="tukey") #- dia_primer_protocormo
gruposIC<-summary(comparacion_Med_Capsula)$emmeans
gruposIC


# =============================================================
# 9.3.2.1. Retransformación A Proporción (escala original)
# =============================================================
# Convierte las medias estimadas (en radianes) de vuelta a proporción (0-1)
# usando la transformación inversa: proporción = (sin(emmean))^2

medias_proporcion <- gruposIC %>%
  mutate(
    emmean_prop = (sin(emmean))^2,
    lower_prop = (sin(lower.CL))^2,
    upper_prop = (sin(upper.CL))^2
  )

medias_proporcion[, c("Medio", "Capsula","SE","df", "emmean_prop", "lower_prop", "upper_prop")]

## 9.4. Gráficos Descriptivos y de Interacción

##9.4.1 Boxplot de tasa de germinación por Medio y Capsula (datos originales)

ggplot(Orquideas, aes(x = Medio, y = tasa_germinacion, fill = Capsula)) +
  geom_boxplot() +
  labs(title = "Tasa de germinación por Medio y Cápsula", y = "Tasa de germinación") +
  theme_minimal()



#9.4.2 Gráfico de interacción con intervalos de confianza - escala transformada
ggplot(gruposIC, aes(x = Medio, y = emmean, colour = Capsula, group = Capsula)) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.2) +
  geom_line(aes(x = as.numeric(Medio), y = emmean)) +
  geom_point() +
  labs(x = "Medio de cultivo", y = "Tasa de Germinación (media estimada, escala transformada)",
       colour = "Cápsula", title = "Interacción Medio × Cápsula") +
  theme_minimal()


# 9.4.2.1 Gráfico de interacción en escala original
ggplot(medias_proporcion, aes(x = Medio, y = emmean_prop, colour = Capsula, group = Capsula)) +
  geom_errorbar(aes(ymin = lower_prop, ymax = upper_prop), width = 0.2) +
  geom_line(aes(x = as.numeric(Medio), y = emmean_prop)) +
  geom_point() +
  labs(x = "Medio de cultivo", y = "Tasa de germinación (proporción)",
       colour = "Cápsula", title = "Interacción Medio × Cápsula (escala original)") +
  theme_minimal()




# 9.5. Grupos Homogéneos (HSD.test)

# 9.5.1 Para el factor Capsula
homog_capsula <- HSD.test(modelo_Orqfull, "Capsula", group = TRUE)
homog_capsula$groups
plot(homog_capsula, main = "Grupos homogéneos para Cápsula")

# 9.5.2 Para el factor Medio
homog_medio <- HSD.test(modelo_Orqfull, "Medio", group = TRUE)
homog_medio$groups
plot(homog_medio, main = "Grupos homogéneos para Medio")

# 9.5.3 interacción - creando variable interacción=intera
Orquideas$intera<- interaction(Orquideas$Medio, Orquideas$Capsula)
modelo_inter <- lm(transf_arcoseno ~ intera, data = Orquideas)  # Nota: aquí se usa la variable  transformada.

## Consultar si trabajamos con datos original o transformada?

homog_inter <- HSD.test(modelo_inter, "intera", group = TRUE)
homog_inter$groups
plot(homog_inter, cex.names = 0.5, cex = 0.6, las = 2,
     main = "Grupos homogéneos para la interacción Medio:Capsula")


######## Justificar la Muestra del Exeperimento

library(pwr)
#    n = número de observaciones por nivel de Medio (30, porque 3 cápsulas x 10 repeticiones)
#    f = 0.5 (tamaño del efecto Muy grande, según Cohen) grande 0.4
#    sig.level = 0.05
potencia <- pwr.anova.test(k = 3, n = 30, f = 0.5, sig.level = 0.05)
potencia

#    La potencia obtenida es > 0.9908997, lo que indica que con este tamaño muestral
#    se tiene una probabilidad casi del 100% de detectar un efecto grande.

#Para determinar el tamaño muestral adecuado, se realizó un análisis de potencia a 
#priori basado en los criterios de Cohen (1988). Dada la naturaleza del experimento y 
#los resultados reportados en la literatura sobre germinación in vitro de orquídeas, 
#donde las diferencias entre tratamientos suelen ser marcadas, se consideró relevante 
#detectar un tamaño del efecto grande a muy grande, correspondiente a f = 0.5 (equivalente
#a η² ≈ 0.20). Este valor supera el umbral convencional de efecto grande (f = 0.4) y 
#asegura que el estudio tenga la sensibilidad necesaria para identificar diferencias 
#biológicamente significativas entre los tratamientos


#####MEJORADO

####### JUSTIFICACIÓN DEL TAMAÑO MUESTRAL (ANÁLISIS DE POTENCIA) #######

library(pwr)

# Parámetros para el cálculo de potencia (diseño balanceado)
# k = 3 (número de niveles del factor Medio)
# n = 30 (número de observaciones por nivel de Medio)
# f = 0.5 (tamaño del efecto grande, según Cohen)
# sig.level = 0.05 (nivel de significancia)

potencia <- pwr.anova.test(k = 3, n = 30, f = 0.5, sig.level = 0.05)
print(potencia)

# Interpretación de resultados
potencia_obtenida <- potencia$power
cat("\n=== RESULTADO DEL ANÁLISIS DE POTENCIA ===\n")
cat("Potencia calculada:", round(potencia_obtenida, 4), "\n")
cat("Interpretación: La probabilidad de detectar un efecto grande (f = 0.5)\n")
cat("es del", round(potencia_obtenida * 100, 2), "%, muy superior al 80% recomendado.\n")
cat("Esto indica que el tamaño muestral (n = 30 por nivel de Medio) es más que suficiente\n")
cat("para identificar diferencias significativas entre los tratamientos, si éstas existen.\n")

# Texto para el informe

cat("\n=== JUSTIFICACIÓN DEL TAMAÑO MUESTRAL ===\n")
cat("Para determinar si el tamaño de muestra empleado en el experimento es adecuado,\n")
cat("se realizó un análisis de potencia a priori siguiendo los criterios de Cohen (1988).\n")
cat("Se consideró un diseño balanceado con k = 3 niveles del factor Medio,\n")
cat("un tamaño muestral de n = 30 observaciones por nivel (total 90 observaciones),\n")
cat("un nivel de significancia α = 0.05 y un tamaño del efecto grande (f = 0.5).\n\n")

cat("La elección de f = 0.5 se basa en dos razones:\n")
cat("1) La literatura sobre germinación in vitro de orquídeas reporta diferencias\n")
cat("   marcadas entre tratamientos, lo que corresponde a efectos grandes.\n")
cat("2) El valor f = 0.5 supera el umbral convencional de efecto grande (f = 0.4),\n")
cat("   asegurando que el estudio tenga la sensibilidad para detectar diferencias\n")
cat("   biológicamente relevantes.\n\n")

cat("El análisis arrojó una potencia de", round(potencia_obtenida, 4), 
    "es decir, un", round(potencia_obtenida * 100, 2), "% de probabilidad de detectar\n")
cat("un efecto de magnitud f = 0.5 si éste realmente existe. Este valor supera ampliamente\n")
cat("el mínimo recomendado del 80%, lo que confirma que el tamaño muestral empleado\n")
cat("es suficiente para garantizar la validez de las inferencias estadísticas.\n")




##Método 1: Aproximación mediante el tamaño del efecto parcial (η²p)

# Tamaño del efecto observado para la interacción (de tu ANOVA)
# Tomado de la tabla ANOVA: Sum Sq interacción = 0.1809, Residual = 0.4615
eta2_interaccion <- 0.1809 / (0.1809 + 0.4615)  # η² parcial
eta2_interaccion  # aproximadamente 0.28

# Convertir a f² de Cohen
f2 <- eta2_interaccion / (1 - eta2_interaccion)

# grados de libertad de la interacción
u <- 4  # (3-1)*(3-1) = 4
v <- 81 # grados residuales

# Potencia observada (post-hoc)
potencia_interaccion <- pwr.f2.test(u = u, v = v, f2 = f2, sig.level = 0.05)
print(potencia_interaccion)


### Interpretación: La potencia será > 0.99, confirmando que el diseño también 
### tiene alta sensibilidad para detectar la interacción observada.



## Método 2: Cálculo a priori para la interacción

# Supongamos que queremos detectar un efecto pequeño-mediano en la interacción
# f² = 0.15 (equivalente a η² ≈ 0.13)
f2_deseado <- 0.15
u <- 4  # gl interacción
v_deseado <- pwr.f2.test(u = u, f2 = f2_deseado, sig.level = 0.05, power = 0.8)$v
n_total_necesario <- v_deseado + u + 1  # aproximación
n_por_celda <- n_total_necesario / 9    # 9 combinaciones

cat("Para detectar f² =", f2_deseado, "con 80% de potencia, se necesitan aproximadamente",
    ceiling(n_por_celda), "observaciones por combinación\n")

## Método 3: Usar el paquete Superpower (más avanzado)

# install.packages("Superpower")
library(Superpower)

# Definir las medias poblacionales esperadas (en escala transformada)
# según tus resultados observados (aproximadamente)
medias <- c(0.828, 0.604, 0.846,  # MAD
            0.318, 0.102, 0.200,  # SEC
            0.730, 0.398, 0.510)  # VER

design <- ANOVA_design(
  design = "3b*3b",  # dos factores entre-sujetos con 3 niveles cada uno
  n = 10,            # observaciones por celda
  mu = medias,
  sd = 0.075,        # desviación estándar de los residuos (de tu modelo)
  labelnames = c("Medio", "AC", "CA", "E", 
                 "Capsula", "MAD", "SEC", "VER")
)

power_result <- ANOVA_power(design, alpha = 0.05, nsims = 500)
print(power_result)


##=================Fera de Clase// tamaño del efecto==========================
# Ajustar modelo
modelo <- lm(tasa_germinacion ~ Medio * Capsula, data = Orquideas)

# Obtener sigma y edf
sigma_modelo <- sigma(modelo)
edf_modelo <- df.residual(modelo)

# Crear objeto emmeans (por ejemplo, para interacción)
medias_int <- emmeans(modelo, ~ Medio * Capsula)

# Calcular tamaño del efecto para todas las comparaciones por pares
eff_size(medias_int, sigma = sigma_modelo, edf = edf_modelo)

###########Fuera de Clase
### Tamaño del efecto#####################
# Para el modelo factorial completo
library(effectsize)
eta_squared(modelo_Orqfull, partial = TRUE)   # eta cuadrado parcial
eta_squared(modelo_Orqfull, partial = FALSE)  # eta cuadrado
omega_squared(modelo_Orqfull)                  # omega cuadrado


library(lsr)
etaSquared(modelo_Orqfull, type = 3)  # Proporciona η² y η² parcial

####Fuera de Clase##########################
