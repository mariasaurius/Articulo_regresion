# =================================================================
# Mejoras al modelo de regresión del artículo
#
# Artículo: Lakdawala, Patel, Bakhru y Modi (2025). Performance
# optimization of low-head vertical axis impulse turbine runners for
# nozzle angle, nozzle diameter, and nozzle standoff distance using
# response surface methodology. Journal of Thermal Engineering,
# 11(5), 1392-1419.
#
# Este script sigue los "Pasos para construir modelos de regresión"
# del curso y revisa lo que el artículo original no hizo:
#   - Selección de variables con AIC y BIC (capítulo 9)
#   - Revisión de residuales del modelo elegido (capítulo 4)
#   - Diagnóstico de balanceo e influencia (capítulo 6)
#   - Sensibilidad a la corrección de las corridas 12 y 15
#   - Comparación de la distribución normal con la Beta (GAMLSS)
#   - Intervalos de confianza y de predicción en el punto óptimo
#
# Usa la misma preparación de datos de mod_lin.R (secciones 1 a 4).
# =================================================================


# -----------------------------------------------------------------
# 0. Paquetes
# -----------------------------------------------------------------
paquetes <- c("readxl", "ggplot2", "lmtest", "gamlss")
faltantes <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltantes) > 0) install.packages(faltantes)

library(readxl)
library(ggplot2)
library(lmtest)   # bptest(): prueba de Breusch-Pagan
library(gamlss)   # modelos GAMLSS (distribución normal y Beta)

theme_set(theme_bw())
set.seed(2026)

# Carpeta de las figuras del artículo (igual que en mod_lin.R)
carpeta_figs <- if (dir.exists("Articulo_Revista")) {
  "Articulo_Revista/Figs"
} else {
  "Articulo_regresion/Articulo_Revista/Figs"
}
dir.create(carpeta_figs, recursive = TRUE, showWarnings = FALSE)

guardar <- function(grafico, nombre, ancho = 6, alto = 4.5) {
  ggsave(filename = file.path(carpeta_figs, paste0(nombre, ".pdf")),
         plot = grafico + labs(title = NULL, subtitle = NULL),
         width = ancho, height = alto)
}


# -----------------------------------------------------------------
# 1. Datos (igual que en mod_lin.R)
# -----------------------------------------------------------------
url <- "https://raw.githubusercontent.com/mariasaurius/Articulo_regresion/main/datos.xlsx"
archivo <- tempfile(fileext = ".xlsx")
download.file(url, destfile = archivo, mode = "wb")
datos <- as.data.frame(read_excel(archivo))

datos$rodete    <- factor(datos$rodete, levels = c("PTR", "TTR"),
                          labels = c("Pelton", "Turgo"))
datos$boquillas <- factor(datos$boquillas, levels = c(1, 2),
                          labels = c("1 boquilla", "2 boquillas"))

# Se guarda una copia SIN corregir para el análisis de sensibilidad
# (sección 6)
datos_orig <- datos

# Corrección de las corridas 12 y 15 (ver mod_lin.R, sección 2)
datos$angulo[datos$corrida == 12]    <- 95
datos$distancia[datos$corrida == 15] <- 60

# Codificación: A, B, C en -1, 0, 1; D y E con contrastes de suma
codificar <- function(d) {
  d$A <- (d$angulo    - 92.5) / 2.5
  d$B <- (d$diametro  - 12)   / 2
  d$C <- (d$distancia - 50)   / 10
  d$D <- d$rodete
  d$E <- d$boquillas
  contrasts(d$D) <- contr.sum(2)   # Pelton = +1, Turgo = -1
  contrasts(d$E) <- contr.sum(2)   # 1 boquilla = +1, 2 boquillas = -1
  d
}
datos      <- codificar(datos)
datos_orig <- codificar(datos_orig)

n <- nrow(datos)   # 80 corridas


# -----------------------------------------------------------------
# 2. Modelo completo del artículo (19 coeficientes)
# -----------------------------------------------------------------
formula_completa <- eficiencia ~ (A + B + C + D + E)^2 +
  I(A^2) + I(B^2) + I(C^2)
mod_completo <- lm(formula_completa, data = datos)
length(coef(mod_completo))   # 19


# -----------------------------------------------------------------
# 3. Selección de variables (capítulo 9)
# -----------------------------------------------------------------
# step() hace una eliminación hacia atrás: en cada paso quita el término
# cuya salida más baja el criterio de información, y se detiene cuando
# quitar cualquier término lo empeoraría.
#   AIC = -2 log L + 2 p         (k = 2)
#   BIC = -2 log L + log(n) p    (k = log(n))
# El BIC castiga más cada coeficiente, así que tiende a dejar modelos
# más pequeños.
# step() respeta la jerarquía: no quita un efecto principal (por
# ejemplo B) mientras siga en el modelo una interacción que lo contiene
# (por ejemplo BD).
# Nota: step() muestra el AIC calculado con extractAIC(), que difiere de
# AIC() en una constante. Por eso sus valores no coinciden con los de la
# tabla de la sección 3, pero el orden de los modelos es el mismo.
mod_aic <- step(mod_completo, direction = "backward", k = 2,      trace = 1)
mod_bic <- step(mod_completo, direction = "backward", k = log(n), trace = 1)

formula(mod_aic)
formula(mod_bic)
length(coef(mod_aic))
length(coef(mod_bic))

# Términos que quitó cada criterio
setdiff(attr(terms(mod_completo), "term.labels"),
        attr(terms(mod_aic), "term.labels"))
setdiff(attr(terms(mod_completo), "term.labels"),
        attr(terms(mod_bic), "term.labels"))

# Prueba F para un subconjunto de coeficientes (capítulo 3):
# H0: todos los coeficientes que se quitaron valen cero.
# anova(modelo_pequeño, modelo_grande) compara los dos modelos.
anova(mod_aic, mod_completo)
anova(mod_bic, mod_completo)

# Tabla para comparar los modelos con los indicadores que pide el
# profesor ("Pasos para seleccionar entre modelos"):
#   p:        número de coeficientes
#   R2_aj:    R² ajustado
#   R2_pred:  R² predicho (con el PRESS)
#   sigma:    desviación estándar estimada del error
#   MSE_e5:   error cuadrático medio, mean((y - y_ajustado)^2),
#             multiplicado por 100000 para que se lea mejor
#   rho:      correlación entre la eficiencia observada y la ajustada
#   AIC, BIC
indicadores <- function(mod, nombre) {
  y   <- model.response(model.frame(mod))
  h   <- hatvalues(mod)
  press <- sum((residuals(mod) / (1 - h))^2)
  data.frame(modelo  = nombre,
             p       = length(coef(mod)),
             R2_aj   = summary(mod)$adj.r.squared,
             R2_pred = 1 - press / sum((y - mean(y))^2),
             sigma   = sigma(mod),
             MSE_e5  = 1e5 * mean(residuals(mod)^2),
             rho     = cor(y, fitted(mod)),
             AIC     = AIC(mod),
             BIC     = BIC(mod))
}
comparacion <- rbind(indicadores(mod_completo, "Completo (artículo)"),
                     indicadores(mod_aic,      "Reducido por AIC"),
                     indicadores(mod_bic,      "Reducido por BIC"))
comparacion[, -1] <- round(comparacion[, -1], 5)
comparacion

# Se elige el modelo reducido por BIC (el más simple). Sus coeficientes:
mod_elegido <- mod_bic
round(summary(mod_elegido)$coefficients, 6)


# -----------------------------------------------------------------
# 4. Residuales del modelo elegido (capítulo 4)
# -----------------------------------------------------------------
datos$ajustado <- fitted(mod_elegido)
datos$r_ext    <- rstudent(mod_elegido)   # externamente estudentizados

# 4.1 Gráficos: residuales vs. valores ajustados y vs. cada variable
# numérica. Si el modelo está bien, los puntos deben verse como una
# nube sin forma alrededor de cero, con el mismo ancho en todo el eje.
largo <- rbind(
  data.frame(x = datos$ajustado, r = datos$r_ext, panel = "Eficiencia ajustada"),
  data.frame(x = datos$angulo,   r = datos$r_ext, panel = "Ángulo (°)"),
  data.frame(x = datos$diametro, r = datos$r_ext, panel = "Diámetro (mm)"),
  data.frame(x = datos$distancia, r = datos$r_ext, panel = "Distancia (mm)"))
largo$panel <- factor(largo$panel, levels = unique(largo$panel))
# Se mueve cada punto un poco en horizontal (1.5 % del rango de su panel)
# para que no se tapen las corridas con el mismo nivel
largo$x_j <- ave(largo$x, largo$panel, FUN = function(v)
  v + runif(length(v), -0.015, 0.015) * diff(range(v)))

g_res <- ggplot(largo, aes(x = x, y = r)) +
  geom_hline(yintercept = 0, color = "grey40") +
  geom_hline(yintercept = c(-2, 2), color = "red", linetype = "dashed") +
  geom_point(aes(x = x_j), color = "steelblue", alpha = 0.7) +
  facet_wrap(~ panel, scales = "free_x") +
  labs(title = "Residuales del modelo elegido",
       x = NULL, y = "Residual externamente estudentizado")
print(g_res)
guardar(g_res, "mej1_residuales", ancho = 7, alto = 5)

range(datos$r_ext)   # todos los residuales están entre -2 y 2

# 4.2 Pruebas formales
# Shapiro-Wilk: H0 = los residuales vienen de una distribución normal
shapiro.test(rstudent(mod_elegido))
# Breusch-Pagan: H0 = la varianza de los errores es constante
bptest(mod_elegido)
# Las mismas pruebas para el modelo completo, para comparar
shapiro.test(rstudent(mod_completo))
bptest(mod_completo)


# -----------------------------------------------------------------
# 5. Diagnóstico de balanceo e influencia (capítulo 6)
# -----------------------------------------------------------------
p <- length(coef(mod_elegido))

# 5.1 Balanceo (leverage): h_ii, la diagonal de la matriz sombrero.
# Mide qué tan lejos está una corrida del centro del diseño en el
# espacio de las variables. Se considera alto si h_ii > 2p/n.
datos$h <- hatvalues(mod_elegido)
lim_h   <- 2 * p / n
lim_h
sum(datos$h > lim_h)

# Tipo de punto del diseño, para entender el balanceo
datos$tipo <- with(datos, ifelse(A == 0 & B == 0 & C == 0, "Central",
                         ifelse(A != 0 & B != 0 & C != 0, "Factorial",
                                "Axial")))
table(datos$tipo)
round(do.call(rbind, tapply(datos$h, datos$tipo, range)), 4)   # mínimo y máximo

# 5.2 Influencia: cuánto cambia el ajuste si se quita una corrida.
#   Distancia de Cook: influencia sobre todos los coeficientes a la vez.
#     Se considera influyente si D_i > 1.
#   DFFITS: cambio en el valor ajustado de la propia corrida.
#     Se considera influyente si |DFFITS| > 2 sqrt(p/n).
#   DFBETAS: cambio en cada coeficiente por separado.
#     Se considera influyente si |DFBETAS| > 2 / sqrt(n).
datos$cook   <- cooks.distance(mod_elegido)
datos$dffits <- dffits(mod_elegido)
dfb          <- dfbetas(mod_elegido)

lim_dffits <- 2 * sqrt(p / n)
lim_dfb    <- 2 / sqrt(n)
round(c(lim_dffits = lim_dffits, lim_dfbetas = lim_dfb), 4)

max(datos$cook)
datos$corrida[which.max(datos$cook)]
sum(datos$cook > 1)
sum(abs(datos$dffits) > lim_dffits)
datos$corrida[abs(datos$dffits) > lim_dffits]
sum(apply(abs(dfb) > lim_dfb, 1, any))   # corridas con algún DFBETAS alto
max(abs(dfb))                            # el DFBETAS más grande
datos$corrida[which.max(apply(abs(dfb), 1, max))]   # en qué corrida está
# Las corridas con DFFITS alto: todas son puntos factoriales
datos[abs(datos$dffits) > lim_dffits,
      c("corrida", "tipo", "h", "cook", "dffits", "r_ext")]

# Las corridas corregidas (12 y 15): ¿son influyentes?
datos[datos$corrida %in% c(12, 15),
      c("corrida", "tipo", "h", "cook", "dffits", "r_ext")]

# 5.3 Gráfico: distancia de Cook y balanceo por corrida
infl <- rbind(
  data.frame(corrida = datos$corrida, valor = datos$cook,
             tipo = datos$tipo, panel = "Distancia de Cook"),
  data.frame(corrida = datos$corrida, valor = datos$h,
             tipo = datos$tipo, panel = "Balanceo (h_ii)"))
limites <- data.frame(panel = c("Distancia de Cook", "Balanceo (h_ii)"),
                      lim   = c(1, lim_h))

g_infl <- ggplot(infl, aes(x = corrida, y = valor, color = tipo)) +
  geom_segment(aes(xend = corrida, yend = 0), color = "grey70") +
  geom_point(size = 2) +
  geom_hline(data = limites, aes(yintercept = lim),
             color = "red", linetype = "dashed") +
  facet_wrap(~ panel, ncol = 1, scales = "free_y") +
  scale_color_brewer(palette = "Dark2") +
  labs(title = "Diagnóstico de balanceo e influencia",
       x = "Número de corrida", y = NULL, color = "Tipo de punto")
print(g_infl)
guardar(g_infl, "mej2_influencia", ancho = 7, alto = 5)


# -----------------------------------------------------------------
# 6. Sensibilidad a la corrección de las corridas 12 y 15
# -----------------------------------------------------------------
# Se ajustan los mismos modelos con los datos tal como se publicaron y
# se comparan con los de los datos corregidos.
mod_completo_orig <- lm(formula_completa, data = datos_orig)
mod_elegido_orig  <- lm(formula(mod_elegido), data = datos_orig)

sensibilidad <- rbind(
  indicadores(mod_completo,      "Completo, corregidos"),
  indicadores(mod_completo_orig, "Completo, originales"),
  indicadores(mod_elegido,       "Elegido, corregidos"),
  indicadores(mod_elegido_orig,  "Elegido, originales"))
sensibilidad[, -1] <- round(sensibilidad[, -1], 5)
sensibilidad

# Coeficientes del modelo elegido con los dos conjuntos de datos
coefs <- data.frame(corregidos = coef(mod_elegido),
                    originales = coef(mod_elegido_orig))
coefs$diferencia <- coefs$originales - coefs$corregidos
round(coefs, 6)

# Valores p de cada coeficiente con los dos conjuntos de datos
round(cbind(corregidos = summary(mod_elegido)$coefficients[, 4],
            originales = summary(mod_elegido_orig)$coefficients[, 4]), 4)


# -----------------------------------------------------------------
# 7. Distribución de la respuesta: normal vs. Beta (GAMLSS)
# -----------------------------------------------------------------
# La eficiencia es una proporción: siempre está entre 0 y 1. La
# distribución Beta (familia BE en gamlss) está hecha para eso. Se
# comparan tres modelos con la misma fórmula para la media (mu):
#   m_no:  normal, varianza constante (es el mismo modelo de lm())
#   m_be:  Beta, dispersión constante
#   m_be2: Beta, con la dispersión (sigma) dependiendo del rodete y del
#          número de boquillas: esto es lo que GAMLSS agrega a lm()
#   m_pe:  potencia exponencial (PE). Tiene un parámetro más, nu, que
#          controla el grosor de las colas: nu = 2 es la normal, nu > 2
#          da colas más livianas. Se prueba porque los residuales de la
#          sección 4 mostraron colas más livianas que la normal.
formula_mu <- formula(mod_elegido)

m_no  <- gamlss(formula_mu, family = NO(), data = datos, trace = FALSE)
m_be  <- gamlss(formula_mu, family = BE(), data = datos, trace = FALSE)
m_be2 <- gamlss(formula_mu, sigma.formula = ~ D + E,
                family = BE(), data = datos, trace = FALSE)
m_pe  <- gamlss(formula_mu, family = PE(), data = datos, trace = FALSE)

# Comprobación: la normal de gamlss da el mismo AIC que lm()
c(AIC_lm = AIC(mod_elegido), AIC_gamlss = AIC(m_no))

# Comparación con el AIC (k = 2) y el BIC (k = log(n)) generalizados
GAIC(m_no, m_be, m_be2, m_pe, k = 2)
GAIC(m_no, m_be, m_be2, m_pe, k = log(n))

# Valor estimado de nu en la PE (gamlss lo estima en escala log, por
# eso se aplica exp()). Si es mayor que 2, las colas son más livianas
# que las de la normal.
exp(coef(m_pe, what = "nu"))
summary(m_pe, what = "nu")
# Resultado: nu se va a un valor enorme. Cuando nu crece sin límite, la
# PE se vuelve una distribución uniforme, y R avisa que no puede calcular
# bien los errores estándar. El AIC más bajo de m_pe sale de ese caso
# extremo, así que este modelo no se adopta. Lo que sí confirma es que
# las colas de los errores son más livianas que las de la normal.

# Coeficientes de la dispersión en m_be2: ¿depende del rodete o de las
# boquillas?
summary(m_be2, what = "sigma")

# Correlación entre la eficiencia observada y la ajustada en cada modelo
round(c(normal = cor(datos$eficiencia, fitted(m_no)),
        beta   = cor(datos$eficiencia, fitted(m_be))), 5)

# Gráficos de gusano (worm plots) de los residuales cuantílicos.
# Si el modelo está bien, los puntos quedan cerca de la línea horizontal
# y dentro de las dos curvas punteadas (bandas de confianza del 95 %).
# wp() no pone título; se agrega con title()
dibujar_wp <- function() {
  par(mfrow = c(1, 2), mar = c(4, 4, 2.5, 1))
  wp(m_no); title("Normal")
  wp(m_be); title("Beta")
  par(mfrow = c(1, 1))
}
dibujar_wp()                                          # en pantalla
pdf(file.path(carpeta_figs, "mej3_wormplot.pdf"), width = 8, height = 4)
dibujar_wp()                                          # en el archivo
invisible(dev.off())


# -----------------------------------------------------------------
# 8. Punto óptimo con intervalos (capítulo 3)
# -----------------------------------------------------------------
# Se busca el máximo del modelo elegido en la misma rejilla de
# mod_lin.R (de -1 a 1 en pasos de 0.1 para A, B y C).
rejilla <- expand.grid(A = seq(-1, 1, by = 0.1),
                       B = seq(-1, 1, by = 0.1),
                       C = seq(-1, 1, by = 0.1),
                       D = levels(datos$D),
                       E = levels(datos$E))
rejilla$D <- factor(rejilla$D, levels(datos$D))
rejilla$E <- factor(rejilla$E, levels(datos$E))
rejilla$eficiencia <- predict(mod_elegido, newdata = rejilla)
mejor <- rejilla[which.max(rejilla$eficiencia), ]
mejor
c(angulo    = 92.5 + 2.5 * mejor$A,
  diametro  = 12   + 2   * mejor$B,
  distancia = 50   + 10  * mejor$C)

# Intervalo de confianza: dónde está la eficiencia PROMEDIO en ese punto.
# Intervalo de predicción: dónde caería UNA corrida nueva en ese punto
# (es más ancho porque suma el ruido de una corrida individual).
puntos <- rbind(mejor[, c("A", "B", "C", "D", "E")],
                data.frame(A = 1, B = 1, C = -1,
                           D = factor("Turgo", levels(datos$D)),
                           E = factor("2 boquillas", levels(datos$E))))
rownames(puntos) <- c("Máximo del modelo", "Óptimo del artículo")
round(predict(mod_elegido, newdata = puntos, interval = "confidence"), 4)
round(predict(mod_elegido, newdata = puntos, interval = "prediction"), 4)

# El máximo está en el borde de la región (A = -1, C = -1): el modelo
# no puede decir qué pasa con ángulos menores de 90° o distancias
# menores de 40 mm, porque eso sería extrapolar.
