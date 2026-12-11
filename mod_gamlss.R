# =================================================================
# Modelos GAMLSS para la eficiencia hidráulica
#
# Artículo: Lakdawala, Patel, Bakhru y Modi (2025). Performance
# optimization of low-head vertical axis impulse turbine runners for
# nozzle angle, nozzle diameter, and nozzle standoff distance using
# response surface methodology. Journal of Thermal Engineering,
# 11(5), 1392-1419.
#
# Este script sigue el procedimiento de los artículos guía del curso
# (Hernández et al., 2015; Naranjo et al., 2017; Hernández et al., 2021;
# Hernández y Ocampo, 2022):
#   1. Dibujar el histograma de la variable respuesta
#   2. Buscar con chooseDist() las distribuciones que mejor la describen
#      y quedarse con las cuatro mejores que cumplen E(Y) = mu
#   3. Con cada distribución, modelar los parámetros mu y sigma en
#      función de las variables, con selección de variables
#   4. Comparar los modelos en una tabla (GAIC, pseudo R², correlación)
#   5. Revisar los residuales (worm plots y pruebas de normalidad)
#   6. Escribir el modelo final, compararlo con el modelo lineal y
#      buscar la condición de máxima eficiencia
#
# Usa la misma preparación de datos de mod_lin.R y mod_mejoras.R.
# =================================================================


# -----------------------------------------------------------------
# 0. Paquetes
# -----------------------------------------------------------------
paquetes <- c("readxl", "ggplot2", "gamlss")
faltantes <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltantes) > 0) install.packages(faltantes)

library(readxl)
library(ggplot2)
library(gamlss)   # modelos GAMLSS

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

# Corrección de las corridas 12 y 15 (ver mod_lin.R, sección 2)
datos$angulo[datos$corrida == 12]    <- 95
datos$distancia[datos$corrida == 15] <- 60

# Codificación: A, B, C en -1, 0, 1; D y E con contrastes de suma
datos$A <- (datos$angulo    - 92.5) / 2.5
datos$B <- (datos$diametro  - 12)   / 2
datos$C <- (datos$distancia - 50)   / 10
datos$D <- datos$rodete
datos$E <- datos$boquillas
contrasts(datos$D) <- contr.sum(2)   # Pelton = +1, Turgo = -1
contrasts(datos$E) <- contr.sum(2)   # 1 boquilla = +1, 2 boquillas = -1

n <- nrow(datos)   # 80 corridas
y <- datos$eficiencia


# -----------------------------------------------------------------
# 2. Histograma de la variable respuesta
# -----------------------------------------------------------------
# Antes de escoger una distribución hay que mirar la forma de los datos.
g_hist <- ggplot(datos, aes(x = eficiencia)) +
  geom_histogram(aes(y = after_stat(density)), bins = 12,
                 fill = "grey85", color = "grey40") +
  geom_density(color = "steelblue", linewidth = 1) +
  geom_rug(color = "grey30") +
  labs(title = "Histograma de la eficiencia hidráulica",
       x = "Eficiencia hidráulica", y = "Densidad")
print(g_hist)
guardar(g_hist, "gam1_histograma", ancho = 6, alto = 4)

# Asimetría, curtosis y prueba de normalidad de la respuesta (sin
# tener en cuenta las variables explicativas)
asimetria <- mean((y - mean(y))^3) / sd(y)^3
curtosis  <- mean((y - mean(y))^4) / sd(y)^4
round(c(minimo = min(y), maximo = max(y), asimetria = asimetria,
        curtosis = curtosis), 4)
shapiro.test(y)


# -----------------------------------------------------------------
# 3. Selección de la distribución con chooseDist()
# -----------------------------------------------------------------
# Análisis marginal: se ajusta un modelo SIN variables explicativas
# (solo intercepto) y chooseDist() lo vuelve a ajustar con todas las
# distribuciones de un tipo. Para cada una devuelve el GAIC:
#   GAIC = -2 logLik + k * (número de parámetros)
# con k = 2 (AIC) y k = log(n) (SBC, también llamado BIC). Entre menor
# sea el GAIC, mejor describe la distribución a los datos.
# La eficiencia es una proporción (entre 0 y 1), así que sirven
# distribuciones de tres tipos:
#   "realline": todos los reales (ejemplo: normal)
#   "realplus": reales positivos (ejemplo: gamma)
#   "real0to1": entre 0 y 1 (ejemplo: Beta)
m0 <- gamlss(eficiencia ~ 1, family = NO, data = datos, trace = FALSE)

buscar <- function(tipo) {
  # chooseDist() avisa cuando alguna distribución no converge; esos
  # avisos se ocultan porque esas distribuciones quedan al final
  t <- suppressWarnings(chooseDist(m0, type = tipo, k = c(2, log(n)),
                                   parallel = "no", trace = FALSE))
  data.frame(familia = rownames(t), soporte = tipo,
             AIC = t[, 1], SBC = t[, 2], row.names = NULL)
}
candidatas <- rbind(buscar("realline"), buscar("realplus"),
                    buscar("real0to1"))
candidatas <- candidatas[order(candidatas$AIC), ]

# El profesor pide quedarse solo con distribuciones en las que el valor
# esperado de Y sea igual al parámetro mu. En las demás, mu es la moda,
# la mediana u otra medida, y la ecuación de mu ya no se puede leer como
# "la eficiencia media". Eso depende de la parametrización que usa
# gamlss, así que se verifica con una cuenta: se ajusta cada distribución
# sin variables, se calcula E(Y) = integral de y * f(y) con los
# parámetros estimados y se compara con el mu estimado.
media_numerica <- function(familia) {
  m <- gamlss(eficiencia ~ 1, family = familia, data = datos, trace = FALSE)
  # parámetros estimados (mu, sigma y, si los tiene, nu y tau)
  par <- lapply(m$parameters, function(p) unname(fitted(m, p)[1]))
  names(par) <- m$parameters
  d <- get(paste0("d", familia))          # densidad, por ejemplo dGA
  integrando <- function(x) x * do.call(d, c(list(x), par))
  # se integra en la zona donde están los datos (10 desviaciones estándar
  # a cada lado de la media); fuera de ella la densidad es casi cero
  media <- integrate(integrando, lower = mean(y) - 10 * sd(y),
                     upper = min(mean(y) + 10 * sd(y), 0.999),
                     rel.tol = 1e-10)$value
  c(mu = par$mu, media = media)
}

mejores <- candidatas[1:20, ]            # las 20 de menor AIC
# (algunas distribuciones de más de dos parámetros dan avisos de
# convergencia; se ocultan porque no afectan la comparación)
verif   <- suppressWarnings(t(sapply(mejores$familia, media_numerica)))
mejores$mu    <- verif[, "mu"]
mejores$media <- verif[, "media"]
mejores$E_igual_mu <- ifelse(abs(mejores$media - mejores$mu) < 1e-5,
                             "si", "no")
cbind(mejores[, c("familia", "soporte")],
      round(mejores[, c("AIC", "SBC")], 2),
      round(mejores[, c("mu", "media")], 5),
      E_igual_mu = mejores$E_igual_mu)

# Las cuatro mejores que cumplen E(Y) = mu: con ellas se sigue
elegidas <- head(mejores[mejores$E_igual_mu == "si", ], 4)
cbind(elegidas[, c("familia", "soporte")],
      round(elegidas[, c("AIC", "SBC")], 2))
# Resultado: IG (gaussiana inversa), GA (gamma), NO (normal), BE (Beta)

# Varianza de Y en cada una (parametrización de gamlss):
#   NO: Var(Y) = sigma^2
#   GA: Var(Y) = sigma^2 * mu^2
#   IG: Var(Y) = sigma^2 * mu^3
#   BE: Var(Y) = sigma^2 * mu * (1 - mu)

# Histograma con la curva de densidad de las cuatro distribuciones.
# Cada curva usa los parámetros estimados en el análisis marginal.
familias <- list(IG = IG, GA = GA, NO = NO, BE = BE)
nombres  <- c(IG = "Gaussiana inversa", GA = "Gamma",
              NO = "Normal", BE = "Beta")
densidad <- list(IG = dIG, GA = dGA, NO = dNO, BE = dBE)

x_seq  <- seq(0.59, 0.73, length.out = 300)
curvas <- NULL
for (f in names(familias)) {
  m <- gamlss(eficiencia ~ 1, family = familias[[f]], data = datos,
              trace = FALSE)
  mu_f    <- fitted(m, "mu")[1]
  sigma_f <- fitted(m, "sigma")[1]
  panel <- sprintf("%s (mu = %.4f, sigma = %.4f)", nombres[f], mu_f, sigma_f)
  curvas <- rbind(curvas,
                  data.frame(x = x_seq,
                             d = densidad[[f]](x_seq, mu = mu_f, sigma = sigma_f),
                             panel = panel))
}
curvas$panel <- factor(curvas$panel, levels = unique(curvas$panel))
levels(curvas$panel)   # parámetros estimados de cada distribución

g_dens <- ggplot(curvas, aes(x = x, y = d)) +
  geom_histogram(data = datos, aes(x = eficiencia, y = after_stat(density)),
                 bins = 12, fill = "grey85", color = "grey40",
                 inherit.aes = FALSE) +
  geom_line(color = "steelblue", linewidth = 1) +
  facet_wrap(~ panel, ncol = 2) +
  labs(title = "Histograma con las cuatro densidades ajustadas",
       x = "Eficiencia hidráulica", y = "Densidad")
print(g_dens)
guardar(g_dens, "gam2_densidades", ancho = 7, alto = 5.5)


# -----------------------------------------------------------------
# 4. Modelos GAMLSS con cada distribución
# -----------------------------------------------------------------
# En GAMLSS se modelan los PARÁMETROS de la distribución, no solo la
# media. Aquí cada parámetro tiene su propia ecuación:
#   g1(mu)    = b0 + b1 A + ...   (mu: valor esperado de la eficiencia)
#   g2(sigma) = c0 + c1 A + ...   (sigma: dispersión)
# g1 y g2 son las funciones de enlace de cada distribución:
#   NO: mu identidad, sigma log     GA: mu log,   sigma log
#   IG: mu log,       sigma log     BE: mu logit, sigma logit
#
# Modelo más grande permitido (modelo saturado):
#   mu:    el modelo de segundo orden del artículo (19 coeficientes)
#   sigma: los cinco efectos principales
alcance_mu    <- ~ (A + B + C + D + E)^2 + I(A^2) + I(B^2) + I(C^2)
alcance_sigma <- ~ A + B + C + D + E

# stepGAICAll.A() hace la selección de variables: empieza con el modelo
# sin variables, agrega términos a mu mientras el GAIC baje, luego hace
# lo mismo con sigma y al final revisa si sobra algún término de mu.
# Se usa k = log(n), es decir, el SBC, que es el mismo criterio (BIC)
# con el que se eligió el modelo en mod_mejoras.R.
# (Se escribe una llamada por distribución, sin meterlas en una función,
# porque stepGAICAll.A() necesita encontrar los objetos en el espacio de
# trabajo.)
alcance_mu_l    <- list(lower = ~ 1, upper = alcance_mu)
alcance_sigma_l <- list(lower = ~ 1, upper = alcance_sigma)

ini_ig <- gamlss(eficiencia ~ 1, family = IG, data = datos, trace = FALSE)
mod_ig <- stepGAICAll.A(ini_ig, scope = alcance_mu_l,
                        sigma.scope = alcance_sigma_l,
                        k = log(n), trace = FALSE)

ini_ga <- gamlss(eficiencia ~ 1, family = GA, data = datos, trace = FALSE)
mod_ga <- stepGAICAll.A(ini_ga, scope = alcance_mu_l,
                        sigma.scope = alcance_sigma_l,
                        k = log(n), trace = FALSE)

ini_no <- gamlss(eficiencia ~ 1, family = NO, data = datos, trace = FALSE)
mod_no <- stepGAICAll.A(ini_no, scope = alcance_mu_l,
                        sigma.scope = alcance_sigma_l,
                        k = log(n), trace = FALSE)

ini_be <- gamlss(eficiencia ~ 1, family = BE, data = datos, trace = FALSE)
mod_be <- stepGAICAll.A(ini_be, scope = alcance_mu_l,
                        sigma.scope = alcance_sigma_l,
                        k = log(n), trace = FALSE)

modelos <- list(IG = mod_ig, GA = mod_ga, NO = mod_no, BE = mod_be)

# Términos que quedaron en mu y en sigma en cada modelo
terminos <- function(m, parametro) {
  t <- attr(terms(formula(m, parametro)), "term.labels")
  if (length(t) == 0) "1" else paste(t, collapse = " + ")
}
for (f in names(modelos)) {
  cat("\n", nombres[f], "\n  mu:   ", terminos(modelos[[f]], "mu"),
      "\n  sigma:", terminos(modelos[[f]], "sigma"), "\n")
}

# Tabla para comparar los modelos:
#   gl:        número de parámetros estimados (los de mu más los de sigma)
#   SBC, AIC:  GAIC con k = log(n) y con k = 2 (menor es mejor)
#   pseudo_R2: R² generalizado de Rsq()
#   rho:       correlación entre la eficiencia observada y la estimada
comparacion <- do.call(rbind, lapply(names(modelos), function(f) {
  m <- modelos[[f]]
  data.frame(distribucion = nombres[f],
             gl        = m$df.fit,
             SBC       = GAIC(m, k = log(n)),
             AIC       = GAIC(m, k = 2),
             pseudo_R2 = Rsq(m),
             rho       = cor(y, fitted(m, "mu")))
}))
comparacion[, -1] <- round(comparacion[, -1], 4)
comparacion

# Comprobación: lo que GAMLSS agrega a lm() es poder modelar sigma. La
# selección dejó sigma constante en los cuatro modelos. Para verlo de
# otra forma, se ajusta el modelo normal con los cinco efectos
# principales en sigma y se miran sus valores p: ninguno es significativo.
mod_no_sigma <- gamlss(formula(mod_no, "mu"), sigma.formula = ~ A + B + C + D + E,
                       family = NO, data = datos, trace = FALSE)
summary(mod_no_sigma)
round(c(SBC_sigma_constante = GAIC(mod_no, k = log(n)),
        SBC_sigma_variable  = GAIC(mod_no_sigma, k = log(n)),
        AIC_sigma_constante = GAIC(mod_no, k = 2),
        AIC_sigma_variable  = GAIC(mod_no_sigma, k = 2)), 2)


# -----------------------------------------------------------------
# 5. Residuales
# -----------------------------------------------------------------
# Los residuales de un modelo GAMLSS son los residuales cuantil
# aleatorizados (RQR). Si el modelo es adecuado, se distribuyen como
# una normal estándar, sin importar cuál sea la distribución de Y.

# 5.1 Gráficos de gusano (worm plots): si el modelo está bien, los
# puntos quedan cerca de la línea horizontal y dentro de las dos
# curvas punteadas (bandas de confianza del 95 %).
dibujar_wp <- function() {
  par(mfrow = c(2, 2), mar = c(4, 4, 2.5, 1))
  for (f in names(modelos)) {
    wp(modelos[[f]])
    title(nombres[f])
  }
  par(mfrow = c(1, 1))
}
dibujar_wp()                                          # en pantalla
pdf(file.path(carpeta_figs, "gam3_wormplots.pdf"), width = 8, height = 7)
dibujar_wp()                                          # en el archivo
invisible(dev.off())

# 5.2 Pruebas de normalidad de los residuales RQR
#   Shapiro-Wilk y Kolmogorov-Smirnov: H0 = los residuales son normales
pruebas <- do.call(rbind, lapply(names(modelos), function(f) {
  r <- resid(modelos[[f]])
  data.frame(distribucion = nombres[f],
             media     = mean(r),
             desv_est  = sd(r),
             p_shapiro = shapiro.test(r)$p.value,
             p_ks      = suppressWarnings(ks.test(r, "pnorm")$p.value))
}))
pruebas[, -1] <- round(pruebas[, -1], 4)
pruebas

# 5.3 Modelo final: el de menor GAIC de la tabla de la sección 4, que es
# el de respuesta gamma. Se dibujan el gráfico cuantil-cuantil de sus
# residuales (los puntos deben seguir la recta) y los residuales frente
# a la eficiencia estimada (no deben mostrar forma de embudo, que
# indicaría varianza no constante, ni curvas).
mod_final <- mod_ga
datos$mu_est <- fitted(mod_final, "mu")
datos$rqr    <- resid(mod_final)
range(datos$rqr)

# Coordenadas del gráfico cuantil-cuantil
qq <- qqnorm(datos$rqr, plot.it = FALSE)
diag <- rbind(
  data.frame(x = qq$x, r = qq$y, panel = "Cuantil teórico (normal estándar)"),
  data.frame(x = datos$mu_est, r = datos$rqr, panel = "Eficiencia estimada"))
diag$panel <- factor(diag$panel, levels = unique(diag$panel))
# Líneas de referencia: la diagonal en el primer panel y el cero y los
# límites en -2 y 2 en el segundo
lineas <- data.frame(panel = factor(levels(diag$panel), levels(diag$panel)),
                     pendiente = c(1, 0))
limites <- data.frame(panel = factor(levels(diag$panel)[2], levels(diag$panel)),
                      y = c(-2, 2))

g_rqr <- ggplot(diag, aes(x = x, y = r)) +
  geom_abline(data = lineas, aes(intercept = 0, slope = pendiente),
              color = "grey40") +
  geom_hline(data = limites, aes(yintercept = y),
             color = "red", linetype = "dashed") +
  geom_point(color = "steelblue", alpha = 0.7) +
  facet_wrap(~ panel, scales = "free_x") +
  labs(title = "Residuales RQR del modelo final (gamma)",
       x = NULL, y = "Residual cuantil (RQR)")
print(g_rqr)
guardar(g_rqr, "gam4_residuales", ancho = 7, alto = 3.5)


# -----------------------------------------------------------------
# 6. Modelo final (respuesta gamma)
# -----------------------------------------------------------------
summary(mod_final)

# Efectos estimados en log(mu) y en log(sigma)
round(coef(mod_final, "mu"), 6)
round(coef(mod_final, "sigma"), 4)
sigma_est <- unname(exp(coef(mod_final, "sigma")))   # se deshace el logaritmo
sigma_est

# Como el enlace de mu es el logaritmo, cada coeficiente se interpreta
# con su exponencial: exp(b) es el factor por el que se multiplica la
# eficiencia esperada cuando la variable sube una unidad codificada.
# Se muestra como cambio porcentual: 100 * (exp(b) - 1).
round(100 * (exp(coef(mod_final, "mu")) - 1), 2)

# Algunos efectos en el centro del diseño (las demás variables en cero):
b <- coef(mod_final, "mu")
efectos <- c(
  # pasar de 92.5° a 90° (A de 0 a -1) y de 92.5° a 95° (A de 0 a 1)
  angulo_90  = exp(-b[["A"]] + b[["I(A^2)"]]),
  angulo_95  = exp( b[["A"]] + b[["I(A^2)"]]),
  # Turgo (D = -1) frente a Pelton (D = +1): dos unidades codificadas
  turgo_vs_pelton = exp(-2 * b[["D1"]]),
  # dos boquillas (E = -1) frente a una (E = +1)
  dos_vs_una_boquilla = exp(-2 * b[["E1"]]))
round(100 * (efectos - 1), 2)   # cambio porcentual en la eficiencia esperada

# En la gamma de gamlss, E(Y) = mu y Var(Y) = sigma^2 * mu^2, así que la
# desviación estándar de la eficiencia es sigma * mu: crece con la media.
# Desviación estándar estimada en la corrida de menor y de mayor mu:
round(sigma_est * range(datos$mu_est), 5)

# El modelo con respuesta normal, para comparar (enlace identidad en mu)
summary(mod_no)
unname(exp(coef(mod_no, "sigma")))   # sigma del modelo normal


# -----------------------------------------------------------------
# 7. Comparación con el modelo lineal elegido en mod_mejoras.R
# -----------------------------------------------------------------
# El modelo lineal reducido por BIC (13 coeficientes) de mod_mejoras.R
mod_lineal <- lm(eficiencia ~ A + B + C + D + E + I(A^2) + I(C^2) +
                   A:B + A:C + B:C + B:D + C:D, data = datos)

# El modelo GAMLSS normal con sigma constante es el mismo modelo lineal:
# tienen los mismos coeficientes y el mismo AIC.
all.equal(unname(coef(mod_lineal)[c("A", "B", "C")]),
          unname(coef(mod_no, "mu")[c("A", "B", "C")]))
c(AIC_lm = AIC(mod_lineal), AIC_gamlss_normal = GAIC(mod_no, k = 2))

# Para el modelo lineal se usan los residuales estandarizados con la
# desviación estándar de máxima verosimilitud, que son los mismos
# residuales RQR del modelo GAMLSS normal.
comparar <- function(nombre, aic, sbc, ajustados, residuales) {
  data.frame(modelo    = nombre,
             AIC       = aic,
             SBC       = sbc,
             rho       = cor(y, ajustados),
             ECM_e5    = 1e5 * mean((y - ajustados)^2),
             p_shapiro = shapiro.test(residuales)$p.value,
             p_ks      = suppressWarnings(ks.test(residuales, "pnorm")$p.value))
}
tabla_final <- rbind(
  comparar("Lineal (lm, BIC)", AIC(mod_lineal), BIC(mod_lineal),
           fitted(mod_lineal), resid(mod_no)),
  comparar("GAMLSS gamma", GAIC(mod_final, k = 2), GAIC(mod_final, k = log(n)),
           fitted(mod_final, "mu"), resid(mod_final)))
tabla_final[, -1] <- round(tabla_final[, -1], 4)
tabla_final

# Diferencia entre las eficiencias estimadas por los dos modelos en las
# 80 corridas: la mayor diferencia en valor absoluto
max(abs(fitted(mod_lineal) - fitted(mod_final, "mu")))


# -----------------------------------------------------------------
# 8. Valor esperado de la eficiencia y condición de máxima eficiencia
# -----------------------------------------------------------------
# Se busca el máximo de E(Y) = mu en la misma rejilla de mod_lin.R
# (de -1 a 1 en pasos de 0.1 para A, B y C), con cada modelo.
rejilla <- expand.grid(A = seq(-1, 1, by = 0.1),
                       B = seq(-1, 1, by = 0.1),
                       C = seq(-1, 1, by = 0.1),
                       D = levels(datos$D),
                       E = levels(datos$E))
rejilla$D <- factor(rejilla$D, levels(datos$D))
rejilla$E <- factor(rejilla$E, levels(datos$E))
contrasts(rejilla$D) <- contr.sum(2)
contrasts(rejilla$E) <- contr.sum(2)

# valor_esperado() calcula E(Y) = mu en condiciones nuevas: arma las
# columnas del modelo (A, B, A^2, A:B, ...), las multiplica por los
# coeficientes de mu y deshace la función de enlace.
valor_esperado <- function(m, nuevos) {
  X   <- model.matrix(formula(m, "mu")[-2], data = nuevos)
  eta <- as.vector(X[, names(coef(m, "mu"))] %*% coef(m, "mu"))
  make.link.gamlss(m$mu.link)$linkinv(eta)
}
# Comprobación: en las 80 corridas da lo mismo que fitted()
all.equal(valor_esperado(mod_no, datos), as.vector(fitted(mod_no, "mu")))
all.equal(valor_esperado(mod_ga, datos), as.vector(fitted(mod_ga, "mu")))

maximos <- do.call(rbind, lapply(names(modelos), function(f) {
  mu <- valor_esperado(modelos[[f]], rejilla)
  i  <- which.max(mu)
  data.frame(distribucion = nombres[f],
             rodete    = rejilla$D[i],
             boquillas = rejilla$E[i],
             angulo    = 92.5 + 2.5 * rejilla$A[i],
             diametro  = 12   + 2   * rejilla$B[i],
             distancia = 50   + 10  * rejilla$C[i],
             eficiencia_esperada = round(mu[i], 4))
}))
maximos

# Máximo del modelo final (gamma) y su desviación estándar estimada
maximo_final <- maximos[maximos$distribucion == "Gamma", ]
maximo_final
round(sigma_est * maximo_final$eficiencia_esperada, 5)

# Valor esperado con el modelo final en el óptimo que reporta el
# artículo (Turgo, 2 boquillas, 95°, 14 mm, 40 mm)
optimo_art <- data.frame(A = 1, B = 1, C = -1,
                         D = factor("Turgo", levels(datos$D)),
                         E = factor("2 boquillas", levels(datos$E)))
contrasts(optimo_art$D) <- contr.sum(2)
contrasts(optimo_art$E) <- contr.sum(2)
round(valor_esperado(mod_final, optimo_art), 4)

# Gráfico de contornos de E(Y) con el modelo final, con la distancia
# fija en 40 mm (C = -1), que es donde está el máximo. El punto azul
# marca la combinación de máxima eficiencia esperada.
malla <- expand.grid(A = seq(-1, 1, length.out = 41),
                     B = seq(-1, 1, length.out = 41),
                     C = -1,
                     D = levels(datos$D),
                     E = levels(datos$E))
malla$D <- factor(malla$D, levels(datos$D))
malla$E <- factor(malla$E, levels(datos$E))
contrasts(malla$D) <- contr.sum(2)
contrasts(malla$E) <- contr.sum(2)
malla$mu <- valor_esperado(mod_final, malla)
malla$angulo   <- 92.5 + 2.5 * malla$A
malla$diametro <- 12 + 2 * malla$B

punto <- data.frame(angulo = maximo_final$angulo,
                    diametro = maximo_final$diametro,
                    D = maximo_final$rodete, E = maximo_final$boquillas)

g_cont <- ggplot(malla, aes(x = angulo, y = diametro, z = mu)) +
  geom_contour_filled(breaks = seq(0.60, 0.72, by = 0.01)) +
  geom_contour(breaks = seq(0.60, 0.72, by = 0.01),
               color = "black", linewidth = 0.2) +
  geom_point(data = punto, aes(x = angulo, y = diametro),
             inherit.aes = FALSE, color = "blue", size = 3) +
  facet_grid(E ~ D) +
  scale_x_continuous(expand = expansion(mult = 0.04)) +
  scale_y_continuous(expand = expansion(mult = 0.04)) +
  labs(title = "Valor esperado de la eficiencia (distancia de 40 mm)",
       x = "Ángulo de la boquilla (°)", y = "Diámetro de la boquilla (mm)",
       fill = "E(Y)")
print(g_cont)
guardar(g_cont, "gam5_contornos", ancho = 7.5, alto = 5.5)
