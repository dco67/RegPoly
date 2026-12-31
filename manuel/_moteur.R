# ===========================================================================
# global.R — moteur de l'application RegPoly (régression polynomiale).
#
# Aucun élément d'interface ici : génération des données, partition
# entraînement / validation, ajustement des modèles, comparaison des degrés,
# validation croisée, prédiction et mise en forme française des nombres.
# Le manuel en charge une copie (_moteur.R) : avec les mêmes réglages et la
# même graine, il obtient exactement les nombres affichés par l'application.
# ===========================================================================

DEGRE_MAX <- 5
NOMS_DEGRES <- c("Linéaire", "Quadratique", "Cubique", "Quartique", "Quintique")
NOMS_TERMES <- c("(Constante)", "X", "X²", "X³", "X⁴", "X⁵")

# ── Mise en forme française ────────────────────────────────────────────────
fmt_n <- function(x, d = 3) {
  vapply(x, function(v) {
    if (is.na(v)) return("—")
    if (is.infinite(v)) return(if (v > 0) "∞" else "−∞")
    s <- formatC(round(v, d), format = "f", digits = d, decimal.mark = ",", big.mark = " ")
    if (grepl("^-0,0*$", s)) s <- sub("^-", "", s)
    sub("^-", "−", s)
  }, character(1))
}
fmt_p <- function(p) vapply(p, function(v) if (is.na(v)) "—" else if (v < 0.001) "<\u00a00,001" else fmt_n(v, 3), character(1))
fmt_pct <- function(x, d = 0) paste0(fmt_n(100 * x, d), " %")

# ── La population ──────────────────────────────────────────────────────────
# Coefficients β1 … β5 (β0 = 0) ; les termes au-delà du degré choisi valent 0.
coefs_population <- function(degre, b1 = 0, b2 = 0, b3 = 0, b4 = 0, b5 = 0) {
  b <- c(b1, b2, b3, b4, b5)
  b[seq_len(DEGRE_MAX) > degre] <- 0
  b
}
vraie_fonction <- function(x, b) {
  y <- numeric(length(x))
  for (k in seq_along(b)) if (b[k] != 0) y <- y + b[k] * x^k
  y
}
# Degré « effectif » : plus haute puissance dont le coefficient est non nul.
degre_effectif <- function(b) { k <- which(b != 0); if (length(k)) max(k) else 0 }

# Écart-type du signal f(X) quand X est uniforme sur [xmin, xmax] (calculé sur
# une grille fine). Il sert d'échelle à l'erreur : σ = erreur × ET(f).
# Si la fonction est constante (tous les coefficients nuls), l'échelle vaut 1.
et_signal <- function(b, xmin, xmax) {
  g <- seq(xmin, xmax, length.out = 2001)
  s <- sqrt(mean((vraie_fonction(g, b) - mean(vraie_fonction(g, b)))^2))
  if (!is.finite(s) || s < 1e-8) 1 else s
}
sigma_erreur <- function(b, erreur, xmin, xmax) erreur * et_signal(b, xmin, xmax)

# ── L'échantillon ──────────────────────────────────────────────────────────
# X ~ Uniforme(xmin, xmax), puis Y = f(X) + ε, ε ~ N(0, σ²).
generer_donnees <- function(n, b, erreur, xmin, xmax, graine) {
  set.seed(graine)
  x1 <- runif(n, xmin, xmax)
  y_true <- vraie_fonction(x1, b)
  sig <- sigma_erreur(b, erreur, xmin, xmax)
  y <- y_true + rnorm(n, 0, sig)
  structure(data.frame(x1 = x1, y = y, y_true = y_true), sigma = sig)
}
# Partition 80 / 20 reproductible, indépendante de l'affichage :
# elle dépend seulement de la graine et de n.
partition <- function(n, graine, prop = 0.2) {
  set.seed(graine + 1L)
  v <- rep(FALSE, n); v[sample.int(n, round(n * prop))] <- TRUE
  v
}

# ── Ajustement ─────────────────────────────────────────────────────────────
ajuster <- function(donnees, d) {
  f <- as.formula(paste("y ~", paste0("I(x1^", seq_len(d), ")", collapse = " + ")))
  lm(f, data = donnees)
}
r2_hors_echantillon <- function(mod, train, test) {
  pred <- predict(mod, newdata = test)
  1 - sum((test$y - pred)^2) / sum((test$y - mean(train$y))^2)
}
rmse_hors_echantillon <- function(mod, test) sqrt(mean((test$y - predict(mod, newdata = test))^2))

# Tableau de comparaison des degrés 1 … dmax sur les données d'entraînement,
# avec, si fourni, le R² de validation.
comparer_degres <- function(train, dmax = DEGRE_MAX, valid = NULL) {
  mods <- lapply(seq_len(dmax), function(d) ajuster(train, d))
  r2 <- sapply(mods, function(m) summary(m)$r.squared)
  out <- data.frame(degre = seq_len(dmax), nom = NOMS_DEGRES[seq_len(dmax)],
    R2 = r2, R2aj = sapply(mods, function(m) summary(m)$adj.r.squared),
    sigma = sapply(mods, function(m) summary(m)$sigma),
    dR2 = c(r2[1], diff(r2)), F = NA_real_, p = NA_real_,
    AIC = sapply(mods, AIC), BIC = sapply(mods, BIC))
  if (dmax > 1) for (d in 2:dmax) {
    a <- anova(mods[[d - 1]], mods[[d]])
    out$F[d] <- a$F[2]; out$p[d] <- a$`Pr(>F)`[2]
  }
  if (!is.null(valid) && nrow(valid) > 0) {
    out$R2val <- sapply(mods, r2_hors_echantillon, train = train, test = valid)
    out$RMSEval <- sapply(mods, rmse_hors_echantillon, test = valid)
  }
  out
}

# Validation croisée à k plis : chaque observation sert une fois de test.
validation_croisee <- function(donnees, graine, k = 10, dmax = DEGRE_MAX) {
  n <- nrow(donnees); k <- min(k, n)
  set.seed(graine + 2L)
  plis <- sample(rep(seq_len(k), length.out = n))
  t(sapply(seq_len(dmax), function(d) {
    pred <- numeric(n)
    for (f in seq_len(k)) {
      tr <- donnees[plis != f, ]
      if (nrow(tr) <= d + 1) { pred[plis == f] <- NA; next }
      pred[plis == f] <- predict(ajuster(tr, d), newdata = donnees[plis == f, ])
    }
    sse <- sum((donnees$y - pred)^2)
    c(degre = d, RMSEvc = sqrt(sse / n), R2vc = 1 - sse / sum((donnees$y - mean(donnees$y))^2))
  }))
}

# ── Prédiction ─────────────────────────────────────────────────────────────
predire <- function(mod, x0, niveau = 0.95) {
  nd <- data.frame(x1 = x0)
  ic <- predict(mod, newdata = nd, interval = "confidence", level = niveau)
  ip <- predict(mod, newdata = nd, interval = "prediction", level = niveau)
  data.frame(x = x0, fit = ic[, "fit"], ic_bas = ic[, "lwr"], ic_haut = ic[, "upr"],
             ip_bas = ip[, "lwr"], ip_haut = ip[, "upr"])
}

# ── Équation ajustée (LaTeX, virgule décimale) ─────────────────────────────
equation_tex <- function(mod, d = 3) {
  b <- coef(mod)
  tx <- function(v) gsub(",", "{,}", fmt_n(abs(v), d))
  eq <- paste0("\\widehat{Y} = ", if (b[1] < 0) "-" else "", tx(b[1]))
  for (k in seq_along(b)[-1]) {
    p <- k - 1
    eq <- paste0(eq, if (b[k] < 0) " - " else " + ", tx(b[k]), if (p == 1) "\\,X" else paste0("\\,X^{", p, "}"))
  }
  eq
}

# ── Scénarios des laboratoires du manuel ───────────────────────────────────
# (degré, β1…β5, n, xmin, xmax, erreur, graine)
LABOS <- list(
  "Laboratoire 1 — une droite suffit"           = list(degre = 1, b = c(0.7, 0, 0, 0, 0),     n = 150, x = c(-3, 3), erreur = 0.30, graine = 1101, ajuste = 1),
  "Laboratoire 2 — une courbure ignorée"        = list(degre = 2, b = c(0.4, 0.6, 0, 0, 0),   n = 120, x = c(-3, 3), erreur = 0.30, graine = 2202, ajuste = 1),
  "Laboratoire 3 — le piège du R² élevé"        = list(degre = 3, b = c(0.8, 0.15, 0.2, 0, 0), n = 180, x = c(-3, 3), erreur = 0.25, graine = 3303, ajuste = 1),
  "Laboratoire 4 — données plus ou moins informatives" = list(degre = 2, b = c(0.3, -0.5, 0, 0, 0), n = 150, x = c(-3, 3), erreur = 0.10, graine = 4404, ajuste = 2),
  "Laboratoire 5 — validation et surajustement" = list(degre = 2, b = c(0.4, 0.5, 0, 0, 0),   n = 80,  x = c(-3, 3), erreur = 0.55, graine = 5505, ajuste = 2),
  "Laboratoire 6 — interpolation et extrapolation" = list(degre = 3, b = c(0.5, -0.15, 0.2, 0, 0), n = 150, x = c(-3, 3), erreur = 0.35, graine = 6606, ajuste = 3),
  "Laboratoire 7 — vous êtes l'analyste"        = list(degre = 3, b = c(0.6, 0.25, -0.18, 0, 0), n = 100, x = c(-3, 3), erreur = 0.40, graine = 7707, ajuste = 1)
)
