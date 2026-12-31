# ===========================================================================
# _common.R — réglages et objets partagés par tous les chapitres du manuel.
#
# Chaque chapitre le charge au début : source("_common.R").
# Les calculs viennent de _moteur.R, copie du moteur de l'application
# (global.R) : avec les mêmes réglages et la même graine, on obtient
# exactement les nombres affichés par RegPoly.
# ===========================================================================

suppressPackageStartupMessages(library(ggplot2))
source("_moteur.R", encoding = "UTF-8")

knitr::opts_chunk$set(
  echo = FALSE, message = FALSE, warning = FALSE,
  fig.align = "center", out.width = "85%", fig.width = 7.5, fig.height = 4,
  dpi = 200,
  dev = "ragg_png"     # ragg pour tous les formats : σ, −, ² s'écrivent correctement
)

# ── Raccourcis pour le texte ────────────────────────────────────────────────
nb  <- function(x, d = 3) fmt_n(x, d)                                  # 0,917
nbm <- function(x, d = 3) gsub(" ", "\\\\,", gsub(",", "{,}", sub("−", "-", fmt_n(x, d))))  # dans $…$
pv  <- function(p) if (p < 0.001) "< 0,001" else fmt_n(p, 3)
pvm <- function(p) if (p < 0.001) "< 0{,}001" else paste0("= ", nbm(p, 3))

# Charger un scénario de laboratoire (même définition que l'application)
scenario <- function(nom, n = NULL, erreur = NULL, x = NULL, graine = NULL) {
  L <- LABOS[[nom]]
  if (!is.null(n)) L$n <- n; if (!is.null(erreur)) L$erreur <- erreur
  if (!is.null(x)) L$x <- x; if (!is.null(graine)) L$graine <- graine
  b <- coefs_population(L$degre, L$b[1], L$b[2], L$b[3], L$b[4], L$b[5])
  d <- generer_donnees(L$n, b, L$erreur, L$x[1], L$x[2], L$graine)
  v <- partition(L$n, L$graine)
  list(L = L, b = b, d = d, v = v, sigma = attr(d, "sigma"),
       cmp = comparer_degres(d), cmp_val = comparer_degres(d[!v, ], valid = d[v, ]),
       vc = validation_croisee(d, L$graine))
}
LAB <- names(LABOS)

# ── Fil rouge : le scénario du laboratoire 2 ───────────────────────────────
# Population quadratique f(X) = 0,4 X + 0,6 X², n = 120, X ∈ [−3 ; 3],
# erreur 0,30, graine 2202.
FR <- scenario(LAB[2])
fr_d <- FR$d; fr_cmp <- FR$cmp
fr_m1 <- ajuster(fr_d, 1); fr_m2 <- ajuster(fr_d, 2); fr_m3 <- ajuster(fr_d, 3)

# ── Thème graphique ─────────────────────────────────────────────────────────
BLEU <- "#123c69"; SARCELLE <- "#1d6f77"; ROUGE <- "#c0392b"; OR <- "#d7922a"; GRIS <- "#7f8c8d"; VERT <- "#27ae60"
COUL_DEG <- c("1" = "#d7922a", "2" = "#c0392b", "3" = "#2471a3", "4" = "#7d3c98", "5" = "#1d6f77")
theme_set(theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        plot.title = element_text(face = "bold", size = 12), strip.text = element_text(face = "bold")))
virgule <- function(x) vapply(x, function(v) if (is.na(v)) NA_character_ else
  sub("^-", "−", trimws(formatC(v, format = "fg", digits = 4, decimal.mark = ",", big.mark = " "))), character(1))
pourcent <- function(x) paste0(virgule(100 * x), " %")
