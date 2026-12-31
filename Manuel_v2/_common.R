# _common.R · chargé au début de chaque chapitre.
# R/moteur.R est une copie conforme du moteur de l'application. Les nombres,
# tableaux et figures R du manuel sont recalculés ici à partir des données.
suppressPackageStartupMessages(library(ggplot2))
source("R/moteur.R", encoding = "UTF-8")
knitr::opts_chunk$set(
  echo = FALSE, warning = FALSE, message = FALSE,
  dev = "ragg_png", dpi = 200, fig.align = "center"
)

# ---- Nombres : virgule décimale et vrai signe moins ------------------------
# Le facteur 1 + 1e-11 arrondit 2,175 à 2,18 malgré la représentation binaire.
v <- function(x, d = 3) sub("^-", "−", formatC(unname(x) * (1 + 1e-11), format = "f", digits = d, decimal.mark = ",", big.mark = "\u202f"))
sg <- function(x, d = 3) paste0(ifelse(unname(x) > 0, "+", ""), v(x, d))
pct <- function(x, d = 1) paste0(v(100 * x, d), "\u00a0%")
pval <- function(x) ifelse(x < .0001, "< 0,0001", v(x, 4))
profil <- function(x, d = 3, signe = FALSE) paste0("(", paste(if (signe) sg(x, d) else v(x, d), collapse = " | "), ")")
tableau <- function(z, align = NULL) knitr::kable(z, row.names = FALSE,
  align = if (is.null(align)) ifelse(vapply(z, function(x) is.character(x) && !any(grepl("[0-9]", x)), NA), "l", "r") else align)

# ---- Étude guidée ----------------------------------------------------------
donnees <- read.csv2("donnees/Etude_guidee.csv", fileEncoding = "UTF-8", check.names = FALSE)
analyser_etude <- function(d, type = "III") {
  g <- data.frame(factor(d[["Méthode"]], c("Exposé", "Exercices")), factor(d[["Rétroaction"]], c("Différée", "Immédiate")))
  names(g) <- c("Méthode", "Rétroaction")
  analyser(list(g = g, Y = as.matrix(d[c("Compréhension", "Rédaction")]), noms = names(g)), type)
}
etude <- analyser_etude(donnees)
# Moyenne d'une cellule : m("Exercices", "Immédiate") donne les deux notes.
m <- function(methode, retro, o = etude) o$M[o$cells$A == methode & o$cells$B == retro, ]
# Écarts simples
ecart_methode <- function(retro, o = etude) m("Exercices", retro, o) - m("Exposé", retro, o)
ecart_retro <- function(methode, o = etude) m(methode, "Immédiate", o) - m(methode, "Différée", o)

# ---- Graphiques ------------------------------------------------------------
bleu <- "#2F5C9E"; orange <- "#C8601F"; vert <- "#2C7A4B"; encre <- "#172d43"
couleurs_methode <- c(Exposé = bleu, Exercices = orange)   # comme dans l'application
virgule <- function(x) sub("^-", "−", format(x, decimal.mark = ",", trim = TRUE))
theme_manuel <- function(taille = 13) theme_minimal(base_size = taille) + theme(
  legend.position = "top", panel.spacing = unit(1.4, "lines"), panel.grid.minor = element_blank(),
  strip.text = element_text(face = "bold", size = rel(1.05), colour = encre),
  axis.title = element_text(colour = encre), axis.text = element_text(colour = "#34495e"))

# Les deux notes ont leurs propres couleurs, distinctes de celles des méthodes.
violet <- "#6B4C9A"
couleurs_note <- c(Compréhension = vert, Rédaction = violet)

# ---- Simulations des laboratoires ------------------------------------------
# Mêmes réglages et même graine que dans l'application : mêmes résultats.
amplitudes <- function(k, ...) {
  noms <- if (length(k) == 2) c("A", "B", "AB") else c("A", "B", "AB", "C", "AC", "BC", "ABC")
  x <- setNames(numeric(length(noms)), noms); a <- c(...); x[names(a)] <- a; x
}
echantillon <- function(k, n, rho = .3, a = NULL, graine = 2026, profil = "commun", ...)
  simuler(k, n, 2, rho, graine, amplitudes(k, a), profil, ...)
repeter <- function(k, n, B, rho = .3, a = NULL, graine = 2026, profil = "commun", ...)
  rejets(list(k = k, n = n, p = 2, rho = rho, graine = graine, intensites = amplitudes(k, a), profil = profil, ...), B)$sig
taux <- function(x) { b <- binom.test(sum(x), length(x)); list(n = sum(x), p = mean(x), inf = b$conf.int[1], sup = b$conf.int[2]) }
pil <- function(o, effet) { t <- o$tab[o$tab$Test == "Pillai" & o$tab$Effet == effet, ]; t }
