
#' Compare la tendance relative du GAMM (poptrend) et des GLMM (periode complete
#' et periode recente), dans le style de la figure STOC
#'
#' @param data Dataframe (toutes especes, toutes annees)
#' @param mon_espece Code de l'espece
#' @param periode Vecteur c(annee_depart, annee_fin) ou NULL
#' @param n_annees_recentes Longueur (en annees) de la periode recente (10 = ex. 2014-2023)
#' @param n_sim Nombre de droites simulees pour representer l'incertitude de la pente
#' @param niveau Niveau des IC (0.95)
#' @param annee_points Afficher les estimations annuelles (TRUE/FALSE)
#' @param ylim Limites de l'axe Y, ex. c(0.5, 2) (NULL = automatique)
#' @return Un objet ggplot (ou NULL si le GAMM echoue)
#' @export
comparaison_gamm_glmm <- function(data, mon_espece, periode = NULL,
                                  n_annees_recentes = 10,
                                  n_sim = 100, niveau = 0.95,
                                  annee_points = TRUE, ylim = NULL) {
  
  col_full <- "#2E9AB8"   # bleu
  col_rec  <- "#E8445A"   # rouge
  col_nl   <- "#F0B94A"   # orange
  
  # 1. Donnees ---------------------------------------------------------------
  d <- data %>% dplyr::filter(espece == mon_espece)
  if (!is.null(periode)) {
    d <- d %>% dplyr::filter(annee >= periode[1], annee <= periode[2])
  }
  annee_min <- min(d$annee); annee_max <- max(d$annee)
  
  # 2. GAMM -------------------------------------------------------------------
  gamm <- gamm_poptrend(data = d, mon_espece = mon_espece, retourner_modele = TRUE)
  if (is.null(gamm)) { message("GAMM non ajuste pour : ", mon_espece); return(NULL) }
  x <- gamm$modele
  
  tf      <- x$trendFrame
  tAll    <- tf[[x$timeVar]]
  isGridP <- tf$isGridP
  bInt    <- which.min(isGridP)                 # meme reference que ggplot_trend
  t0      <- tAll[bInt]
  tDiv    <- as.numeric(tf$trend[bInt])
  
  g <- data.frame(t = tAll[isGridP], trend = tf$trend[isGridP] / tDiv)
  g <- g[order(g$t), ]
  
  if (!is.null(x$bootTrend)) {
    bDiv <- x$bootTrend[bInt, ]
    qs <- t(apply(x$bootTrend[isGridP, ], 1, function(r)
      quantile(r / bDiv, probs = c((1 - niveau) / 2, 1 - (1 - niveau) / 2), type = 1)))
    g$low <- qs[, 1]; g$upp <- qs[, 2]
    g <- g[order(tAll[isGridP]), ]
  }
  
  # 3. Fonction : tendance lineaire GLMM sur une periode ------------------------
  z <- stats::qnorm(1 - (1 - niveau) / 2)
  
  tendance_glmm <- function(a, b, couleur, nom) {
    dp  <- d %>% dplyr::filter(annee >= a, annee <= b)
    res <- zip_glmm_calcul_modele(data = dp, mon_espece = mon_espece,
                                  retourner_modele = TRUE)
    if (is.null(res)) { message("GLMM non ajuste sur ", a, "-", b); return(NULL) }
    
    m <- res$modele
    cf <- if (inherits(m, "glmerMod")) summary(m)$coefficients
    else summary(m)$coefficients$cond
    est  <- cf["annee", "Estimate"]
    se   <- cf["annee", "Std. Error"]
    pval <- cf["annee", ncol(cf)]
    sig  <- dplyr::case_when(pval < 0.001 ~ "***", pval < 0.01 ~ "**",
                             pval < 0.05 ~ "*", TRUE ~ "ns")
    
    # Ancrage : la droite a la meme moyenne (en log) que le GAMM sur la periode
    gp   <- g[g$t >= a & g$t <= b, ]
    base <- exp(mean(log(gp$trend)))
    tmid <- (a + b) / 2
    tt   <- seq(a, b, length.out = 100)
    
    centre <- data.frame(t = tt, y = base * exp(est * (tt - tmid)))
    set.seed(1)
    pentes <- stats::rnorm(n_sim, est, se)
    sims <- data.frame(
      t   = rep(tt, times = n_sim),
      y   = as.vector(outer(tt, pentes, function(t, p) base * exp(p * (t - tmid)))),
      sim = rep(seq_len(n_sim), each = length(tt))
    )
    
    duree <- b - a
    pct <- function(p) (exp(p * duree) - 1) * 100
    etiquette <- sprintf("Linear trend over %d - %d : %+.1f%% (%+.1f ; %+.1f%%)",
                         a, b, pct(est), pct(est - z * se), pct(est + z * se))
    centre$grp <- etiquette
    sims$grp   <- etiquette
    
    list(centre = centre, sims = sims, etiquette = etiquette, couleur = couleur,
         label_taux = data.frame(x = a, y = centre$y[1], txt = sprintf("%.3f", exp(est))),
         label_sig  = data.frame(x = b, y = centre$y[nrow(centre)], txt = sig))
  }
  
  a_rec <- max(annee_min, annee_max - n_annees_recentes + 1)
  tr_full <- tendance_glmm(annee_min, annee_max, col_full, "full")
  tr_rec  <- tendance_glmm(a_rec,     annee_max, col_rec,  "rec")
  tendances <- Filter(Negate(is.null), list(tr_full, tr_rec))
  if (length(tendances) == 0) { message("Aucun GLMM valide pour : ", mon_espece); return(NULL) }
  
  # 4. Estimations annuelles (annee en facteur, relatives a l'annee de reference) --
  pts <- NULL
  if (annee_points) {
    pts <- tryCatch({
      d2 <- d %>% dplyr::mutate(annee_f = factor(annee))
      m  <- glmmTMB::glmmTMB(
        valeur ~ annee_f + offset(log(ope_surface_calculee)) + pro_libelle + (1 | sta_id),
        data = d2, family = glmmTMB::nbinom2)
      cf <- glmmTMB::fixef(m)$cond
      annees <- sort(unique(d$annee))
      eff <- c(0, cf[grep("^annee_f", names(cf))])
      names(eff) <- annees
      ref <- annees[which.min(abs(annees - t0))]
      data.frame(t = annees, y = exp(eff - eff[as.character(ref)]))
    }, error = function(e) NULL)
  }
  
  # 5. Etiquettes de legende ----------------------------------------------------
  lab_nl  <- "Non-linear trend"
  lab_pts <- "Annual estimates"
  labs_tr <- vapply(tendances, function(t) t$etiquette, character(1))
  cols_tr <- vapply(tendances, function(t) t$couleur,  character(1))
  
  breaks <- c(labs_tr, lab_nl, if (!is.null(pts)) lab_pts)
  valeurs <- c(stats::setNames(cols_tr, labs_tr),
               stats::setNames(col_nl, lab_nl),
               if (!is.null(pts)) stats::setNames(col_nl, lab_pts))
  linetypes <- c(rep(1, length(labs_tr) + 1), if (!is.null(pts)) 0)
  shapes    <- c(rep(NA, length(labs_tr) + 1), if (!is.null(pts)) 18)
  
  # 6. Graphique ----------------------------------------------------------------
  p <- ggplot2::ggplot()
  
  if (!is.null(g$low)) {
    p <- p + ggplot2::geom_ribbon(data = g,
                                  ggplot2::aes(x = t, ymin = low, ymax = upp),
                                  fill = col_nl, alpha = 0.2)
  }
  
  p <- p + ggplot2::geom_hline(yintercept = 1, linetype = "dashed",
                               colour = "grey70", linewidth = 0.8)
  
  for (tr in tendances) {
    p <- p +
      ggplot2::geom_line(data = tr$sims,
                         ggplot2::aes(x = t, y = y, group = sim, colour = grp),
                         alpha = 0.12, linewidth = 0.6, show.legend = FALSE) +
      ggplot2::geom_line(data = tr$centre,
                         ggplot2::aes(x = t, y = y, colour = grp), linewidth = 0.9) +
      ggplot2::geom_text(data = tr$label_taux,
                         ggplot2::aes(x = x - 0.3, y = y, label = txt),
                         colour = tr$couleur, hjust = 1, vjust = -0.6, size = 6) +
      ggplot2::geom_text(data = tr$label_sig,
                         ggplot2::aes(x = x + 0.5, y = y, label = txt),
                         colour = tr$couleur, hjust = 0, size = 6)
  }
  
  p <- p + ggplot2::geom_line(data = g, ggplot2::aes(x = t, y = trend, colour = lab_nl),
                              linewidth = 0.9)
  
  if (!is.null(pts)) {
    p <- p + ggplot2::geom_point(data = pts, ggplot2::aes(x = t, y = y, colour = lab_pts),
                                 shape = 18, size = 2.5)
  }
  
  p <- p +
    ggplot2::scale_colour_manual(
      values = valeurs, breaks = breaks, name = NULL,
      guide = ggplot2::guide_legend(
        nrow = 2, byrow = FALSE,
        override.aes = list(linetype = linetypes, shape = shapes, alpha = 1))) +
    ggplot2::scale_x_continuous(breaks = annee_min:annee_max,
                                expand = ggplot2::expansion(add = c(1.5, 2.5))) +
    ggplot2::labs(title = mon_espece, x = "Year", y = "Relative abundance") +
    ggplot2::theme_bw(base_size = 14) +
    ggplot2::theme(
      legend.position  = "top",
      legend.justification = "left",
      legend.text      = ggplot2::element_text(size = 11),
      plot.title       = ggplot2::element_text(size = 18),
      axis.text.x      = ggplot2::element_text(angle = 45, hjust = 1),
      panel.grid.minor = ggplot2::element_blank()
    )
  
  if (!is.null(ylim)) p <- p + ggplot2::coord_cartesian(ylim = ylim)
  
  p
}




#' Compare graphiquement la tendance relative du GAMM (poptrend) et celle du GLMM
#' 
#' @param data Dataframe (toutes especes, toutes annees)
#' @param mon_espece Code de l'espece
#' @param periode Vecteur c(annee_depart, annee_fin) ou NULL pour toutes les annees
#' @param niveau Niveau de l'IC du GLMM (0.95 par defaut)
#' @param ymax Limite haute de l'axe Y (NULL = automatique)
#' @return Un objet ggplot (ou NULL si l'un des deux modeles echoue)
#' @export
#' # comparaison_gamm_glmm <- function(data, mon_espece, periode = NULL,#                                   niveau = 0.95, ymax = NULL) {#  
#   # 1. Meme jeu de donnees pour les deux modeles
#   d <- data %>% dplyr::filter(espece == mon_espece)
#   if (!is.null(periode)) {
#     d <- d %>% dplyr::filter(annee >= periode[1], annee <= periode[2])
#   }
#   
#   # 2. GAMM (poptrend) : on recupere le modele et le graphique
#   gamm <- gamm_poptrend(data = d, mon_espece = mon_espece, retourner_modele = TRUE)
#   if (is.null(gamm)) {
#     message("GAMM non ajuste pour l'espece : ", mon_espece)
#     return(NULL)
#   }
#   trend_obj <- gamm$modele
#   
#   # 3. GLMM : meilleur modele
#   glmm <- zip_glmm_calcul_modele(data = d, mon_espece = mon_espece,
#                                  retourner_modele = TRUE)
#   if (is.null(glmm)) {
#     message("GLMM non ajuste pour l'espece : ", mon_espece)
#     return(NULL)
#   }
#   mod <- glmm$modele
#   
#   # 4. Annee de reference : exactement la meme logique que ggplot_trend (baseline = NULL)
#   tGrid <- trend_obj$trendFrame[[trend_obj$timeVar]]
#   t0    <- tGrid[which.min(trend_obj$trendFrame$isGridP)]
#   
#   # 5. Pente de l'annee et IC (echelle log)
#   coefs <- if (inherits(mod, "glmerMod")) summary(mod)$coefficients
#   else summary(mod)$coefficients$cond
#   est <- coefs["annee", "Estimate"]
#   se  <- coefs["annee", "Std. Error"]
#   z   <- stats::qnorm(1 - (1 - niveau) / 2)
#   
#   # 6. Courbe relative du GLMM (=1 a t0)
#   grille <- data.frame(t = seq(min(d$annee), max(d$annee), length.out = 200))
#   grille$y   <- exp(est * (grille$t - t0))
#   grille$low <- exp((est - z * se) * (grille$t - t0))
#   grille$upp <- exp((est + z * se) * (grille$t - t0))
#   
#   # 7. Graphique GAMM + superposition du GLMM
#   etiquette <- "GLMM (tendance log-lineaire)"
#   
#   p <- ggplot_trend(trend_obj,
#                     alpha     = 0.05,
#                     ylab      = "Indice relatif (reference = 1)",
#                     xlab      = "Annee",
#                     trendCol  = "black",
#                     shadeCol  = "grey60",
#                     secDeriv  = TRUE,
#                     plotLines = FALSE) +
#     ggplot2::geom_ribbon(data = grille,
#                          ggplot2::aes(x = t, ymin = low, ymax = upp, fill = etiquette),
#                          alpha = 0.2, inherit.aes = FALSE) +
#     ggplot2::geom_line(data = grille,
#                        ggplot2::aes(x = t, y = y, colour = etiquette),
#                        linewidth = 1.1, linetype = "dashed", inherit.aes = FALSE) +
#     ggplot2::geom_hline(yintercept = 1, linetype = "dotted", colour = "grey40") +
#     ggplot2::scale_colour_manual(values = stats::setNames("firebrick", etiquette)) +
#     ggplot2::scale_fill_manual(values   = stats::setNames("firebrick", etiquette)) +
#     ggplot2::labs(
#       title    = paste0("Espece : ", mon_espece),
#       subtitle = paste0("GAMM : courbe noire (IC en gris) | GLMM (",
#                         glmm$resultats$family[1], ") : ",
#                         sprintf("%+.1f", (exp(est) - 1) * 100), " %/an"),
#       caption  = paste0("Indice = 1 en ", t0, " | IC GLMM a ", niveau * 100,
#                         " % (incertitude de la pente uniquement)"),
#       colour = NULL, fill = NULL
#     ) +
#     ggplot2::theme(legend.position = "bottom")
#   
#   if (!is.null(ymax)) {
#     p <- p + ggplot2::coord_cartesian(ylim = c(0, ymax))
#   }
#   
#   p
# }
