#' Représenter les valeurs observées et prédites du meilleur modèle pour une espèce
#'
#' @param data Dataframe contenant les données (toutes espèces, toutes années)
#' @param mon_espece Code de l'espèce
#' @param periode Vecteur c(annee_depart, annee_fin)
#' @param n_points Nombre de points de la grille de prédiction
#' @return Un objet ggplot (ou NULL si aucun modèle valide)
#' @export

zip_glmm_graphique_prediction <- function(data, mon_espece, periode,
                                          n_points = 100,
                                          afficher_brut = FALSE,
                                          ymax = NULL) {
  
  # 1. Données de l'espèce sur la période
  d <- data %>%
    dplyr::filter(espece == mon_espece,
                  annee >= periode[1], annee <= periode[2])
  
  # 2. Meilleur modèle
  res <- zip_glmm_calcul_modele(data = d, mon_espece = mon_espece,
                                retourner_modele = TRUE)
  if (is.null(res)) {
    message("Aucun modele valide pour l'espece : ", mon_espece)
    return(NULL)
  }
  mod <- res$modele
  
  # 3. Valeurs de référence (offset et protocole)
  surface_ref <- median(d$ope_surface_calculee, na.rm = TRUE)
  pro_ref     <- names(which.max(table(d$pro_libelle)))
  
  # 4. Grille de prédiction
  newdata <- data.frame(
    annee                = seq(min(d$annee), max(d$annee), length.out = n_points),
    ope_surface_calculee = surface_ref,
    pro_libelle          = pro_ref,
    sta_id               = d$sta_id[1]
  )
  
  # 5. Prédictions population-level avec IC
  pred <- predict(mod, newdata = newdata, type = "response",
                  re.form = NA, se.fit = TRUE)
  newdata$valeur_pred <- pred$fit
  newdata$ic_inf      <- pmax(pred$fit - 1.96 * pred$se.fit, 0)
  newdata$ic_sup      <- pred$fit + 1.96 * pred$se.fit
  
  # 6. Observations standardisées à la surface de référence
  d <- d %>%
    dplyr::mutate(valeur_std = valeur / ope_surface_calculee * surface_ref)
  
  # 7. Moyenne annuelle des observations avec IC 95 %
  obs_annee <- d %>%
    dplyr::group_by(annee) %>%
    dplyr::summarise(moy = mean(valeur_std),
                     se  = sd(valeur_std) / sqrt(dplyr::n()),
                     .groups = "drop") %>%
    dplyr::mutate(se     = tidyr::replace_na(se, 0),
                  ic_inf = pmax(moy - 1.96 * se, 0),
                  ic_sup = moy + 1.96 * se)
  
  # 8. Pente de l'année lue directement dans le modèle
  coefs <- summary(mod)$coefficients$cond
  est   <- coefs["annee", "Estimate"]
  pval  <- coefs["annee", ncol(coefs)]
  sig   <- dplyr::case_when(pval < 0.001 ~ "***", pval < 0.01 ~ "**",
                            pval < 0.05 ~ "*", TRUE ~ "NS")
  tendance_pct <- (exp(est) - 1) * 100
  
  sous_titre <- paste0(
    "Modele : ", res$resultats$family[1],
    " | tendance : ", sprintf("%+.1f", tendance_pct), " %/an (", sig, ")",
    " | AIC : ", round(res$resultats$AIC[1], 1)
  )
  
  # 9. Limite de l'axe Y (zoom sans suppression de données)
  if (is.null(ymax)) {
    ymax <- max(obs_annee$moy, newdata$ic_sup, na.rm = TRUE) * 1.3
  }
  
  # 10. Graphique
  p <- ggplot2::ggplot()
  
  if (afficher_brut) {
    p <- p + ggplot2::geom_jitter(data = d,
                                  ggplot2::aes(x = annee, y = valeur_std),
                                  width = 0.2, height = 0,
                                  alpha = 0.08, size = 0.8, colour = "grey50")
  }
  
  p <- p +
    ggplot2::geom_ribbon(data = newdata,
                         ggplot2::aes(x = annee, ymin = ic_inf, ymax = ic_sup),
                         alpha = 0.2, fill = "steelblue") +
    ggplot2::geom_line(data = newdata,
                       ggplot2::aes(x = annee, y = valeur_pred),
                       linewidth = 1.2, colour = "steelblue4") +
    ggplot2::geom_errorbar(data = obs_annee,
                           ggplot2::aes(x = annee, ymin = ic_inf, ymax = ic_sup),
                           width = 0.25, colour = "grey30") +
    ggplot2::geom_point(data = obs_annee,
                        ggplot2::aes(x = annee, y = moy),
                        size = 2.5, colour = "grey15") +
    ggplot2::coord_cartesian(ylim = c(0, ymax)) +
    ggplot2::scale_x_continuous(breaks = scales::pretty_breaks(n = 8)) +
    ggplot2::labs(
      title    = paste0("Espece : ", mon_espece,
                        " (", periode[1], "-", periode[2], ")"),
      subtitle = sous_titre,
      x = "Annee",
      y = paste0("Effectif moyen (standardise a ",
                 round(surface_ref, 1), " m2)"),
      caption  = "Points : moyenne annuelle observee (IC 95 %) | Courbe : modele (IC 95 %)"
    ) +
    ggplot2::theme_classic()
  
  p
}
