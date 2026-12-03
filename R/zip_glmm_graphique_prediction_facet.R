#' Panneau de graphiques (un par espece) : moyennes annuelles observees et
#' courbe predite du meilleur modele
#'
#' @param data Dataframe contenant les donnees (toutes especes, toutes annees)
#' @param periode Vecteur c(annee_depart, annee_fin)
#' @param especes Vecteur de codes especes (NULL = toutes les especes de la periode)
#' @param n_points Nombre de points de la grille de prediction
#' @param ncol Nombre de colonnes du facet_wrap
#' @return Un objet ggplot (ou NULL si aucun modele valide)
#' @export
zip_glmm_graphique_prediction_facet <- function(data,
                                                periode,
                                                especes  = NULL,
                                                n_points = 100,
                                                ncol     = 4) {
  
  # 1. Donnees de la periode
  data_periode <- data %>%
    dplyr::filter(annee >= periode[1], annee <= periode[2])
  
  if (is.null(especes)) {
    especes <- unique(data_periode$espece)
  }
  
  # 2. Calcul par espece : une liste de resultats (ou NULL)
  calcul_espece <- function(esp) {
    
    d <- data_periode %>% dplyr::filter(espece == esp)
    
    res <- zip_glmm_calcul_modele(data = data_periode, mon_espece = esp,
                                  retourner_modele = TRUE)
    if (is.null(res)) return(NULL)
    mod <- res$modele
    
    # Valeurs de reference (offset et protocole)
    surface_ref <- median(d$ope_surface_calculee, na.rm = TRUE)
    pro_ref     <- names(which.max(table(d$pro_libelle)))
    
    # Grille de prediction
    newdata <- data.frame(
      annee                = seq(min(d$annee), max(d$annee), length.out = n_points),
      ope_surface_calculee = surface_ref,
      pro_libelle          = pro_ref,
      sta_id               = d$sta_id[1]
    )
    
    pred <- tryCatch(
      predict(mod, newdata = newdata, type = "response",
              re.form = NA, se.fit = TRUE),
      error = function(e) NULL
    )
    if (is.null(pred)) return(NULL)
    
    newdata <- newdata %>%
      dplyr::mutate(
        espece      = esp,
        valeur_pred = pred$fit,
        ic_inf      = pmax(pred$fit - 1.96 * pred$se.fit, 0),
        ic_sup      = pred$fit + 1.96 * pred$se.fit
      )
    
    # Moyennes annuelles observees (standardisees a la surface de reference)
    obs_annee <- d %>%
      dplyr::mutate(valeur_std = valeur / ope_surface_calculee * surface_ref) %>%
      dplyr::group_by(annee) %>%
      dplyr::summarise(moy = mean(valeur_std),
                       se  = sd(valeur_std) / sqrt(dplyr::n()),
                       .groups = "drop") %>%
      dplyr::mutate(espece = esp,
                    se     = tidyr::replace_na(se, 0),
                    ic_inf = pmax(moy - 1.96 * se, 0),
                    ic_sup = moy + 1.96 * se)
    
    # Pente de l'annee lue dans le modele
    coefs <- summary(mod)$coefficients$cond
    est   <- coefs["annee", "Estimate"]
    pval  <- coefs["annee", ncol(coefs)]
    sig   <- dplyr::case_when(pval < 0.001 ~ "***", pval < 0.01 ~ "**",
                              pval < 0.05  ~ "*",   TRUE ~ "NS")
    
    infos <- data.frame(
      espece       = esp,
      family       = res$resultats$family[1],
      AIC          = res$resultats$AIC[1],
      tendance_pct = (exp(est) - 1) * 100,
      sig          = sig,
      surface_ref  = surface_ref
    )
    
    list(newdata = newdata, obs = obs_annee, infos = infos)
  }
  
  resultats <- purrr::map(especes, calcul_espece) %>%
    purrr::set_names(especes) %>%
    purrr::keep(~ !is.null(.))
  
  if (length(resultats) == 0) {
    message("Aucun modele valide sur la periode ", periode[1], "-", periode[2])
    return(NULL)
  }
  
  # 3. Empilement des resultats de toutes les especes
  newdata_all <- dplyr::bind_rows(purrr::map(resultats, "newdata"))
  obs_all     <- dplyr::bind_rows(purrr::map(resultats, "obs"))
  infos_all   <- dplyr::bind_rows(purrr::map(resultats, "infos"))
  
  # 4. Etiquette de panneau : espece + tendance + significativite
  infos_all <- infos_all %>%
    dplyr::mutate(
      etiquette = paste0(espece, "\n",
                         sprintf("%+.1f", tendance_pct), " %/an (", sig, ")")
    )
  
  ordre <- infos_all$etiquette
  ajouter_etiquette <- function(df) {
    df %>%
      dplyr::left_join(infos_all[, c("espece", "etiquette")], by = "espece") %>%
      dplyr::mutate(etiquette = factor(etiquette, levels = ordre))
  }
  newdata_all <- ajouter_etiquette(newdata_all)
  obs_all     <- ajouter_etiquette(obs_all)
  
  # 5. Graphique
  ggplot2::ggplot() +
    ggplot2::geom_ribbon(data = newdata_all,
                         ggplot2::aes(x = annee, ymin = ic_inf, ymax = ic_sup),
                         alpha = 0.2, fill = "steelblue") +
    ggplot2::geom_line(data = newdata_all,
                       ggplot2::aes(x = annee, y = valeur_pred),
                       linewidth = 1, colour = "steelblue4") +
    ggplot2::geom_errorbar(data = obs_all,
                           ggplot2::aes(x = annee, ymin = ic_inf, ymax = ic_sup),
                           width = 0.3, colour = "grey40") +
    ggplot2::geom_point(data = obs_all,
                        ggplot2::aes(x = annee, y = moy),
                        size = 1.5, colour = "grey15") +
    ggplot2::facet_wrap(~ etiquette, scales = "free_y", ncol = ncol) +
    ggplot2::scale_x_continuous(breaks = scales::pretty_breaks(n = 4)) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::labs(
      title   = paste0("Tendances par espece (", periode[1], "-", periode[2], ")"),
      x       = "Annee",
      y       = "Effectif moyen (standardise a la surface mediane de l'espece)",
      caption = "Points : moyenne annuelle observee (IC 95 %) | Courbe : meilleur modele (IC 95 %)"
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      strip.background = ggplot2::element_rect(fill = "grey92"),
      strip.text       = ggplot2::element_text(face = "bold", size = 8),
      panel.grid.minor = ggplot2::element_blank()
    )
}
