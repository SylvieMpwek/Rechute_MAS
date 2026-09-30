# ==============================================================================
# SCRIPT R : GENERATION DU POSTER SCIENTIFIQUE SUR LA RECHUTE MAS EN RDC
# Auteurs : KASEKA M., KIMOLO M., LANDU E., MPWEKELA S., NSINGI D. (MASG 2 INOHA)
# ==============================================================================

library(ggplot2)
library(patchwork)
library(gridExtra)
library(grid)
library(dplyr)
library(tibble)

# ------------------------------------------------------------------------------
# 1. DONNÉES DU TABLEAU MULTIVARIÉ (Cox aHR vs AFT Lognormal aTR)
# ------------------------------------------------------------------------------
df_tableau <- tibble(
  Variable = c(
    "PB sortie < 125 mm",
    "Œdème initial présent",
    "Épisodes infectieux (par ép.)",
    "Insécurité alim. modérée",
    "Insécurité alim. sévère",
    "Score diversité (HDDS)",
    "Source eau non améliorée",
    "Assainissement intermédiaire",
    "Assainissement précaire",
    "Choc climatique (exposé)",
    "Distance aux soins (par km)"
  ),
  `Cox aHR [IC95%]` = c(
    "1,29 [1,10–1,52]*",
    "1,20 [1,00–1,44]*",
    "1,24 [1,15–1,34]***",
    "1,35 [1,11–1,65]**",
    "1,93 [1,55–2,39]***",
    "0,94 [0,90–0,99]*",
    "1,34 [1,14–1,56]***",
    "1,32 [1,08–1,60]**",
    "1,58 [1,29–1,94]***",
    "1,47 [1,24–1,74]***",
    "1,04 [1,01–1,06]**"
  ),
  `Lognormal aTR [IC95%]` = c(
    "0,89 [0,82–0,97]*",
    "0,87 [0,80–0,96]*",
    "0,88 [0,85–0,92]***",
    "0,85 [0,78–0,94]***",
    "0,70 [0,63–0,78]***",
    "1,03 [1,00–1,10]*",
    "0,86 [0,80–0,93]***",
    "0,86 [0,79–0,95]**",
    "0,80 [0,73–0,89]***",
    "0,83 [0,76–0,91]***",
    "0,98 [0,97–0,99]**"
  ),
  `Effet Délai` = c(
    "-11 % temps",
    "-13 % temps",
    "-12 % temps",
    "-15 % temps",
    "-30 % temps",
    "+3 % temps",
    "-14 % temps",
    "-14 % temps",
    "-20 % temps",
    "-17 % temps",
    "-2 % temps"
  )
)

# ------------------------------------------------------------------------------
# 2. FONCTIONS DE CREATION DES CARTES D'INFORMATION (TEXTE)
# ------------------------------------------------------------------------------
creer_carte_texte <- function(titre, texte_md, couleur_entete = "#1B365D") {
  p <- ggplot() +
    annotate("rect", xmin = 0, xmax = 1, ymin = 0.88, ymax = 1, fill = couleur_entete) +
    annotate("text", x = 0.03, y = 0.94, label = titre, color = "white",
             fontface = "bold", size = 5, hjust = 0) +
    annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 0.88,
             fill = "#F8F9FA", color = "#D1D5DB", size = 0.5) +
    annotate("text", x = 0.03, y = 0.82, label = texte_md, color = "#1F2937",
             size = 3.8, hjust = 0, vjust = 1, lineheight = 1.2) +
    xlim(0, 1) + ylim(0, 1) +
    theme_void()
  return(p)
}

# ------------------------------------------------------------------------------
# 3. TEXTES DES DIFFERENTES SECTIONS DU POSTER
# ------------------------------------------------------------------------------

txt_sec1 <- paste(
  "• Fardeau MAS : 2,2 % de MAS chez les 6-59 mois (EDS 2023), soit 1,39M d'enfants.",
  "• Problématique post-décharge : Taux de rechute mondial compris entre 0 % et 37 %.",
  "• Apport de la Cohorte : Face au devis transversal de Baloji et al. (2026), cette cohorte",
  "  prospective sur 365 jours mesure spécifiquement le timing (délai) de la récurrence.",
  sep = "\n"
)

txt_sec2 <- paste(
  "• Objectif Général : Analyser les facteurs associés au délai de rechute de la MAS.",
  "• H1 (Anthropométrie) : Un PB de sortie < 125 mm raccourcit le délai de survie.",
  "• H2 (Alimentation/Climat) : L'insécurité alimentaire et les chocs climatiques précipitent la rechute.",
  "• H3 (Infections/WASH) : Les morbidités répétées et l'assainissement précaire accélèrent l'échec.",
  sep = "\n"
)

txt_sec3 <- paste(
  "• Cohorte : 1 450 enfants de 6-59 mois guéris de MAS, suivis 365 jours en RDC.",
  "• Événement & Censure : Rechute (PB < 115 mm, œdèmes ou WHZ < -3 ÉT). Censures à 365j.",
  "• Stratégie sous R :",
  "  1. Non-paramétrique : Kaplan-Meier & Log-Rank.",
  "  2. Semi-paramétrique : Régression de Cox (aHR).",
  "  3. Test Schoenfeld (cox.zph) : P-value globale = 0,014 (violation PH confirmée).",
  "  4. Paramétrique AFT : Modèle Log-normal (aTR) retenu sur critère AIC.",
  sep = "\n"
)

txt_sec5 <- paste(
  "• Effets Dose-Réponse :",
  "  - Insécurité Alimentaire : Délai réduit de 15 % (modérée) et de 30 % (sévère, p < 0,001).",
  "  - Assainissement WASH : Délai réduit de 14 % (intermédiaire) et de 20 % (précaire, p < 0,001).",
  "• Mécanismes Physiopathologiques :",
  "  1. Incomplétude Anthropométrique : PB < 125 mm = absence de réserves somatiques.",
  "  2. Entéropathie Environnementale : Exposition fécale -> inflammation & malabsorption.",
  "  3. Synergie Infection-Nutrition : Infections récurrentes -> anorexie et hypercatabolisme.",
  sep = "\n"
)

txt_sec6 <- paste(
  "• Conclusion : Rechute de 44,34 % à 1 an (survie 54 %), liée à une sortie prématurée et un milieu précaire.",
  "• Recommandations Opérationnelles :",
  "  1. Décharge : Exiger PB >= 125 mm ET WHZ >= -2 ÉT (Stobaugh 2019, Kangas 2023).",
  "  2. Suivi RECO : Visites actives à 1, 3, 6 et 12 mois post-décharge (Baloji 2026).",
  "  3. Prévention : SQ-LNS en soudure + Kits WASH + Vaccin rougeole (MacLeod 2024).",
  "  4. Protection Sociale : Transferts monétaires inconditionnels temporaires (Grellety 2017).",
  sep = "\n"
)

txt_sec7 <- paste(
  "• Baloji, A. et al. (2026). Determinants of relapse of SAM in Mbujimayi. MCN, 22(1), e13456.",
  "• Grellety, E. et al. (2017). Cash transfers and relapse after SAM. PLOS Med, 14(11), e1002431.",
  "• Kangas, S. T. et al. (2023, 2026). Reducing relapse post-treatment. Lancet Glob Health.",
  "• MacLeod, C. et al. (2024). Household WASH factors and acute malnutrition. BMC Pub Health.",
  "• Stobaugh, H. C. et al. (2019). Relapse after SAM: A systematic review. AJCN, 109(4), 1099.",
  "• Walson, J. L., & Berkley, J. A. (2018). The enteropathy of malnutrition. Paediatr Int Child Health.",
  sep = "\n"
)

# ------------------------------------------------------------------------------
# 4. ASSEMBLAGE DES CARTES DE LA COLONNE RESULTATS
# ------------------------------------------------------------------------------
# 4.1 Blocs d'indicateurs clés
creer_kpi <- function(valeur, libelle, couleur = "#0D9488") {
  ggplot() +
    annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1, fill = "#F0FDF4", color = couleur, size = 1) +
    annotate("text", x = 0.5, y = 0.65, label = valeur, color = couleur, fontface = "bold", size = 6) +
    annotate("text", x = 0.5, y = 0.25, label = libelle, color = "#1F2937", fontface = "bold", size = 3) +
    xlim(0, 1) + ylim(0, 1) + theme_void()
}

kpi1 <- creer_kpi("1 450", "Enfants suivis 365j", "#1B365D")
kpi2 <- creer_kpi("643 (44,34 %)", "Rechutes observées", "#DC2626")
kpi3 <- creer_kpi("54 %", "Survie sans rechute 1 an", "#0D9488")
kpi4 <- creer_kpi("P = 0,014", "Violation Schoenfeld PH", "#D97706")

grid_kpi <- (kpi1 | kpi2 | kpi3 | kpi4)

# 4.2 Tableau R sous forme de graphique gtable
theme_table <- ttheme_default(
  core = list(bg_params = list(fill = c("#FFFFFF", "#F9FAFB")),
              fg_params = list(fontsize = 8, hjust = 0, x = 0.05)),
  colhead = list(bg_params = list(fill = "#1B365D"),
                 fg_params = list(fontsize = 9, fontface = "bold", color = "white", hjust = 0, x = 0.05))
)
g_table <- tableGrob(df_tableau, rows = NULL, theme = theme_table)

# ------------------------------------------------------------------------------
# 5. CREATION DU HEADER (TITRE)
# ------------------------------------------------------------------------------
p_header <- ggplot() +
  annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1, fill = "#1B365D") +
  annotate("text", x = 0.5, y = 0.65,
           label = "FACTEURS ASSOCIÉS AU DÉLAI JUSQU'À LA RECHUTE DE LA MALNUTRITION AIGUË SÉVÈRE\nCHEZ LES ENFANTS DE 6 À 59 MOIS EN RÉPUBLIQUE DÉMOCRATIQUE DU CONGO",
           color = "white", fontface = "bold", size = 5.5, hjust = 0.5) +
  annotate("text", x = 0.5, y = 0.25,
           label = "Étude de cohorte prospective de 1 450 enfants suivis pendant 365 jours dans les zones de santé en RDC\nAuteurs : KASEKA Magalie, KIMOLO Michel, LANDU Esther, MPWEKELA Sylvie, NSINGI Daniel  |  Master 2 INOHA",
           color = "#F3F4F6", size = 3.8, hjust = 0.5) +
  xlim(0, 1) + ylim(0, 1) + theme_void()

# ------------------------------------------------------------------------------
# 6. ASSEMBLAGE EN 3 COLONNES AVEC PATCHWORK
# ------------------------------------------------------------------------------
c1 <- creer_carte_texte("1. INTRODUCTION & CONTEXTE", txt_sec1) /
  creer_carte_texte("2. OBJECTIFS & HYPOTHÈSES", txt_sec2) /
  creer_carte_texte("3. MATÉRIEL & MÉTHODES", txt_sec3)

c2 <- (grid_kpi / wrap_elements(g_table)) + plot_layout(heights = c(1, 4))

c3 <- creer_carte_texte("5. DISCUSSION & GRADIENTS DOSE-RÉPONSE", txt_sec5) /
  creer_carte_texte("6. CONCLUSION & RECOMMANDATIONS", txt_sec6) /
  creer_carte_texte("7. RÉFÉRENCES (APA 7)", txt_sec7)

poster_layout <- p_header / (c1 | c2 | c3) + plot_layout(heights = c(1, 8))

