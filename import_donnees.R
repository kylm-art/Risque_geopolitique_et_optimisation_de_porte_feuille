# 1. Chargement des packages nécessaires
library(tidyverse)
library(tidyquant)
library(lubridate)
library(brvmr)

TAUX_EUR_XOF <- 655.957

# Période d'étude : après la crise ivoirienne de 2011 (années complètes)
DEBUT <- as.Date("2012-01-01")
FIN   <- as.Date("2025-12-31")
NB_ANNEES <- year(FIN) - year(DEBUT) + 1   # 14 ans

# ==============================================================================
# CAC 40 (Euronext Paris)
# ==============================================================================

tickers_cac40 <- c(
  "AC.PA", "AI.PA", "AIR.PA", "ALO.PA", "MT.PA", "CS.PA", "BNP.PA", "EN.PA",
  "CAP.PA", "CA.PA", "ACA.PA", "BN.PA", "DSY.PA", "EDEN.PA", "ENGI.PA",
  "EL.PA", "ERF.PA", "RMS.PA", "KER.PA", "LR.PA", "OR.PA", "MC.PA",
  "ML.PA", "ORA.PA", "RI.PA", "PUB.PA", "RNO.PA", "SAF.PA", "SGO.PA",
  "SAN.PA", "SU.PA", "GLE.PA", "STLAP.PA", "STMPA.PA", "TEP.PA", "HO.PA",
  "TTE.PA", "URW.PA", "VIE.PA", "DG.PA"
)

donnees_brutes_cac <- tq_get(
  x = tickers_cac40,
  get = "stock.prices",
  from = DEBUT,
  to = FIN
)

# Ajout variable : trading value (avec le cours de clôture, pas le cours ajusté
# des dividendes, qui sous-estime la liquidité des années anciennes)
table_cac40 <- donnees_brutes_cac %>%
  rename(ticker = symbol) %>%
  drop_na(adjusted, volume) %>%
  mutate(
    prix_ajuste_eur = adjusted,
    trading_value_eur = close * volume,
    marche = "CAC 40",
    devise = "EUR",
    annee = year(date)
  )

# Sélection des 10 actions survivantes (2012-2025) les plus liquides
tickers_survivants_cac <- table_cac40 %>%
  group_by(ticker) %>%
  summarise(
    nb_annees = n_distinct(annee),
    date_debut = min(date),
    .groups = "drop"
  ) %>%
  filter(nb_annees == NB_ANNEES, date_debut <= DEBUT + 14) %>%
  pull(ticker)

top10_tickers_cac <- table_cac40 %>%
  filter(ticker %in% tickers_survivants_cac) %>%
  group_by(ticker, annee) %>%
  summarise(tv_annuelle = sum(trading_value_eur, na.rm = TRUE), .groups = "drop") %>%
  group_by(ticker) %>%
  summarise(
    tv_min_annuelle = min(tv_annuelle),
    tv_mediane_annuelle = median(tv_annuelle),
    .groups = "drop"
  ) %>%
  arrange(desc(tv_min_annuelle)) %>%
  slice_head(n = 10) %>%
  pull(ticker)

# Table finale CAC 40 (toutes les colonnes conservées)
table_finale_cac40 <- table_cac40 %>%
  filter(ticker %in% top10_tickers_cac)

print(top10_tickers_cac)

# ==============================================================================
# KOSPI (Bourse de Séoul)
# ==============================================================================

tickers_kospi <- c(
  "005930.KS", "000660.KS", "005380.KS", "035420.KS", "000270.KS",
  "005490.KS", "105560.KS", "055550.KS", "068270.KS", "051910.KS",
  "006400.KS", "035720.KS", "028260.KS", "012330.KS", "066570.KS",
  "003550.KS", "032830.KS", "015760.KS", "034730.KS", "096770.KS",
  "086790.KS", "017670.KS", "030200.KS", "010130.KS", "009150.KS",
  "011200.KS", "033780.KS", "000810.KS", "018260.KS", "003490.KS"
)

donnees_brutes_kospi <- tq_get(
  x = tickers_kospi,
  get = "stock.prices",
  from = DEBUT,
  to = FIN
)

taux_eur_krw <- tq_get(
  x = "EURKRW=X",
  get = "stock.prices",
  from = DEBUT,
  to = FIN
) %>%
  select(date, eur_krw = adjusted) %>%
  drop_na(eur_krw)

# Conversion en EUR
table_kospi <- donnees_brutes_kospi %>%
  rename(ticker = symbol) %>%
  drop_na(adjusted, volume) %>%
  left_join(taux_eur_krw, by = "date") %>%
  arrange(ticker, date) %>%
  group_by(ticker) %>%
  fill(eur_krw, .direction = "downup") %>%
  ungroup() %>%
  mutate(
    prix_ajuste_eur = adjusted / eur_krw,
    trading_value_eur = close / eur_krw * volume,   # clôture, pas le cours ajusté
    marche = "KOSPI",
    devise = "EUR",
    annee = year(date)
  )

# Sélection des 10 actions survivantes (2012-2025) les plus liquides
tickers_survivants_kospi <- table_kospi %>%
  group_by(ticker) %>%
  summarise(
    nb_annees = n_distinct(annee),
    date_debut = min(date),
    .groups = "drop"
  ) %>%
  filter(nb_annees == NB_ANNEES, date_debut <= DEBUT + 14) %>%
  pull(ticker)

top10_tickers_kospi <- table_kospi %>%
  filter(ticker %in% tickers_survivants_kospi) %>%
  group_by(ticker, annee) %>%
  summarise(tv_annuelle = sum(trading_value_eur, na.rm = TRUE), .groups = "drop") %>%
  group_by(ticker) %>%
  summarise(
    tv_min_annuelle = min(tv_annuelle),
    tv_mediane_annuelle = median(tv_annuelle),
    .groups = "drop"
  ) %>%
  arrange(desc(tv_min_annuelle)) %>%
  slice_head(n = 10) %>%
  pull(ticker)

# Table finale KOSPI (toutes les colonnes conservées)
table_finale_kospi <- table_kospi %>%
  filter(ticker %in% top10_tickers_kospi)

print(top10_tickers_kospi)

# ==============================================================================
# BRVM (Afrique de l'Ouest)
# ==============================================================================

tickers_brvm <- brvm_actions() %>%
  pull(ticker)

donnees_brutes_brvm <- map_dfr(tickers_brvm, function(tk) {
  tryCatch({
    df <- brvm_cours(ticker = tk, depuis = as.character(DEBUT))
    df$ticker <- tk
    return(df)
  }, error = function(e) return(NULL))
})

# conversion en EUR
table_brvm <- donnees_brutes_brvm %>%
  mutate(
    date = as.Date(date),
    cloture = as.numeric(cloture),
    volume = replace_na(as.numeric(volume_titres), 0),  # volume manquant (ex. 07/11/2025) -> 0
    volume_fcfa = as.numeric(volume_fcfa),
    prix_ajuste_eur = cloture / TAUX_EUR_XOF,
    trading_value_eur = volume_fcfa / TAUX_EUR_XOF,
    marche = "BRVM",
    devise = "EUR",
    annee = year(date)
  ) %>%
  filter(
    date >= DEBUT,
    date <= FIN,
    !is.na(prix_ajuste_eur),
    prix_ajuste_eur > 0
  ) %>%
  distinct(ticker, date, .keep_all = TRUE)

# Sélection des actions présentes sur toute la période, avec peu de trous :
#  - cotée dès le début et jusqu'à la fin de la période ;
#  - pire année : cotée au moins 75 % des séances de la BRVM ;
#  - jamais plus de 30 jours sans cotation.
seances_par_an <- table_brvm %>%            # séances = jours où au moins une action est cotée
  distinct(date, annee) %>%
  count(annee, name = "nb_seances")

presence_brvm <- table_brvm %>%
  count(ticker, annee, name = "jours_cotes") %>%
  complete(ticker, annee = seances_par_an$annee, fill = list(jours_cotes = 0)) %>%
  left_join(seances_par_an, by = "annee") %>%
  group_by(ticker) %>%
  summarise(presence_min = min(jours_cotes / nb_seances), .groups = "drop")

tickers_survivants_brvm <- table_brvm %>%
  arrange(ticker, date) %>%
  group_by(ticker) %>%
  summarise(
    date_debut = min(date),
    date_fin = max(date),
    ecart_max = max(as.numeric(diff(date)), 0),
    .groups = "drop"
  ) %>%
  left_join(presence_brvm, by = "ticker") %>%
  filter(
    date_debut <= DEBUT + 14,
    date_fin >= FIN - 14,
    presence_min >= 0.75,
    ecart_max <= 30
  ) %>%
  pull(ticker)

cat("Actions BRVM éligibles :", length(tickers_survivants_brvm), "\n")  # doit être >= 10

top10_tickers_brvm <- table_brvm %>%
  filter(ticker %in% tickers_survivants_brvm) %>%
  group_by(ticker, annee) %>%
  summarise(tv_annuelle = sum(trading_value_eur, na.rm = TRUE), .groups = "drop") %>%
  group_by(ticker) %>%
  summarise(
    tv_min_annuelle = min(tv_annuelle),
    tv_mediane_annuelle = median(tv_annuelle),
    .groups = "drop"
  ) %>%
  arrange(desc(tv_min_annuelle)) %>%
  slice_head(n = 10) %>%
  pull(ticker)

brvm_actions() %>%
  filter(ticker %in% top10_tickers_brvm) %>%
  select(ticker, nom, secteur) %>%
  print()

# Table finale BRVM (toutes les colonnes conservées)
table_finale_brvm <- table_brvm %>%
  filter(ticker %in% top10_tickers_brvm)

# ==============================================================================
# FUSION GLOBALE ET HARMONISATION HEBDOMADAIRE (TOUTES VARIABLES)
# ==============================================================================

# Harmonisation des colonnes  entre Yahoo Finance (CAC/KOSPI) et brvmr (BRVM)
# tout en conservant 100 % des colonnes spécifiques à chaque marché
cac40_harm <- table_finale_cac40 %>%
  rename(
    ouverture = open,
    plus_haut = high,
    plus_bas  = low,
    cloture   = close
  )

kospi_harm <- table_finale_kospi %>%
  rename(
    ouverture = open,
    plus_haut = high,
    plus_bas  = low,
    cloture   = close
  )

# Note : la BRVM possède déjà ouverture, plus_haut, plus_bas, cloture,
# plus volume_titres, volume_fcfa et variation_pct
brvm_harm <- table_finale_brvm

# Fusion quotidienne (conserve l'union complète de toutes les colonnes)
table_globale_quotidienne <- bind_rows(
  cac40_harm,
  kospi_harm,
  brvm_harm
)

# Passage en fréquence hebdomadaire (vendredi) en conservant toutes les variables
table_hebdo_brute <- table_globale_quotidienne %>%
  distinct(ticker, date, .keep_all = TRUE) %>%
  arrange(ticker, date) %>%
  mutate(semaine = ceiling_date(date, unit = "week", week_start = 1) - days(3)) %>%
  group_by(ticker, marche, devise, date = semaine) %>%
  summarise(
    # Variables harmonisées principales (en EUR)
    prix_ajuste_eur   = last(prix_ajuste_eur),
    trading_value_eur = sum(trading_value_eur, na.rm = TRUE),
    volume            = sum(volume, na.rm = TRUE),
    
    # Cours OHLC en devise locale d'origine
    ouverture         = first(ouverture),
    plus_haut         = max(plus_haut, na.rm = TRUE),
    plus_bas          = min(plus_bas, na.rm = TRUE),
    cloture           = last(cloture),
    
    # Variables spécifiques Yahoo Finance (CAC 40 & KOSPI)
    adjusted_local    = last(adjusted),
    eur_krw           = last(eur_krw),
    
    # Variables spécifiques BRVM
    volume_titres     = sum(volume_titres, na.rm = TRUE),
    volume_fcfa       = sum(volume_fcfa, na.rm = TRUE),
    variation_pct_sem = ((last(cloture) - first(ouverture)) / first(ouverture)) * 100,
    
    .groups = "drop"
  ) %>%
  # Nettoyage des -Inf / Inf générés par max/min si toute une semaine est NA
  mutate(
    plus_haut = ifelse(is.infinite(plus_haut), NA_real_, plus_haut),
    plus_bas  = ifelse(is.infinite(plus_bas), NA_real_, plus_bas)
  )

# Complétion de la grille (30 actions x toutes les semaines) + LOCF sur les prix
table_globale_hebdo <- table_hebdo_brute %>%
  complete(nesting(ticker, marche, devise), date) %>%
  arrange(ticker, date) %>%
  group_by(ticker) %>%
  # Reporte le dernier prix connu lors des semaines de fermeture d'un marché
  fill(prix_ajuste_eur, cloture, adjusted_local, eur_krw, .direction = "downup") %>%
  ungroup() %>%
  # Lors d'une semaine fermée : ouverture/haut/bas = clôture précédente, volumes = 0
  mutate(
    ouverture         = coalesce(ouverture, cloture),
    plus_haut         = coalesce(plus_haut, cloture),
    plus_bas          = coalesce(plus_bas, cloture),
    volume            = replace_na(volume, 0),
    trading_value_eur = replace_na(trading_value_eur, 0),
    volume_titres     = if_else(marche == "BRVM", replace_na(volume_titres, 0), NA_real_),
    volume_fcfa       = if_else(marche == "BRVM", replace_na(volume_fcfa, 0), NA_real_),
    adjusted_local    = if_else(marche == "BRVM", NA_real_, adjusted_local),
    eur_krw           = if_else(marche == "KOSPI", eur_krw, NA_real_)
  ) %>%
  filter(date <= FIN)

# Vérification des colonnes et de l'équilibre entre marchés
glimpse(table_globale_hebdo)

table_globale_hebdo %>%
  group_by(marche) %>%
  summarise(
    nb_actions  = n_distinct(ticker),
    nb_semaines = n_distinct(date),
    date_min    = min(date),
    date_max    = max(date),
    .groups = "drop"
  )
names(table_finale_cac40)
names(table_finale_kospi)
names(table_finale_brvm)
