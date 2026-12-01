library(data.table)

chemin <- "~/TBS/Projects/Study OS — MSc AI & Business Analytics/02_Projets/R Programming for Business - Groupe/Datasets/B_CFPB_Plaintes_Banque_USA/"
list.files(chemin)          

cfpb <- fread(paste0(chemin, "cfpb_complaints_checking_creditcard_2023-2026.csv"))
dim(cfpb)
census <- fread(paste0(chemin, "census_state_population_2020-2025.csv"))
dim(census)

str(cfpb)
head(cfpb)
class(cfpb[["Date received"]])
sum(cfpb$"Company public response" == "")
sum(cfpb[["State"]] == "")
# 1. Regarder les valeurs possibles
cfpb[, .N, by = `Company response to consumer`]

# 2. Créer la variable
cfpb[, reparation_monetaire := fcase(
  `Company response to consumer` == "Closed with monetary relief", TRUE,
  `Company response to consumer` %in% c("Closed with explanation",
                                        "Closed with non-monetary relief"), FALSE
)]

# 3. Vérifier avec un tableau croisé
cfpb[, .N, by = .(`Company response to consumer`, reparation_monetaire)]

# 4. Taux de réparation
mean(cfpb$reparation_monetaire, na.rm = TRUE)


# 1. Uniformiser les noms d'entreprises
cfpb[, Company := toupper(trimws(Company))]
cfpb[Company == "CHIME INC.", Company := "CHIME FINANCIAL INC"]   # doublon repéré
uniqueN(cfpb$Company)

# 2. Créer la catégorie d'acteur
cfpb[, type_acteur := fcase(
  grepl("EQUIFAX|EXPERIAN|TRANSUNION", Company),                          "Bureau de crédit",
  grepl("CHIME|BLOCK|SOFI|PAYPAL|ROBINHOOD|DAVE|MONEYLION|CREDIT KARMA|AFFIRM|KLARNA|NETSPEND|EARLY WARNING", Company), "Fintech",
  grepl("SYNCHRONY|AMERICAN EXPRESS|DISCOVER|BREAD|BARCLAYS|ATLANTICUS|CONTINENTAL FINANCE", Company), "Émetteur de cartes",
  grepl("JPMORGAN|CAPITAL ONE|WELLS FARGO|BANK OF AMERICA|CITIBANK|U.S. BANCORP|GOLDMAN|TD BANK|TRUIST|PNC", Company), "Grande banque",
  default = "Autre"
)]

# 3. Vérifier
cfpb[, .N, by = type_acteur][order(-N)]
cfpb[type_acteur == "Autre", .N, by = Company][order(-N)][1:20]


# 1. Variables de temps
cfpb[, annee     := year(`Date received`)]
cfpb[, trimestre := paste0(annee, "-T", quarter(`Date received`))]
cfpb[, .N, by = annee][order(annee)]
cfpb[, .N, by = trimestre][order(trimestre)]

# 2. Nettoyer State et ne garder que des états valides pour la géographie
cfpb[State == "", State := NA]
cfpb[`Company public response` == "", `Company public response` := "Not provided"]
etats_valides <- c(state.abb, "DC")
cfpb[, etat_valide := State %in% etats_valides]
cfpb[, .N, by = etat_valide]

# 3. Table de correspondance sigle -> nom complet, puis fusion avec le recensement
table_etats <- data.table(State = c(state.abb, "DC"),
                          NAME  = c(state.name, "District of Columbia"))
pop <- census[NAME %in% table_etats$NAME,
              .(NAME, pop2025 = POPESTIMATE2025)]
nrow(pop)                                        # doit donner 51
cfpb <- merge(cfpb, table_etats, by = "State", all.x = TRUE)
cfpb <- merge(cfpb, pop,         by = "NAME",  all.x = TRUE)
sum(is.na(cfpb$pop2025))                         # doit donner 4 955

# 4. Taux pour 100 000 habitants (année de référence 2025)
par_etat <- cfpb[annee == 2025 & !is.na(pop2025),
                 .(plaintes = .N, pop = unique(pop2025)), by = NAME]
par_etat[, taux_100k := plaintes / pop * 100000]
par_etat[order(-taux_100k)][1:10]


# 0. Sauvegarde et noms de colonnes
fwrite(cfpb, paste0(chemin, "cfpb_nettoye.csv"))
names(cfpb)

# 1. TENDANCE : évolution dans le temps
par_trim <- cfpb[annee < 2026 | trimestre != "2026-T3", .N, by = trimestre][order(trimestre)]
par_trim
barplot(par_trim$N, names.arg = par_trim$trimestre, las = 2,
        main = "Plaintes par trimestre", ylab = "Nombre de plaintes")
cfpb[, .N, by = annee][order(annee)][, croissance := round((N / shift(N) - 1) * 100, 1)][]

# 2. PROBLÈMES : motifs les plus fréquents
cfpb[, .N, by = Issue][order(-N)][1:10][, part := round(N / nrow(cfpb) * 100, 1)][]
cfpb[, .N, by = .(Product, Issue)][order(-N)][1:10]

# 3. ACTEURS : qui concentre les plaintes et les réparations
cfpb[, .(plaintes = .N,
         taux_reparation = round(mean(reparation_monetaire, na.rm = TRUE) * 100, 1)),
     by = type_acteur][order(-plaintes)]
cfpb[, .(plaintes = .N,
         taux_reparation = round(mean(reparation_monetaire, na.rm = TRUE) * 100, 1)),
     by = Company][plaintes > 5000][order(-taux_reparation)][1:10]

# 4. GÉOGRAPHIE : déjà fait avec par_etat (taux pour 100 000 habitants)
par_etat[order(-taux_100k)][1:10]
par_etat[order(taux_100k)][1:5]

library(ggplot2)
library(scales)     # install.packages(c("ggplot2","scales")) une seule fois

cfpb[State == "", State := NA]
cfpb[`Company public response` == "", `Company public response` := "Not provided"]
cfpb[, Company := toupper(trimws(Company))]
cfpb[Company == "CHIME INC.", Company := "CHIME FINANCIAL INC"]

cfpb[, annee     := year(`Date received`)]
cfpb[, trimestre := paste0(annee, "-T", quarter(`Date received`))]

cfpb[, type_acteur := fcase(
  grepl("EQUIFAX|EXPERIAN|TRANSUNION", Company), "Bureau de crédit",
  grepl("CHIME|BLOCK|SOFI|PAYPAL|ROBINHOOD|DAVE|MONEYLION|CREDIT KARMA|AFFIRM|KLARNA|NETSPEND|EARLY WARNING", Company), "Fintech",
  grepl("SYNCHRONY|AMERICAN EXPRESS|DISCOVER|BREAD|BARCLAYS|ATLANTICUS|CONTINENTAL FINANCE", Company), "Émetteur de cartes",
  grepl("JPMORGAN|CAPITAL ONE|WELLS FARGO|BANK OF AMERICA|CITIBANK|U.S. BANCORP|GOLDMAN|TD BANK|TRUIST|PNC", Company), "Grande banque",
  default = "Autre"
)]
cfpb[, .N, by = type_acteur][order(-N)]
cfpb[type_acteur == "Autre", .N, by = Company][order(-N)][1:20]

table_etats <- data.table(State = c(state.abb, "DC"),
                          NAME  = c(state.name, "District of Columbia"))
pop <- census[NAME %in% table_etats$NAME, .(NAME, pop2025 = POPESTIMATE2025)]
nrow(pop)                                        # 51
cfpb <- merge(cfpb, table_etats, by = "State", all.x = TRUE)
cfpb <- merge(cfpb, pop,         by = "NAME",  all.x = TRUE)
sum(is.na(cfpb$pop2025))                         # 4955

fwrite(cfpb, paste0(chemin, "cfpb_nettoye.csv"))
   


# Tendance
par_trim <- cfpb[, .N, by = trimestre][order(trimestre)]
par_annee <- cfpb[, .N, by = annee][order(annee)]
par_annee[, croissance_pct := round((N / shift(N) - 1) * 100, 1)]
par_trim; par_annee

# Problèmes
names(cfpb)                                      # vérifier Product et Issue
top_issue <- cfpb[, .N, by = Issue][order(-N)][1:10]
top_issue[, part := round(N / nrow(cfpb) * 100, 1)]
top_issue

# Acteurs
par_type <- cfpb[, .(plaintes = .N,
                     taux_reparation = round(mean(reparation_monetaire, na.rm = TRUE) * 100, 1)),
                 by = type_acteur][order(-plaintes)]
par_type
par_company <- cfpb[, .(plaintes = .N,
                        taux_reparation = round(mean(reparation_monetaire, na.rm = TRUE) * 100, 1)),
                    by = Company][plaintes > 5000][order(-plaintes)]
par_company

# Géographie (2025 = dernière année complète)
par_etat <- cfpb[annee == 2025 & !is.na(pop2025),
                 .(plaintes = .N, pop = unique(pop2025)), by = NAME]
par_etat[, taux_100k := plaintes / pop * 100000]
par_etat[order(-taux_100k)][1:10]


theme_set(theme_minimal(base_size = 12) + theme(plot.title = element_text(face = "bold")))

ggplot(par_trim, aes(trimestre, N, group = 1)) +
  geom_line(color = "#1F4E79", linewidth = 1) + geom_point(size = 3, color = "#1F4E79") +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Plaintes par trimestre", subtitle = "2026-T3 incomplet (jusqu'au 24/09)",
       x = NULL, y = "Nombre de plaintes") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(top_issue, aes(reorder(Issue, N), N)) +
  geom_col(fill = "#1F4E79") + coord_flip() +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "10 problèmes les plus fréquents", x = NULL, y = "Nombre de plaintes")

ggplot(cfpb[, .N, by = .(annee, Product)], aes(factor(annee), N, fill = Product)) +
  geom_col() + scale_y_continuous(labels = label_comma()) +
  labs(title = "Plaintes par année et par produit", x = NULL, y = "Nombre de plaintes", fill = NULL) +
  theme(legend.position = "bottom")

ggplot(par_type, aes(reorder(type_acteur, plaintes), plaintes)) +
  geom_col(fill = "#1F4E79") + coord_flip() +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Plaintes par type d'acteur", x = NULL, y = "Nombre de plaintes")

ggplot(par_type, aes(reorder(type_acteur, taux_reparation), taux_reparation)) +
  geom_col(fill = "#C0392B") + coord_flip() +
  labs(title = "Taux de réparation monétaire par type d'acteur", x = NULL, y = "% avec réparation")

ggplot(par_company[1:15], aes(reorder(Company, plaintes), plaintes)) +
  geom_col(fill = "#1F4E79") + coord_flip() +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "15 entreprises les plus citées", x = NULL, y = "Nombre de plaintes")

ggplot(par_etat[order(-taux_100k)][1:15], aes(reorder(NAME, taux_100k), taux_100k)) +
  geom_col(fill = "#C0392B") + coord_flip() +
  labs(title = "Plaintes pour 100 000 habitants (2025)", subtitle = "DC : petite population, à interpréter avec prudence",
       x = NULL, y = "Plaintes / 100 000 hab.")names(cfpb)if ("NAME.y" %in% names(cfpb)) { cfpb[, NAME.y := NULL]; setnames(cfpb, "NAME.x", "NAME") }; print(names(cfpb))
