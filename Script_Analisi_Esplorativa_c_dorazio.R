# --- SETUP ---
# Disattivo i messaggi di conflitto all'avvio (opzionale: evito i tanti messaggi di avvio/conflitto)
options(tidyverse.quiet = TRUE)
if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)

# --- IMPORTAZIONE ---
# Leggo il file e lo assegno all'oggetto 'df'
df <- read_delim("bank-full.csv", delim = ";", show_col_types = FALSE)

# --- ISPEZIONE INIZIALE ---
# str(df)
# Questo comando stampa nella console la struttura del dataset
glimpse(df) 

# esperimento di questo comando: visualizzo il dataset in una tabella stile Excel (solo per ispezione visiva)
# View(df)

# Conversione corretta
# Ho dovuto fare questo Conversione (trasformare testo in fattore) poichè altimenti mi sarebbe stato molto difficile lavorarci sopra

df_clean <- df %>%
  mutate(across(where(is.character), as.factor))

# Controllo dei valori mancanti (NA) 
colSums(is.na(df_clean))
# Conto quante volte appare la parola "unknown" in ogni colonna
df_clean %>%
  summarise(across(everything(), ~ sum(.x == "unknown", na.rm = TRUE))) %>%
  pivot_longer(everything(), names_to = "Variabile", values_to = "Conteggio_Unknown") %>%
  filter(Conteggio_Unknown > 0)
# OUTPUT --------------------------------
# Variabile Conteggio_Unknown
# <chr>                 <int>
#   1 job                     288
# 2 education              1857
# 3 contact               13020
# 4 poutcome              36959
# -----------------------------------------------


# Rimuovo la colonna poutcome perché troppo povera di dati ( troppi 82% unknown)
df_clean <- df_clean %>%
  select(-poutcome)

# Verifica veloce: controllo se poutcome è ancora presente
# names(df_clean)


# 2. Analisi della Variabile Target (y)

# A. Calcolo della distribuzione numerica
target_dist <- table(df_clean$y)
print(target_dist)

# OUPUT --------------------------------
# no          yes 
# 39 922      5 289
#------------------------

# B. Calcolo delle percentuali (fondamentale per tesi)
prop.table(target_dist) * 100 # Moltiplico per 100 per avere la % leggibile

# OUTPUT --------------------------------

#      no      yes 
# 88.30152 11.69848 
# -----------------------------------------

# C. Visualizzazione Grafica
ggplot(df_clean, aes(x = y, fill = y)) +
  geom_bar() +
  scale_fill_manual(values = c("no" = "tomato", "yes" = "steelblue")) + # Colori personalizzati
  theme_minimal() +
  labs(title = "Distribuzione Sottoscrizioni (Variabile Target)", 
       subtitle = "Dataset: Bank Marketing UCI",
       y = "Numero di Clienti", 
       x = "Sottoscritto il deposito?") +
  geom_text(stat='count', aes(label=..count..), vjust=-0.5) # Aggiunge i numeri sopra le barre






# Creazione della tabella di contingenza tra 'contact' e 'y'
tabella_contatto <- table(df_clean$contact, df_clean$y)

# Visualizo la tabella con le frequenze assolute
print(tabella_contatto)

# no   yes
# cellular  24916  4369
# telephone  2516   390
# unknown   12490   530

# Calcolo le percentuali per riga (fondamentale per il confronto)
# Mi dice: "Dato il metodo X, qual è la % di successo?"
prop_tabella <- prop.table(tabella_contatto, margin = 1) * 100
print(prop_tabella)

# no       yes
# cellular  85.081100 14.918900
# telephone 86.579491 13.420509
# unknown   95.929339  4.070661

# Esecuzione del Test Chi-Quadro
test_chi <- chisq.test(tabella_contatto)
print(test_chi)
# X-squared = 1035.7, df = 2, p-value < 2.2e-16



ggplot(df_clean, aes(x = contact, fill = y)) +
  geom_bar(position = "fill") + # "fill" rende le barre alte uguali (100%) per confrontare le %
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("no" = "lightgrey", "yes" = "steelblue")) +
  theme_minimal() +
  labs(title = "Impatto del Metodo di Contatto sulla Sottoscrizione",
       x = "Metodo di Contatto",
       y = "Percentuale (%)",
       fill = "Sottoscritto?")


# Installazione pacchetto per misure di associazione
# Mi serve per calcolare la V di Crame 
# Spoiler: questo pack è stato fondamentale per escludere la variabile "default"
if (!require("vcd")) install.packages("vcd")
library(vcd)

# 1. Esecuzione del Test Chi-Quadrato di Pearson
test_chi <- chisq.test(tabella_contatto)

# 2. Estrazione dei Residui Standardizzati (di Pearson)
# Regola che seguo: I residui > |2| indicano deviazioni significative dall'indipendenza
residui <- test_chi$stdres

# 3. Calcolo della V di Cramer
v_cramer <- assocstats(tabella_contatto)$cramer

# --- Visualizzazione dei Risultati ---
cat("--- Risultati Test Chi-Quadrato ---\n")
print(test_chi)
# # Installazione pacchetto per misure di associazione
0# Mi serve per calcolare la V di Crame 
# Spoiler: questo pack è stato fondamentale per escludere la variabile "default"
if (!require("vcd")) install.packages("vcd")
library(vcd)

# 1. Esecuzione del Test Chi-Quadrato di Pearson
test_chi <- chisq.test(tabella_contatto)
# X-squared = 1035.7, df = 2, p-value < 2.2e-16

# 2. Estrazione dei Residui Standardizzati (di Pearson)
# La regola del rsidui > |2| indicano deviazioni significative dall'indipendenza
residui <- test_chi$stdres

#               no        yes
# cellular  -28.890497  28.890497
# telephone  -2.985834   2.985834
# unknown    32.093119 -32.093119



# 3. Calcolo della V di Cramer
v_cramer <- assocstats(tabella_contatto)$cramer
# 0.1513554 <- è bassa: L'effetto esiste (P value bassi), ma non è una variabile  da game-changer

# --- Visualizzazione dei Risultati ---
cat("--- Risultati Test Chi-Quadrato ---\n")


cat("\n--- Forza dell'Associazione (V di Cramer) ---\n")
cat("V di Cramer:", round(v_cramer, 4), "\n")

cat("\n--- Residui Standardizzati ---\n")
print(residui)



# Calcolo del tasso di successo specifico per ogni categoria lavorativa
job_analysis <- df_clean %>%
  group_by(job) %>%
  summarise(
    totale = n(),
    successi = sum(y == "yes"),
    tasso_successo = (successi / totale) * 100
  ) %>%
  arrange(desc(tasso_successo))

# Visualizzazione
ggplot(job_analysis, aes(x = reorder(job, tasso_successo), y = tasso_successo, fill = tasso_successo)) +
  geom_col() +
  coord_flip() +
  scale_fill_gradient(low = "lightblue", high = "darkblue") +
  theme_minimal() +
  labs(title = "Chi sottoscrive di più? Tasso di Successo per Lavoro",
       subtitle = "Percentuale di 'Yes' all'interno di ogni categoria",
       x = "Categoria Lavorativa",
       y = "Tasso di Conversione (%)") +
  geom_text(aes(label = paste0(round(tasso_successo, 1), "%")), hjust = -0.2)

# Ho scritto come trattare la vraibile job, sui miei appunti cartacei

# Creazione della tabella statistica per la variabile 'job'
job_summary_table <- df_clean %>%
  group_by(job) %>%
  summarise(
    Totale_Clienti = n(),
    Sottoscrizioni_Yes = sum(y == "yes"),
    Tasso_Conversione_Perc = (sum(y == "yes") / n()) * 100
  ) %>%
  arrange(desc(Tasso_Conversione_Perc)) # Ordino dal migliore al peggiore

# Visualizzazione dell'output in console
print(job_summary_table)

# esperimento: formato ancora più leggibile
knitr::kable(job_summary_table, digits = 2, caption = "Analisi del successo per categoria lavorativa")




# Funzione rapida per analizzare variabili categoriche
# esperimento: DRY (Don't Repeat Yourself), per un codice efficiente con meno sprechi
analizza_finanza <- function(var_name) {
  # Tbella contingenza con variabile da analizzare e y
  tab <- table(df_clean[[var_name]], df_clean$y)
  chi <- chisq.test(tab)
  v_cramer <- vcd::assocstats(tab)$cramer
  
  tasso_conv <- prop.table(tab, 1)[, "yes"] * 100
  
  cat("\n--- Analisi Variabile:", var_name, "---\n")
  print(round(tasso_conv, 2))
  cat("V di Cramer:", round(v_cramer, 4), " | p-value:", chi$p.value, "\n")
}

# Esecuzione per le tre variabili (FINANZA)
for (v in c("default", "housing", "loan")) { analizza_finanza(v) }






# Media e Mediana del balance per housing e loan
df_clean %>%
  group_by(housing, loan) %>%
  summarise(
    Conteggio = n(),
    Media_Balance = mean(balance),
    Mediana_Balance = median(balance),
    .groups = 'drop'
  )

# ouput ---------------------------------------------------

# housing loan  Conteggio Media_Balance Mediana_Balance
# <fct>   <fct>     <int>         <dbl>           <dbl>
#   1 no      no        17204         1738.             580
# 2 no      yes        2877          753.             230
# 3 yes     no        20763         1256.             444
# 4 yes     yes        4367          789.             273

#---------------------------------------------------------
ggplot(df_clean, aes(x = y, y = balance, fill = y)) +
  geom_boxplot(outlier.color = "red", outlier.shape = 1) +
  scale_y_continuous(limits = c(-2000, 10000)) + # Tagliamo gli outlier estremi per visibilità
  theme_minimal() +
  labs(title = "Distribuzione del Saldo (Balance) per Esito",
       subtitle = "I cerchi rossi rappresentano gli outlier (valori anomali)",
       y = "Saldo (Euro)", x = "Sottoscritto?")

# STIDIO velocemente la variabile 'campaigna' (Le motivazioni le ho scritte nella carta)

df_clean %>%
  group_by(y) %>%
  summarise(
    Media_Contatti = mean(campaign),
    Mediana_Contatti = median(campaign),
    Max_Contatti = max(campaign)
  )


# Tabella riassuntiva per Education
edu_analysis <- df_clean %>%
  group_by(education) %>%
  summarise(
    Totale = n(),
    Successi = sum(y == "yes"),
    Tasso_Conversione_Perc = (Successi / Totale) * 100
  ) %>%
  arrange(match(education, c("primary", "secondary", "tertiary", "unknown")))

print(edu_analysis)
# output ---------------------------------------------------
# education Totale Successi Tasso_Conversione_Perc
# <fct>      <int>    <int>                  <dbl>
#   1 primary     6851      591                   8.63
# 2 secondary  23202     2450                  10.6 
# 3 tertiary   13301     1996                  15.0 
# 4 unknown     1857      252                  13.6 
# output ---------------------------------------------------

# Visualizzazione della tendenza
ggplot(edu_analysis, aes(x = education, y = Tasso_Conversione_Perc, group = 1)) +
  geom_line(color = "steelblue", size = 1) +
  geom_point(size = 3, color = "darkblue") +
  theme_minimal() +
  labs(title = "Tendenza del Tasso di Conversione per Livello di Istruzione",
       x = "Livello di Istruzione", y = "Tasso di Conversione (%)")

# TRATTAMENTO VARIABILE BALANCE: 'log-shift'
# Calcolo il valore minimo per "shiftare" i dati sopra lo zero
min_balance <- min(df_clean$balance, na.rm = TRUE)

# Creazione della nuova colonna log_balance
# Aggiungo abs(min_balance) + 1 per assicurarmi che il valore minimo sia log(1) = 0
df_clean <- df_clean %>%
  mutate(log_balance = log(balance - min_balance + 1))

# Confronto visivo tra originale e trasformato
p1 <- ggplot(df_clean, aes(x = balance)) + 
  geom_histogram(fill = "tomato", bins = 50) + 
  labs(title = "Distribuzione Originale (Sbilanciata)")

p2 <- ggplot(df_clean, aes(x = log_balance)) + 
  geom_histogram(fill = "seagreen", bins = 50) + 
  labs(title = "Distribuzione Log-Transformed (Normalizzata)")

# Esperimento: pack gridExtra
library(gridExtra)
grid.arrange(p1, p2, ncol = 2)




# Funzione per calcolare il tasso di conversione per categoria
calc_conv <- function(df, col) {
  df %>%
    group_by(!!sym(col)) %>%
    summarise(
      Totale = n(),
      Tasso_Successo = (sum(y == "yes") / n()) * 100,
      .groups = 'drop'
    ) %>%
    arrange(desc(Tasso_Successo))
}



# Analisi Marital, Contact e Month e day
print(calc_conv(df_clean, "marital"))
print(calc_conv(df_clean, "contact"))

# NOTA BENE: L'utilizzo di variabili temporali come 'month' e 'day' è sospetto
print(calc_conv(df_clean, "month"))
print(calc_conv(df_clean, "day"))


# Test Chi-Quadrato
cat("\n--- Chi-Squared Test: Marital ---\n")
print(chisq.test(table(df_clean$marital, df_clean$y)))

cat("\n--- Chi-Squared Test: Month ---\n")
print(chisq.test(table(df_clean$month, df_clean$y)))


df_clean %>%
  group_by(contact) %>%
  summarise(
    Eta_Media = mean(age),
    Eta_Mediana = median(age),
    SD_Eta = sd(age)
  )
# OSSERVAZIONE RISULTATI SCRITTI SU CARTA

# Grafico del tasso di successo per mese
month_conv <- calc_conv(df_clean, "month")
# Il mio sospetto nell'usare le variabili temporali, continua...
# Ordino i mesi cronologicamente (non per tasso) per vedere se esiete la stagionalità
mesi_ord <- c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec")
month_conv$month <- factor(month_conv$month, levels = mesi_ord)

ggplot(month_conv, aes(x = month, y = Tasso_Successo, fill = Tasso_Successo)) +
  geom_col() +
  scale_fill_gradient(low = "lightblue", high = "darkblue") +
  theme_minimal() +
  labs(title = "Tasso di Successo per Mese", y = "Conversione (%)")


#MI SONO DIMENTICATO DELLA VARIABILE AGE :'(
# Statistiche descrittive dell'età per variabile target
age_stats <- df_clean %>%
  group_by(y) %>%
  summarise(
    Conteggio = n(),
    Media_Age = mean(age),
    Mediana_Age = median(age),
    Deviazione_Standard = sd(age)
  )

print(age_stats)

#   y     Conteggio   Media_Age Mediana_Age Deviazione_Standard
#   1no        39922      40.8          39                10.2
# 2:yes        5289       41.7          38                13.5

#istogramma
ggplot(df_clean, aes(x = age, fill = y)) +
  geom_histogram(binwidth = 2, alpha = 0.7, position = "identity") +
  scale_fill_manual(values = c("no" = "grey", "yes" = "steelblue")) +
  theme_minimal() +
  labs(title = "Distribuzione dell'Età per Esito della Campagna",
       subtitle = "Sovrapposizione delle frequenze (bin = 2 anni)",
       x = "Età", y = "Frequenza")

# Filtro e  ordino per evidenziare student e retired
ggplot(df_clean, aes(x = reorder(job, age, FUN = median), y = age, fill = job)) +
  geom_boxplot(show.legend = FALSE) +
  coord_flip() + # Ruotiamo per leggere meglio i nomi dei lavori
  theme_minimal() +
  labs(title = "Distribuzione dell'Età per Categoria Lavorativa",
       x = "Lavoro", y = "Età")






## Devo validare l'ipotesi che la variabile 'contact' sia un proxy dello stile di vita legato all'età
# a qui in poi scriverò le mie osservazioni su carta

# A. Statistiche descrittive dell'età per tipo di contatto
contact_age_stats <- df_clean %>%
  group_by(contact) %>%
  summarise(
    Conteggio = n(),
    Media_Age = mean(age, na.rm = TRUE),
    Mediana_Age = median(age, na.rm = TRUE),
    Dev_Std = sd(age, na.rm = TRUE)
  )

print(contact_age_stats)

# B. Test ANOVA (Analysis of Variance)
# Ipotesi nulla (H0): Non c'è differenza tra le medie dell'età nei tre gruppi
anova_res <- aov(age ~ contact, data = df_clean)
summary(anova_res)

# C. Test Post-Hoc di Tukey (per vedere QUALI gruppi differiscono tra loro)
TukeyHSD(anova_res)


ggplot(df_clean, aes(x = contact, y = age, fill = contact)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 21, outlier.alpha = 0.2) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "red") +
  theme_minimal() +
  labs(title = "Distribuzione dell'Età per Metodo di Contatto",
       subtitle = "Il punto rosso indica la media; la linea nera la mediana",
       x = "Metodo di Contatto", y = "Età (Anni)") +
  scale_fill_brewer(palette = "Set2")





#==============================================================================-
#===============================================================================
# STEP 2 PCA
#==============================================================================-
#===============================================================================

# 1. PREPARAZIONE DELLE VARIABILI (Feature Engineering)
df_pca_final <- df_clean %>%
  # Binning Strategico del Job
  mutate(job_group = case_when(
    job %in% c("student", "retired", "management") ~ "High",
    job %in% c("blue-collar", "entrepreneur", "housemaid", "services") ~ "Low",
    TRUE ~ "Med"
  )) %>%
  # Mapping Education (se non già fatto)
  mutate(edu_num = case_when(
    education == "primary"   ~ 1,
    education == "secondary" ~ 2,
    education == "tertiary"  ~ 3,
    education == "unknown"   ~ 2,
    TRUE ~ 2
  )) %>%
  # Trasformazione binaria 0/1 per Housing e Loan
  mutate(
    housing_bin = if_else(housing == "yes", 1, 0),
    loan_bin = if_else(loan == "yes", 1, 0)
  )

# 2. CREAZIONE DELLE DUMMY MANUALI (Selezione n-1)
# Questo passaggio assicura di avere esattamente 11 colonne
data_for_pca <- df_pca_final %>%
  transmute(
    age,
    log_balance,
    edu_num,
    # Job: Low è il riferimento
    job_High = if_else(job_group == "High", 1, 0),
    job_Med  = if_else(job_group == "Med", 1, 0),
    # Marital: divorced è il riferimento
    marital_single  = if_else(marital == "single", 1, 0),
    marital_married = if_else(marital == "married", 1, 0),
    # Contact: unknown è il riferimento
    contact_cellular  = if_else(contact == "cellular", 1, 0),
    contact_telephone = if_else(contact == "telephone", 1, 0),
    # Finanziarie
    housing_bin,
    loan_bin
  )

# Verifica: deve restituire 11 colonne
ncol(data_for_pca)
head(data_for_pca)

# 3. ESECUZIONE PCA
pca_res <- prcomp(data_for_pca, center = TRUE, scale. = TRUE)

# 4. SCREE PLOT
# Calcoliamo la varianza spiegata
pve <- pca_res$sdev^2 / sum(pca_res$sdev^2)
cumulative_pve <- cumsum(pve)

# Grafico
par(mfrow = c(1, 2))
plot(pve, type = "b", pch = 19, col = "blue",
     xlab = "Componente Principale", ylab = "Proporzione Varianza",
     main = "Scree Plot")
plot(cumulative_pve, type = "b", pch = 19, col = "red",
     xlab = "Componente Principale", ylab = "Varianza Cumulata",
     main = "Varianza Cumulata")
abline(h = 0.7, lty = 2) # Linea del 70%




round(pca_res$rotation[, 1:2], 3)


# 1. Visualizzazione rapida in console (arrotondata a 3 decimali)
loadings_5_pc <- round(pca_res$rotation[, 1:5], 3)
 print(loadings_5_pc)




 # ==============================================================================
 # STEP 3 - OTTIMIZZATO PER LA MEMORIA (ADATTATO AL NUOVO DATABASE)
 # ==============================================================================
 
 # 1. Pulizia preventiva della memoria
 gc() 
 
 # 2. Preparo i dati: uso le prime 5 componenti della tua PCA reale
 pca_data <- pca_res$x[, 1:5]
 
 # --- seme--
 set.seed(123)
 
 # Estraggo un campione di 5000 righe per la validazione
 campione_idx <- sample(1:nrow(pca_data), size = 5000)
 pca_data_sample <- pca_data[campione_idx, ]
 
 # -----------------------------------
 
 # 3. METODO DEL GOMITO (WSS) - Eseguito sul campione per sicurezza totale
 # grafico_gomito <- fviz_nbclust(pca_data_sample, kmeans, method = "wss") +
 #   geom_vline(xintercept = 3, linetype = 2, color = "red") + 
 #   labs(title = "Metodo del Gomito", subtitle = "Calcolato su campione di 5000 osservazioni") +
 #   theme_minimal()
 # print(grafico_gomito)
 
 # 4. METODO DELLA SILHOUETTE - Eseguito sul campione (Niente più errore 15GB!)
 # grafico_silhouette <- fviz_nbclust(pca_data_sample, kmeans, method = "silhouette") +
 #   labs(title = "Metodo della Silhouette", subtitle = "Calcolato su campione di 5000 osservazioni") +
 #   theme_minimal()
 # print(grafico_silhouette)
 
 
 # --- 1. SETUP LIBRERIE ---
 # Assicurati di aver caricato patchwork
 if (!require("patchwork")) install.packages("patchwork")
 library(patchwork)
 
 # --- 2. UNIFICAZIONE DEI GRAFICI (1 Riga, 2 Colonne) ---
 # Uso l'operatore '+' o '|' per metterli esattamente fianco a fianco
 # figura_validazione <- grafico_gomito + grafico_silhouette + 
   
   # Aggiungo un'annotazione globale 
   plot_annotation(
     title = 'Validazione del Numero Ottimale di Cluster (K)',
     subtitle = 'Confronto tra il Metodo del Gomito (WSS) e l\'Indice di Silhouette',
     theme = theme(
       plot.title = element_text(size = 18, face = "bold", hjust = 0.5, margin = margin(b = 5)),
       plot.subtitle = element_text(size = 14, hjust = 0.5, color = "grey30", margin = margin(b = 15))
     )
   ) & 
   # miglioro i margini interni 
   theme(plot.margin = margin(10, 15, 10, 15))
 
 # --- 3. VISUALIZZAZIONE ---
 # print(figura_validazione)
 
 # --- 4. ESPORTAZIONE ALTA RISOLUZIONE ---
 # Uso un formato "panoramico" (width = 12, height = 6) ideale per 2 colonne
 # ggsave(filename = "Validazione_Cluster_Gomito_Silhouette.png", 
 #        plot = figura_validazione, 
 #        width = 12, 
 #        height = 6, 
 #        dpi = 300, 
 #        bg = "white")
 
 
 
 
 
 
 
 
 
 
 
 
 
 
 
 
 
 
 # 5. ESECUZIONE K-MEANS FINALE (Sull'intero dataset, PC1-PC5)
 set.seed(123) 
 final_clusters <- kmeans(pca_data, centers = 3, nstart = 25)
 
 # 6. AGGIUNGO I CLUSTER AL DATAFRAME ORIGINALE
 # Usiamo df_pca_final che è il tuo dataframe completo di tutte le variabili
 df_pca_final$cluster <- as.factor(final_clusters$cluster)
 
 # # 7. VISUALIZZAZIONE DEI CLUSTER
 # fviz_cluster(final_clusters, data = pca_data,
 #              geom = "point", 
 #              ellipse.type = "convex", 
 #              palette = "jco", 
 #              ggtheme = theme_minimal(),
 #              pointsize = 0.5) + # Punti piccoli per non appesantire il grafico
 #   ggtitle("Segmentazione Finale dei Clienti (K=3)")
 
 # 8. PROFILO STRATEGICO DEI CLUSTER
 # Adattato alle tue variabili: age, balance, y, housing, campaign
 cluster_profile <- df_pca_final %>%
   group_by(cluster) %>%
   summarise(
     Dimensione_Clienti = n(),
     Peso_Sul_Totale_Perc = round((n() / nrow(df_pca_final)) * 100, 1),
     Età_Media = round(mean(age), 1),
     Saldo_Mediano = median(balance), 
     Tasso_Successo_Perc = round(mean(y == "yes") * 100, 1),
     Mutuo_Perc = round(mean(housing == "yes") * 100, 1),
     Contatti_Medi = round(mean(campaign), 1)
   ) %>%
   arrange(desc(Tasso_Successo_Perc))
 
 # Mostra i risultati
 print(cluster_profile)
 View(cluster_profile)
 
 
 # --- SETUP LIBRERIE ---
 if (!require("tidyverse")) install.packages("tidyverse")
 library(tidyverse)
 
 # lo faccio per assicuyrami che cluster_profile sia aggiornato con i dati corretti
 cluster_profile <- df_pca_final %>%
   group_by(cluster) %>%
   summarise(
     Dimensione_Clienti = n(),
     Peso_Sul_Totale_Perc = round((n() / nrow(df_pca_final)) * 100, 1),
     Età_Media = round(mean(age), 1),
     Saldo_Mediano = median(balance), 
     Tasso_Successo_Perc = round(mean(y == "yes") * 100, 1)
   ) %>%
   arrange(cluster) # Ordino per cluster per coerenza visiva
 
 #  palette di colori  coerente per i 3 grafici
 # Cluster 1: Azzurro, Cluster 2: Oro/Arancio, Cluster 3: Rosso scuro/Grigio
 colori_cluster <- c("1" = "#3498DB", "2" = "#1E8449", "3" = "#7F8C8D")
 
 
 # ==============================================================================
 # 1. BAR CHART: SALDO MEDIANO
 # ==============================================================================
 p_saldo <- ggplot(cluster_profile, aes(x = cluster, y = Saldo_Mediano, fill = cluster)) +
   geom_col(width = 0.6, color = "white") +
   
   # Aggiungiamo il valore sopra la barra
   geom_text(aes(label = paste0("€ ", Saldo_Mediano)), 
             vjust = -0.8, size = 5, fontface = "bold", color = "#2c3e50") +
   
   scale_fill_manual(values = colori_cluster) +
   scale_y_continuous(limits = c(0, max(cluster_profile$Saldo_Mediano) * 1.15)) +
   
   theme_minimal(base_size = 14) +
   theme(legend.position = "none",
         plot.title = element_text(face = "bold", margin = margin(b = 10)),
         panel.grid.major.x = element_blank()) +
   
   labs(title = "Capacità Finanziaria: Saldo Mediano per Cluster",
        x = "Segmento (Cluster)",
        y = "Saldo Mediano (€)")
 
 print(p_saldo)
 ggsave("Plot_1_Saldo_Mediano.png", plot = p_saldo, width = 8, height = 6, dpi = 300, bg = "white")
 
 
 # ==============================================================================
 # 2. DONUT CHART OTTIMIZZATO (SENZA SOVRAPPOSIZIONI E CON LEGENDA ESTERNA)
 # ==============================================================================
 
 # Ricalcoliamo il dataframe per il Donut Chart, preparando i dati per l'asse esterno
 df_donut_fixed <- cluster_profile %>%
   mutate(
     fraction = Peso_Sul_Totale_Perc / 100,
     ymax = cumsum(fraction),
     ymin = c(0, head(ymax, n = -1)),
     labelPosition = (ymax + ymin) / 2,
     
     # Creiamo un'etichetta pulita solo con il numero del cluster per l'esterno
     cluster_label = paste0("C", cluster)
   )
 
 p_donut_fixed <- ggplot(df_donut_fixed, aes(ymax = ymax, ymin = ymin, xmax = 4, xmin = 3, fill = cluster)) +
   geom_rect(color = "white", linewidth = 1) +
   
   # 1. Spostiamo le etichette all'esterno usando geom_text_repel (per evitare sovrapposizioni)
   # O, in alternativa, geom_text semplice con asse x = 4.2
   geom_text(aes(y = labelPosition, label = paste0(Peso_Sul_Totale_Perc, "%")), 
             x = 4.3, # Asse X esterno
             size = 4.5, fontface = "bold", color = "#2c3e50", hjust = 0) +
   
   # 2. Titolo secondario testuale all'interno del Donut Hole (Asse X intermedio)
   geom_text(x = 2, y = 0.5, label = paste0("N = ", sprintf("%d", sum(cluster_profile$Dimensione_Clienti))), 
             size = 6, fontface = "bold", color = "#2c3e50", hjust = 0.5) +
   geom_text(x = 1.7, y = 0.5, label = "Clienti Totali", 
             size = 4.5, color = "grey50", hjust = 0.5) +
   
   # Coerente con la palette dei grafici a barre
   scale_fill_manual(values = colori_cluster) +
   
   coord_polar(theta = "y") +
   
   # xmin a 2 per un Donut Hole più ampio e leggibile
   xlim(c(1.5, 4.3)) + 
   
   theme_void(base_size = 14) +
   theme(legend.position = "right", # Legenda laterale ordinata
         legend.title = element_text(face = "bold"),
         legend.text = element_text(size = 12),
         plot.title = element_text(face = "bold", hjust = 0.5, size = 16, margin = margin(b = -10))) +
   
   labs(title = "Distribuzione della Clientela nei Segmenti")
 
 print(p_donut_fixed)
 ggsave("Plot_2_Donut_Ottimizzato.png", plot = p_donut_fixed, width = 9, height = 7, dpi = 300, bg = "white")
 
 # ==============================================================================
 # 3. BAR CHART: TASSO DI CONVERSIONE (TARGET 'y')
 # ==============================================================================
 p_conversione <- ggplot(cluster_profile, aes(x = cluster, y = Tasso_Successo_Perc, fill = cluster)) +
   geom_col(width = 0.6, color = "white") +
   
   # Etichette percentuali sopra le barre
   geom_text(aes(label = paste0(Tasso_Successo_Perc, "%")), 
             vjust = -0.8, size = 5, fontface = "bold", color = "#2c3e50") +
   
   scale_fill_manual(values = colori_cluster) +
   scale_y_continuous(limits = c(0, max(cluster_profile$Tasso_Successo_Perc) * 1.15)) +
   
   theme_minimal(base_size = 14) +
   theme(legend.position = "none",
         plot.title = element_text(face = "bold", margin = margin(b = 10)),
         panel.grid.major.x = element_blank()) +
   
   labs(title = "Propensione all'Acquisto: Tasso di Conversione",
        subtitle = "Percentuale di clienti che hanno aderito alla campagna",
        x = "Segmento (Cluster)",
        y = "Tasso di Successo (%)")
 
 print(p_conversione)
 ggsave("Plot_3_Tasso_Conversione.png", plot = p_conversione, width = 8, height = 6, dpi = 300, bg = "white")
 
 
 # --- 1. SETUP LIBRERIE ---
 if (!require("patchwork")) install.packages("patchwork")
 library(patchwork)
 
 # --- 2. UNIFICAZIONE DEI GRAFICI (PATCHWORK) ---
 # Usiamo l'operatore '|' per affiancare e '/' per andare a capo
 # (p_saldo | p_conversione) -> mette i due bar chart sulla stessa riga
 # / p_donut_fixed           -> mette il donut chart sotto
 
 figura_composita <- (p_saldo | p_conversione) / p_donut_fixed + 
   # metto un annotazione globale 
   plot_annotation(
     title = 'Analisi Multidimensionale dei Segmenti di Clientela',
     subtitle = 'Sintesi dei risultati del clustering: Solidità Finanziaria, Performance e Distribuzione',
     caption = "Fonte: Elaborazione dati su dataset Bank Marketing",
     theme = theme(
       plot.title = element_text(size = 20, face = "bold", hjust = 0.5, margin = margin(t = 10, b = 10)),
       plot.subtitle = element_text(size = 14, hjust = 0.5, color = "grey30", margin = margin(b = 20))
     )
   ) & 
   # Questo operatore '&' applica il tema a tutti i sotto-grafici contemporaneamente
   theme(plot.margin = margin(10, 10, 10, 10))
 
 # --- 3. VISUALIZZAZIONE ---
 print(figura_composita)
 
 # --- 4. ESPORTAZIONE ALTA RISOLUZIONE ---
 # Aumentiamo le dimensioni (width/height) perché ora abbiamo 3 grafici in uno
 ggsave(filename = "Figura_Composita_Cluster_Finale.png", 
        plot = figura_composita, 
        width = 14, 
        height = 12, 
        dpi = 300, 
        bg = "white")
 
 
 
 
 
 
 # ==============================================================================
 # STEP 4: ANALISI DELLA MARKETING FATIGUE (RENDIMENTI DECRESCENTI)
 # ==============================================================================
 
 # --- 1. SETUP LIBRERIE ---
 if (!require("tidyverse")) install.packages("tidyverse")
 library(tidyverse)
 
 # Ricarichiamo la palette colori per mantenere coerenza visiva con i grafici precedenti
 colori_cluster <- c("1" = "#3498DB", "2" = "#1E8449", "3" = "#7F8C8D")
 
 # --- 2. CREAZIONE DEI BIN DI PRESSIONE COMMERCIALE ---
 df_fatigue <- df_pca_final %>%
   mutate(
     # Creiamo le classi di contatto raggruppando la variabile 'campaign'
     Pressione_Commerciale = case_when(
       campaign == 1 ~ "1 Contatto",
       campaign == 2 ~ "2 Contatti",
       campaign %in% 3:4 ~ "3-4 Contatti",
       campaign %in% 5:10 ~ "5-10 Contatti",
       campaign > 10 ~ ">10 Contatti"
     )
   ) %>%
   # Trasformiamo in factor ordinato, fondamentale per far capire a ggplot 
   # l'ordine corretto sull'asse X (altrimenti userebbe l'ordine alfabetico)
   mutate(Pressione_Commerciale = factor(Pressione_Commerciale, 
                                         levels = c("1 Contatto", "2 Contatti", "3-4 Contatti", "5-10 Contatti", ">10 Contatti")))
 
 # --- 3. CALCOLO SUCCESS RATE PER CLUSTER E BIN ---
 tabella_fatigue <- df_fatigue %>%
   group_by(cluster, Pressione_Commerciale) %>%
   summarise(
     Volumi_Clienti = n(),
     Tasso_Successo_Perc = round(mean(y == "yes") * 100, 1),
     .groups = "drop" # Rimuove il grouping per evitare warning successivi
   )
 
 # Stampo la tabella di sintesi in console (utile per estrarre i numeri per la tesi)
 print("Tabella di Sintesi: Marketing Fatigue")
 print(tabella_fatigue)
 # View(tabella_fatigue) # Togli il commento se vuoi vederla in una finestra separata
 
 # ==============================================================================
 # STEP 4: ANALISI DELLA MARKETING FATIGUE (LAYOUT CONSULENZIALE FINALE)
 # ==============================================================================
 
 # --- 1. SETUP LIBRERIE E COLORI ---
 if (!require("tidyverse")) install.packages("tidyverse")
 library(tidyverse)
 
 colori_custom <- c(
   "1" = "#3498DB", # Azzurro
   "2" = "#1E8449", # Verde
   "3" = "#7F8C8D"  # Grigio
 )
 
 # --- 2. CREAZIONE DEI BIN DI PRESSIONE COMMERCIALE (GRANULARE) ---
 df_fatigue_final <- df_pca_final %>%
   mutate(
     Pressione = case_when(
       campaign == 1 ~ "1",
       campaign == 2 ~ "2",
       campaign == 3 ~ "3",
       campaign == 4 ~ "4",
       campaign >= 5 & campaign <= 10 ~ "5-10",
       campaign > 10 ~ ">10"
     )
   ) %>%
   mutate(Pressione = factor(Pressione, levels = c("1", "2", "3", "4", "5-10", ">10")))
 
 # --- 3. CALCOLO DEL SUCCESS RATE ---
 tabella_plot <- df_fatigue_final %>%
   group_by(cluster, Pressione) %>%
   summarise(
     Volumi = n(),
     Tasso_Successo = round(mean(y == "yes") * 100, 1), 
     .groups = "drop"
   )
 
 print("Tabella Dati per il Capitolo 4:")
 print(tabella_plot)
 
 # --- 4. GENERAZIONE DEL GRAFICO ---
 p_fatigue_final <- ggplot(tabella_plot, aes(x = Pressione, y = Tasso_Successo, color = cluster, group = cluster)) +
   
   geom_line(linewidth = 1.3) +
   geom_point(size = 3.5) +
   
   # Optimal Exit Point sul 3° contatto
   geom_vline(xintercept = 3, linetype = "dashed", color = "#C0392B", linewidth = 1) +
   annotate("text", x = 3.1, y = max(tabella_plot$Tasso_Successo), 
            label = "Optimal Exit Point", color = "#C0392B", 
            hjust = 0, fontface = "bold", size = 4.5) +
   
   geom_text(aes(label = paste0(Tasso_Successo, "%")), 
             vjust = -1.2, show.legend = FALSE, fontface = "bold", size = 3.5) +
   
   scale_color_manual(values = colori_custom, name = "Segmento") +
   scale_y_continuous(limits = c(0, max(tabella_plot$Tasso_Successo) + 5)) +
   
   theme_minimal(base_size = 14) +
   theme(
     plot.title = element_text(face = "bold", size = 16),
     legend.position = "bottom",
     panel.grid.minor = element_blank(),
     axis.title = element_text(face = "bold")
   ) +
   
   labs(
     title = "Analisi della Marketing Fatigue per Cluster",
     subtitle = "Identificazione del punto di rottura della pressione commerciale",
     x = "Numero di Contatti (Campaign)",
     y = "Tasso di Successo (%)"
   )
 
 print(p_fatigue_final)
 
 # --- 5. ESPORTAZIONE ---
 ggsave("Marketing_Fatigue_Consulenziale.png", plot = p_fatigue_final, 
        width = 10, height = 6, dpi = 300, bg = "white")
 
 
 
 # ==============================================================================
 # GRAFICO 2: ANALISI DI EFFICIENZA (STRATEGIA ATTUALE VS EARLY EXIT)
 # ==============================================================================
 
 # --- 1. PREPARAZIONE DEI DATI ---
 # Creiamo il dataframe con il confronto tra le due strategie
 df_efficienza <- data.frame(
   Strategia = c("Strategia Attuale", "Strategia Attuale", 
                 "Strategia Early Exit", "Strategia Early Exit"),
   Metrica = c("Costi Operativi", "Conversioni Ottenute", 
               "Costi Operativi", "Conversioni Ottenute"),
   Valore = c(100, 100, 30, 80) # Valori percentuali
 )
 
 # Ordiniamo le strategie per assicurarci che l'Attuale sia sempre a sinistra
 df_efficienza$Strategia <- factor(df_efficienza$Strategia, 
                                   levels = c("Strategia Attuale", "Strategia Early Exit"))
 
 # --- 2. GENERAZIONE DEL GRAFICO A BARRE RAGGRUPPATE ---
 p_efficienza <- ggplot(df_efficienza, aes(x = Metrica, y = Valore, fill = Strategia)) +
   
   # Barre raggruppate (position_dodge) con bordo bianco per pulizia
   geom_col(position = position_dodge(width = 0.8), width = 0.7, color = "white") +
   
   # Aggiunta delle etichette percentuali sopra le barre
   geom_text(aes(label = paste0(Valore, "%")), 
             position = position_dodge(width = 0.8), 
             vjust = -0.8, fontface = "bold", size = 5) +
   
   # Palette colori: Grigio per lo status quo, Verde per l'efficienza proposta
   scale_fill_manual(values = c("Strategia Attuale" = "#7F8C8D", 
                                "Strategia Early Exit" = "#27AE60")) +
   
   # Impostazione asse Y in percentuale
   scale_y_continuous(limits = c(0, 115), breaks = seq(0, 100, 25), labels = paste0(seq(0, 100, 25), "%")) +
   
   # Estetica Professionale
   theme_minimal(base_size = 14) +
   theme(
     plot.title = element_text(face = "bold", size = 16),
     plot.subtitle = element_text(color = "grey40", size = 12),
     legend.position = "bottom",
     panel.grid.major.x = element_blank(), # Rimuove griglia verticale
     axis.title = element_blank(),         # Rimuove titoli assi per pulizia
     axis.text = element_text(face = "bold")
   ) +
   
   labs(
     title = "Confronto di Efficienza: Strategia Early Exit",
     subtitle = "Impatto della riduzione della pressione commerciale su costi e risultati",
     fill = "Scenario:"
   )
 
 # Mostra il grafico
 print(p_efficienza)
 
 # --- 3. ESPORTAZIONE ALTA RISOLUZIONE ---
 ggsave("Grafico_Efficienza_Marketing.png", plot = p_efficienza, 
        width = 9, height = 7, dpi = 300, bg = "white")
 
 
 
 



#====================================================================================
#====================================================================================
#====================================================================================
#====================================================================================
#====================================================================================
#====================================================================================
#====================================================================================
#====================================================================================
#====================================================================================
#====================================================================================


























# PLOT 2.1
# --- 1. SETUP ---
# Assicurati di aver caricato tidyverse
if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)

# --- 2. CALCOLO FREQUENZE PERCENTUALI ---
df_summary <- df %>%
  group_by(y) %>%
  summarise(conteggio = n(), .groups = 'drop') %>%
  mutate(percentuale = (conteggio / sum(conteggio)) * 100)

# --- 3. CREAZIONE DEL GRAFICO (BAR CHART) ---
plot_target <- ggplot(df_summary, aes(x = y, y = percentuale, fill = y)) +
  # geom_col() è l'alternativa moderna a geom_bar(stat = "identity")
  geom_col(width = 0.6) + 
  
  # Aggiunta delle etichette percentuali sopra le barre
  geom_text(aes(label = paste0(sprintf("%.1f", percentuale), "%")), 
            vjust = -0.8,      # Sposta il testo sopra la barra
            size = 5.5,        # Grandezza del font leggibile
            fontface = "bold") +
  
  # Colori personalizzati (Grigio chiaro e Blu istituzionale)
  scale_fill_manual(values = c("no" = "lightgray", "yes" = "#2c3e50")) +
  
  # Estende l'asse Y del 10% per evitare che le etichette vengano tagliate in alto
  scale_y_continuous(limits = c(0, max(df_summary$percentuale) + 10)) +
  
  # Tema minimale e pulizia visiva
  theme_minimal(base_size = 14) + # base_size ingrandisce leggermente tutti i font
  theme(
    panel.grid.major.x = element_blank(), # Rimuove le linee di griglia verticali
    panel.grid.minor = element_blank(),   # Rimuove le linee di griglia minori
    legend.position = "none",             # Rimuove la legenda (ridondante)
    plot.title = element_text(face = "bold", hjust = 0.5, margin = margin(b = 15)) # Centra il titolo
  ) +
  
  # Titoli e Assi
  labs(
    title = "Distribuzione dell'adesione alla campagna (Variabile Target)",
    x = "Esito della proposta",
    y = "Frequenza Percentuale (%)"
  )

# Mostra il grafico nella console di RStudio
print(plot_target)

# --- 4. ESPORTAZIONE PER LA TESI ---
# Salva l'immagine in alta risoluzione nella tua directory di lavoro
ggsave(filename = "Distribuzione_Target_Bank.png", 
       plot = plot_target, 
       width = 8, 
       height = 6, 
       dpi = 300, 
       bg = "white") # Previene l'esportazione con sfondo trasparente



# PLOT 2.2
# --- 1. SETUP ---
if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)

# --- 2. CALCOLO FREQUENZE PERCENTUALI E ORDINAMENTO ---
df_poutcome <- df %>%
  group_by(poutcome) %>%
  summarise(conteggio = n(), .groups = 'drop') %>%
  mutate(percentuale = (conteggio / sum(conteggio)) * 100) %>%
  # Ordiniamo i dati per avere la barra più lunga in alto
  arrange(desc(percentuale)) %>%
  # Fissiamo l'ordine dei fattori altrimenti ggplot li metterà in ordine alfabetico
  # Usiamo rev() perché coord_flip() inverte l'ordine visivo dal basso verso l'alto
  mutate(poutcome = factor(poutcome, levels = rev(poutcome)))

# --- 3. CREAZIONE DEL GRAFICO (BAR CHART ORIZZONTALE) ---
plot_poutcome <- ggplot(df_poutcome, aes(x = poutcome, y = percentuale, fill = poutcome)) +
  geom_col(width = 0.7) +
  
  # Ruota il grafico orizzontalmente
  coord_flip() + 
  
  # Aggiunta delle etichette percentuali alla fine di ogni barra
  # hjust = -0.2 spinge il testo leggermente fuori dalla barra
  geom_text(aes(label = paste0(sprintf("%.1f", percentuale), "%")), 
            hjust = -0.2,      
            size = 5.5,        
            fontface = "bold",
            color = "black") +
  
  # Colori personalizzati per evidenziare la sproporzione
  # 'unknown' in grigio scuro opaco, gli altri in azzurro istituzionale
  scale_fill_manual(values = c(
    "unknown" = "#7f8c8d", # Grigio scuro (dull dark gray)
    "failure" = "#3498db", # Azzurro (steelblue/light blue)
    "other"   = "#3498db",
    "success" = "#3498db"
  )) +
  
  # Estende l'asse Y (che ora è orizzontale) per far spazio all'etichetta dell'81%
  scale_y_continuous(limits = c(0, max(df_poutcome$percentuale) + 15)) +
  
  # Estetica e pulizia visiva
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",             # Nessuna legenda, i colori sono auto-esplicativi
    panel.grid.major.y = element_blank(), # Rimuove le righe orizzontali superflue
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", margin = margin(b = 15))
  ) +
  
  # Titoli e Assi
  labs(
    title = "Distribuzione della variabile poutcome",
    x = "Esito precedente",
    y = "Frequenza Percentuale (%)"
  )

# Mostra il grafico
print(plot_poutcome)

# --- 4. ESPORTAZIONE PER LA TESI ---
# Salvataggio in alta risoluzione con sfondo bianco garantito
ggsave(filename = "Distribuzione_Poutcome_Bank.png", 
       plot = plot_poutcome, 
       width = 10,  # Leggermente più largo per adattarsi bene ai testi orizzontali
       height = 6, 
       dpi = 300, 
       bg = "white")


# PLOT 2.3
# --- 1. SETUP LIBRERIE ---
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("patchwork")) install.packages("patchwork") # Per unire i grafici elegantemente
if (!require("scales")) install.packages("scales")       # Per rimuovere la notazione scientifica
library(tidyverse)
library(patchwork)
library(scales)

# --- 2. TRASFORMAZIONE DEI DATI (LOG-SHIFT) ---
# Troviamo il valore minimo per effettuare lo shift
min_balance <- min(df$balance, na.rm = TRUE)

# Creiamo la nuova variabile aggiungendo la costante
df <- df %>%
  mutate(balance_log = log(balance - min_balance + 1))

# --- 3. CREAZIONE DEI GRAFICI ---

# Grafico 1: Distribuzione Originale
p1 <- ggplot(df, aes(x = balance)) +
  # Sovrapponiamo l'istogramma e la linea di densità
  geom_histogram(aes(y = after_stat(density)), bins = 50, fill = "steelblue", color = "white", alpha = 0.7) +
  geom_density(color = "#2c3e50", linewidth = 1) +
  scale_x_continuous(labels = scales::comma) + # Rimuove l'odiosa notazione 1e+05
  theme_minimal(base_size = 12) +
  labs(
    title = "Distribuzione Originale (Asimmetria Positiva)",
    x = "Saldo Originale (Euro)",
    y = "Densità"
  ) +
  theme(plot.title = element_text(face = "bold", size = 11))

# Grafico 2: Distribuzione Trasformata
p2 <- ggplot(df, aes(x = balance_log)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50, fill = "steelblue", color = "white", alpha = 0.7) +
  geom_density(color = "#2c3e50", linewidth = 1) +
  scale_x_continuous(labels = scales::comma) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Distribuzione Trasformata (Normalizzata)",
    x = "Log-Saldo Trasformato",
    y = "Densità"
  ) +
  theme(plot.title = element_text(face = "bold", size = 11))

# --- 4. COMBINAZIONE E TITOLO GENERALE ---
# Usiamo patchwork per affiancare i grafici e aggiungere un'annotazione globale
grafico_confronto <- p1 + p2 + 
  plot_annotation(
    title = "Impatto della Log-Shift Transformation sulla distribuzione del Saldo",
    theme = theme(plot.title = element_text(face = "bold", size = 16, hjust = 0.5))
  )

# Mostra il risultato nella console
print(grafico_confronto)

# --- 5. ESPORTAZIONE ALTA RISOLUZIONE ---
ggsave(filename = "Confronto_Trasformazione_Balance.png", 
       plot = grafico_confronto, 
       width = 12,    # Formato rettangolare ideale per grafici affiancati
       height = 6, 
       dpi = 300, 
       bg = "white")  # Sfondo bianco per evitare trasparenze in Word/PDF


# PLOT 2.4

# --- 1. SETUP LIBRERIE ---
if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)

# --- 2. PREPARAZIONE DATI ---
# Filtriamo il dataset per escludere 'unknown' e tenere solo i canali noti
df_filtered <- df %>%
  filter(contact %in% c("cellular", "telephone")) %>%
  # Capitalizziamo le iniziali per l'asse X per un look più pulito
  mutate(contact = str_to_title(contact))

# --- 3. CREAZIONE DEL BOXPLOT ---
plot_age_contact <- ggplot(df_filtered, aes(x = contact, y = age, fill = contact)) +
  
  # Creazione del boxplot (alpha regola la trasparenza, outlier sbiaditi per non distrarre)
  geom_boxplot(alpha = 0.8, outlier.color = "grey60", outlier.shape = 1) +
  
  # Aggiunta della Media (punto rosso scuro)
  stat_summary(fun = mean, 
               geom = "point", 
               shape = 18,        # Forma a rombo per distinguerla dagli outlier
               size = 4, 
               color = "darkred") +
  
  # Colori sobri ed eleganti scelti da te
  scale_fill_manual(values = c("Cellular" = "cadetblue", "Telephone" = "darkgoldenrod")) +
  
  # Tema pulito e rimozione della legenda (l'asse X spiega già i colori)
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 16, margin = margin(b = 5)),
    plot.subtitle = element_text(color = "grey40", size = 12, margin = margin(b = 15)),
    panel.grid.major.x = element_blank() # Rimuove le griglie verticali
  ) +
  
  # Titoli e Assi
  labs(
    title = "Distribuzione dell'Età per Canale di Contatto",
    subtitle = "Evidenza del gap generazionale tra telefonia mobile e fissa",
    x = "Tipologia di Contatto",
    y = "Età del Cliente (Anni)"
  )

# Mostra il grafico nella console
print(plot_age_contact)

# --- 4. ESPORTAZIONE ALTA RISOLUZIONE ---
# Salvataggio pronto per la tesi
ggsave(filename = "Boxplot_Eta_Contatto.png", 
       plot = plot_age_contact, 
       width = 8, 
       height = 6, 
       dpi = 300, 
       bg = "white") # Sfondo bianco per evitare conflitti con i documenti 





# PLOT 2.5
# --- 1. SETUP LIBRERIE ---
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("scales")) install.packages("scales")
library(tidyverse)
library(scales)

# --- 2. CREAZIONE DEL BOXPLOT ACCADEMICO ---
plot_outliers <- ggplot(df, aes(x = y, y = balance, fill = y)) +
  
  # Creazione del boxplot
  # outlier.size = 1 (punti piccoli)
  # outlier.alpha = 0.5 (trasparenza per gestire la sovrapposizione)
  geom_boxplot(outlier.shape = 16, 
               outlier.size = 1, 
               outlier.alpha = 0.5,
               color = "#34495e") + # Colore dei bordi scuro per definizione
  
  # Colori coerenti con la tua Figura 2.1
  scale_fill_manual(values = c("no" = "lightgray", "yes" = "#2c3e50")) +
  
  # Formattazione asse Y: rimuove notazione scientifica e usa i separatori delle migliaia
  scale_y_continuous(labels = scales::comma) +
  
  # Estetica e pulizia
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(color = "grey40", size = 12),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank() # Rimuove le griglie verticali per focus sulle classi
  ) +
  
  # Titoli e Assi
  labs(
    title = "Analisi degli Outlier: Saldo vs Sottoscrizione",
    subtitle = "Confronto della dispersione finanziaria tra sottoscrittori e non",
    x = "Adesione alla Campagna (y)",
    y = "Saldo Annuo (Dati grezzi)"
  )

# Visualizzazione
print(plot_outliers)

# --- 3. ESPORTAZIONE ALTA RISOLUZIONE ---
ggsave(filename = "Boxplot_Outlier_Raw.png", 
       plot = plot_outliers, 
       width = 8, 
       height = 7, 
       dpi = 300, 
       bg = "white")

# --- 1. SETUP E LIBRERIE ---
if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)

# Assicurati di aver eseguito il tuo codice fino a: pca_res <- prcomp(...)

# --- 2. ESTRAZIONE DINAMICA DEI DATI REALI ---
# Calcoliamo gli autovalori (deviazione standard al quadrato) e le percentuali
autovalori_reali <- pca_res$sdev^2
varianza_pct_reale <- (autovalori_reali / sum(autovalori_reali)) * 100

# Creiamo il dataframe leggendo dinamicamente il numero di componenti
df_scree_reale <- data.frame(
  PC = 1:length(autovalori_reali),
  Eigenvalue = autovalori_reali,
  Var_Pct = varianza_pct_reale
)

# Applichiamo il Criterio di Kaiser per colorare le componenti (Tieni vs Scarta)
df_scree_reale <- df_scree_reale %>%
  mutate(Da_Tenere = ifelse(Eigenvalue >= 1, "Tieni", "Scarta"))

# --- 3. CREAZIONE DELLO SCREE PLOT ---
plot_scree_reale <- ggplot(df_scree_reale, aes(x = PC, y = Eigenvalue)) +
  
  # Linea di tendenza in background
  geom_line(color = "grey70", linewidth = 1) +
  
  # Punti colorati in base alla decisione di Kaiser
  geom_point(aes(color = Da_Tenere), size = 4) +
  
  # Etichette delle percentuali (solo sulle PC selezionate per pulizia visiva)
  geom_text(aes(label = ifelse(Da_Tenere == "Tieni", paste0(sprintf("%.1f", Var_Pct), "%"), "")), 
            vjust = -1.5, 
            size = 4, 
            fontface = "bold", 
            color = "#2c3e50") +
  
  # Linea orizzontale per il Criterio di Kaiser (Autovalore = 1)
  geom_hline(yintercept = 1, linetype = "dashed", color = "darkred", linewidth = 1) +
  
  # Annotazione per la linea di Kaiser posizionata strategicamente
  annotate("text", x = max(df_scree_reale$PC) - 1.5, y = 1.05, 
           label = "Criterio di Kaiser (Eigenvalue = 1)", 
           color = "darkred", size = 4, fontface = "italic") +
  
  # Estetica e palette
  scale_color_manual(values = c("Tieni" = "#2c3e50", "Scarta" = "lightgray")) +
  scale_x_continuous(breaks = 1:max(df_scree_reale$PC)) + 
  scale_y_continuous(limits = c(0, max(df_scree_reale$Eigenvalue) + 0.5)) + 
  
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none", 
    plot.title = element_text(face = "bold", size = 16, margin = margin(b = 10)),
    panel.grid.minor = element_blank()
  ) +
  
  labs(
    title = "Scree Plot: Analisi della Varianza Spiegata",
    x = "Componenti Principali (PC)",
    y = "Autovalore (Eigenvalue)"
  )

# Visualizza il grafico
print(plot_scree_reale)

# --- 4. ESPORTAZIONE ALTA RISOLUZIONE ---
ggsave(filename = "Scree_Plot_Dati_Reali.png", 
       plot = plot_scree_reale, 
       width = 9, 
       height = 6, 
       dpi = 300, 
       bg = "white")


# PLOT 3.2 
# --- 1. SETUP LIBRERIE ---
if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)

# --- 2. ESTRAZIONE DATI REALI DAL TUO MODELLO PCA ---
# Qui diciamo a R di prendere i veri "pesi" (rotation) dal tuo oggetto pca_res
# Estraiamo tutte le righe (variabili) e le prime 3 colonne (PC1, PC2, PC3)
loadings_reali <- as.data.frame(pca_res$rotation[, 1:3])

# Aggiungiamo una colonna con i nomi delle variabili (presi dai nomi delle righe)
loadings_reali$Variable <- rownames(loadings_reali)

# Trasformiamo i dati nel formato "Long" necessario per la Heatmap
df_loadings_long <- loadings_reali %>%
  pivot_longer(cols = starts_with("PC"), 
               names_to = "Component", 
               values_to = "Loading") %>%
  # Ordiniamo le variabili per averle raggruppate in modo logico nel grafico
  mutate(Variable = factor(Variable, levels = rev(sort(unique(Variable)))))


# --- 3. CREAZIONE DELLA HEATMAP CON I TUOI DATI ---
plot_heatmap <- ggplot(df_loadings_long, aes(x = Component, y = Variable, fill = Loading)) +
  
  # Creazione delle celle
  geom_tile(color = "white", linewidth = 0.8) +
  
  # Aggiunta dei valori numerici REALI arrotondati a 2 decimali
  # Il colore del testo (bianco/nero) si adatta automaticamente per leggibilità
  geom_text(aes(label = sprintf("%.2f", Loading), 
                color = abs(Loading) > 0.4), 
            size = 5, fontface = "bold") +
  
  scale_color_manual(values = c("TRUE" = "white", "FALSE" = "grey20"), guide = "none") +
  
  # Palette divergente (Rosso = Negativo, Bianco = Zero, Blu = Positivo)
  scale_fill_gradient2(
    low = "#b2182b",      
    mid = "#f7f7f7",      
    high = "#2166ac",     
    midpoint = 0,         
    name = "Peso\n(Loading)"
  ) +
  
  # Estetica pulita per la tesi
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16, margin = margin(b = 15)),
    axis.text.x = element_text(face = "bold", size = 12),
    axis.text.y = element_text(face = "bold", size = 12),
    panel.grid = element_blank(), 
    axis.ticks = element_blank()  
  ) +
  
  labs(
    title = "Heatmap dei Loadings: Interpretazione dei Fattori Latenti",
    x = "Componenti Principali",
    y = "Variabili Originali"
  )

# Mostra il grafico con i tuoi dati reali
print(plot_heatmap)

# --- 4. ESPORTAZIONE ---
ggsave(filename = "Heatmap_Loadings_Reali.png", 
       plot = plot_heatmap, 
       width = 8, 
       height = 7, 
       dpi = 300, 
       bg = "white")


#==============================================================================
#==============================================================================
#==============================================================================
#==============================================================================
#==============================================================================
#     16/05/2026
#==============================================================================
#==============================================================================
#==============================================================================
#==============================================================================
#==============================================================================

# ==============================================================================
# ANALISI DI REGRESSIONE LOGISTICA: PCR & MARKETING FATIGUE
# ==============================================================================

# --- 1. DATAFRAME PREPARATION ---
# Creiamo df_regressione unendo il target, la variabile campaign e le 5 PC.
# Presumiamo che il tuo dataframe originale pulito si chiami 'df_clean' 
# e l'oggetto della PCA si chiami 'pca_res'.

df_regressione <- data.frame(
  # Codifichiamo il target: 1 se "yes", 0 se "no"
  target = ifelse(df_clean$y == "yes", 1, 0),
  
  # Variabile quantitativa dei contatti
  campaign = df_clean$campaign,
  
  # Estraiamo i PC scores per le prime 5 componenti
  PC1 = pca_res$x[, 1],
  PC2 = pca_res$x[, 2],
  PC3 = pca_res$x[, 3],
  PC4 = pca_res$x[, 4],
  PC5 = pca_res$x[, 5]
)

# Controllo veloce della struttura
cat("--- Struttura del Dataframe per la Regressione ---\n")
str(df_regressione)


# --- 2. STIMA DEI MODELLI (GLM) ---
# Modello Ristretto (Lineare)
modello_lineare <- glm(target ~ PC1 + PC2 + PC3 + PC4 + PC5 + campaign, 
                       data = df_regressione, 
                       family = binomial(link = "logit"))

# Modello Non Ristretto (Quadratico)
# Usiamo I() per isolare e calcolare il quadrato matematico di campaign
modello_quadratico <- glm(target ~ PC1 + PC2 + PC3 + PC4 + PC5 + campaign + I(campaign^2), 
                          data = df_regressione, 
                          family = binomial(link = "logit"))


# --- 3. LIKELIHOOD RATIO TEST (LRT) ---
# Confrontiamo i due modelli per vedere se il termine quadratico aggiunge 
# un potere esplicativo statisticamente significativo.
cat("\n--- Likelihood Ratio Test (LRT) ---\n")
test_lrt <- anova(modello_lineare, modello_quadratico, test = "Chisq")
print(test_lrt)
# NOTA: Se il p-value (Pr(>Chi)) è < 0.05, la relazione non lineare è confermata.


# --- 4. CALCOLO DEL TURNING POINT (MASSIMO) ---
# Estraiamo i coefficienti (Beta) dal modello quadratico
beta_campaign <- coef(modello_quadratico)["campaign"]
beta_campaign_sq <- coef(modello_quadratico)["I(campaign^2)"]

# Calcoliamo il vertice della parabola usando la formula econometrica
turning_point <- -beta_campaign / (2 * beta_campaign_sq)

cat("\n--- Calcolo del Turning Point (Punto di Rottura) ---\n")
cat("Coefficiente Lineare (Beta1):", round(beta_campaign, 5), "\n")
cat("Coefficiente Quadratico (Beta2):", round(beta_campaign_sq, 5), "\n")
cat("--------------------------------------------------\n")
cat("Il numero ottimale massimo di contatti è:", round(turning_point, 2), "\n")
cat("Oltre questo limite, l'effetto marginale diventa negativo.\n")


# --- 5. INTERPRETAZIONE DEI RISULTATI (ODDS RATIO E P-VALUE) ---
# Creiamo una funzione rapida per estrarre Odds Ratio, Intervalli di Confidenza e P-value
estrai_risultati <- function(modello) {
  # Calcolo Odds Ratio (e^Beta)
  or <- exp(coef(modello))
  
  # Estrazione dei p-value dal summary del modello
  p_values <- summary(modello)$coefficients[, 4]
  
  # Creazione di un dataframe riassuntivo
  risultati <- data.frame(
    Odds_Ratio = round(or, 3),
    P_Value = format.pval(p_values, digits = 3, eps = 0.001)
  )
  return(risultati)
}

cat("\n--- Risultati Modello Ristretto (Lineare) ---\n")
print(summary(modello_lineare)$coefficients) # Per vedere le stelle di significatività
cat("\nOdds Ratios:\n")
print(estrai_risultati(modello_lineare))

cat("\n--- Risultati Modello Non Ristretto (Quadratico) ---\n")
print(summary(modello_quadratico)$coefficients) # Per vedere le stelle di significatività
cat("\nOdds Ratios:\n")
print(estrai_risultati(modello_quadratico))















# STRADA B
# ==============================================================================
# ANALISI DI REGRESSIONE LOGISTICA: CLUSTERING (PERSONAS) & MARKETING FATIGUE
# ==============================================================================

# --- 1. DATAFRAME PREPARATION ---
# Creiamo il dataframe per la regressione basata sui cluster.
# Presumiamo che 'df_clean' contenga target e campaign, 
# e 'df_pca_final' contenga le assegnazioni del clustering.

df_regressione_cluster <- data.frame(
  # Variabile target dicotomica (1 = success, 0 = failure)
  target = ifelse(df_clean$y == "yes", 1, 0),
  
  # Pressione commerciale (numero di contatti)
  campaign = df_clean$campaign,
  
  # Variabile fattoriale del clustering
  cluster = as.factor(df_pca_final$cluster)
)

# IMPOSTAZIONE DELLA BASELINE (Reference Group)
# Forziamo R a usare il Cluster 1 come base di confronto per calcolare 
# gli Odds Ratio del Cluster 2 e del Cluster 3 rispetto ad esso.
df_regressione_cluster$cluster <- relevel(df_regressione_cluster$cluster, ref = "1")

cat("--- Struttura del Dataframe: Modello sui Cluster ---\n")
str(df_regressione_cluster)


# --- 2. STIMA DEI MODELLI (GLM) ---
# Modello Ristretto (Lineare sui Cluster)
# Spiega la probabilità di sottoscrizione usando l'appartenenza al cluster e i contatti lineari
modello_cluster_lineare <- glm(target ~ cluster + campaign, 
                               data = df_regressione_cluster, 
                               family = binomial(link = "logit"))

# Modello Non Ristretto (Quadratico sui Cluster)
# Aggiunge il termine quadratico per confermare la parabola della Marketing Fatigue
modello_cluster_quadratico <- glm(target ~ cluster + campaign + I(campaign^2), 
                                  data = df_regressione_cluster, 
                                  family = binomial(link = "logit"))


# --- 3. LIKELIHOOD RATIO TEST (LRT) ---
# Testiamo se la parabola spiega la varianza meglio della semplice linea retta
cat("\n--- Likelihood Ratio Test (LRT) sui Modelli Cluster ---\n")
test_lrt_cluster <- anova(modello_cluster_lineare, modello_cluster_quadratico, test = "Chisq")
print(test_lrt_cluster)


# --- 4. INTERPRETAZIONE DEI RISULTATI E ODDS RATIO ---
# Funzione per estrarre OR e P-value puliti
estrai_risultati_cluster <- function(modello) {
  # Calcolo Odds Ratio esportando i coefficienti dall'esponenziale
  or <- exp(coef(modello))
  
  # Estrazione dei p-value per valutare la significatività
  p_values <- summary(modello)$coefficients[, 4]
  
  # Output combinato
  risultati <- data.frame(
    Odds_Ratio = round(or, 3),
    P_Value = format.pval(p_values, digits = 3, eps = 0.001)
  )
  return(risultati)
}

cat("\n--- Risultati Modello Ristretto (Cluster + Lineare) ---\n")
print(summary(modello_cluster_lineare)$coefficients)
cat("\nOdds Ratios:\n")
print(estrai_risultati_cluster(modello_cluster_lineare))

cat("\n--- Risultati Modello Non Ristretto (Cluster + Quadratico) ---\n")
print(summary(modello_cluster_quadratico)$coefficients)
cat("\nOdds Ratios:\n")
print(estrai_risultati_cluster(modello_cluster_quadratico))

# --- CALCOLO DEL TURNING POINT (Solo per confronto con Strada A) ---
beta_camp_clust <- coef(modello_cluster_quadratico)["campaign"]
beta_camp_sq_clust <- coef(modello_cluster_quadratico)["I(campaign^2)"]
turning_point_clust <- -beta_camp_clust / (2 * beta_camp_sq_clust)

cat("\n--- Turning Point (Modello Cluster) ---\n")
cat("Punto di rottura calcolato:", round(turning_point_clust, 2), "contatti\n")


# CONFRONTO AUC, ROC!!!!!!

# ==============================================================================
# PHASE 5: MODEL ASSESSMENT & PREDICTIVE VALIDATION (STRADA A VS STRADA B)
# ==============================================================================

# --- 1. SETUP LIBRERIE ---
if (!require("pROC")) install.packages("pROC", dependencies = TRUE)
library(pROC)

# Sincronizziamo il target reale per evitare disallineamenti nelle matrici
# Entrambi i dataframe precedenti usano lo stesso ordine di righe di df_clean
target_reale <- df_regressione$target 


# ==============================================================================
# 1. CONFRONTO AIC (AKAIKE INFORMATION CRITERION)
# ==============================================================================
cat("--- 1. CONFRONTO CRITERIO DI INFORMAZIONE (AIC) ---\n")
cat("AIC Modello PCA (Strada A):     ", round(AIC(modello_quadratico), 2), "\n")
cat("AIC Modello Cluster (Strada B): ", round(AIC(modello_cluster_quadratico), 2), "\n")
cat("Nota: Il modello con l'AIC PIÙ BASSO è quello che offre il miglior compromesso tra bontà di adattamento e parsimonia.\n\n")


# ==============================================================================
# 2. GENERAZIONE DELLE PROBABILITÀ PREVISTE
# ==============================================================================
# type = "response" estrae le probabilità (P) comprese tra 0 e 1, non i log-odds
prob_pca     <- predict(modello_quadratico, type = "response")
prob_cluster <- predict(modello_cluster_quadratico, type = "response")


# ==============================================================================
# 3. MATRICI DI CONFUSIONE E METRICHE DI PERFORMANCE (SOGLIA 0.5)
# ==============================================================================
calcola_metriche <- function(probabilita, target, nome_modello) {
  # Classificazione binaria basata sulla soglia standard 0.5
  predetti <- ifelse(probabilita > 0.5, 1, 0)
  
  # Creazione della matrice di confusione (Tabella di contingenza)
  matrice <- table(Predetti = predetti, Reali = target)
  
  # Estrazione dei componenti (gestendo i casi in cui manchino righe o colonne)
  TN <- matrice["0", "0"]
  FP <- if("1" %in% rownames(matrice)) matrice["1", "0"] else 0
  FN <- matrice["0", "1"]
  TP <- if("1" %in% rownames(matrice)) matrice["1", "1"] else 0
  
  # Calcolo delle metriche
  accuracy    <- (TP + TN) / (TP + TN + FP + FN)
  sensitivity <- TP / (TP + FN) # Recall
  specificity <- TN / (TN + FP)
  
  cat("--- Matrice di Confusione:", nome_modello, "---\n")
  print(matrice)
  cat("Accuracy (Accuratezza Globale): ", round(accuracy * 100, 2), "%\n")
  cat("Sensitivity (Tasso di Vero Sì): ", round(sensitivity * 100, 2), "%\n")
  cat("Specificity (Tasso di Vero No): ", round(specificity * 100, 2), "%\n\n")
}

calcola_metriche(prob_pca, target_reale, "Modello PCA (Strada A)")
calcola_metriche(prob_cluster, target_reale, "Modello Cluster (Strada B)")


# ==============================================================================
# 4. CURVA ROC E CALCOLO AUC
# ==============================================================================
# Calcolo degli oggetti ROC tramite il pacchetto pROC
roc_pca     <- roc(target_reale, prob_pca, quiet = TRUE)
roc_cluster <- roc(target_reale, prob_cluster, quiet = TRUE)

cat("--- 2. AREA UNDER THE CURVE (AUC) ---\n")
cat("AUC Modello PCA (Strada A):     ", round(auc(roc_pca), 4), "\n")
cat("AUC Modello Cluster (Strada B): ", round(auc(roc_cluster), 4), "\n\n")

# GENERAZIONE DEL GRAFICO SOVRAPPOSTO
# Prepariamo l'ambiente grafico su RStudio
plot(roc_pca, col = "#2166ac", lwd = 3, main = "Confronto Curve ROC (Model Assessment)")
plot(roc_cluster, col = "#b2182b", lwd = 3, add = TRUE) # add = TRUE sovrappone il secondo grafico

# Aggiungiamo la linea diagonale del caso (Soglia di non discriminazione)
abline(a = 0, b = 1, linetype = "dashed", col = "grey50")

# Aggiungiamo la legenda istituzionale
legend("bottomright", 
       legend = c(
         paste0("Strada A: Modello PCA (AUC = ", round(auc(roc_pca), 3), ")"),
         paste0("Strada B: Modello Cluster (AUC = ", round(auc(roc_cluster), 3), ")")
       ), 
       col = c("#2166ac", "#b2182b"), 
       lwd = 3, 
       bty = "n") # Rimuove il bordo della legenda per pulizia visiva

# ESPORTAZIONE IN ALTA RISOLUZIONE
# Usiamo i comandi nativi per i plot tradizionali (base R)
png(filename = "Confronto_Curve_ROC.png", width = 8, height = 8, units = "in", res = 300)
plot(roc_pca, col = "#2166ac", lwd = 3, main = "Confronto Curve ROC (Model Assessment)")
plot(roc_cluster, col = "#b2182b", lwd = 3, add = TRUE)
abline(a = 0, b = 1, linetype = "dashed", col = "grey50")
legend("bottomright", 
       legend = c(paste0("Strada A: Modello PCA (AUC = ", round(auc(roc_pca), 3), ")"),
                  paste0("Strada B: Modello Cluster (AUC = ", round(auc(roc_cluster), 3), ")")), 
       col = c("#2166ac", "#b2182b"), lwd = 3, bty = "n")
dev.off()




# ==============================================================================
# PHASE 6: ADVANCED MODELING - SMOTE (VERSIONE CON SMOTEFAMILY)
# ==============================================================================

# --- 1. SETUP LIBRERIE ALTERNATIVE ---
if (!require("smotefamily")) install.packages("smotefamily", dependencies = TRUE)
if (!require("pROC")) install.packages("pROC", dependencies = TRUE)

library(smotefamily)
library(pROC)

# Assicuriamoci che il target sia un fattore nel dataframe originale
df_regressione$target <- as.factor(df_regressione$target)


# ==============================================================================
# 1. DATA SPLITTING (TRAIN/TEST SPLIT RIGOROSO)
# ==============================================================================
set.seed(123) 
indici_test <- sample(1:nrow(df_regressione), size = 5000)

test_set  <- df_regressione[indici_test, ]
train_set <- df_regressione[-indici_test, ]

cat("--- Distribuzione Target PRIMA dello SMOTE ---\n")
print(table(train_set$target))


# ==============================================================================
# 2. APPLICAZIONE DI SMOTE CON 'SMOTEFAMILY' (SOLO SUL TRAIN SET)
# ==============================================================================
cat("\n--- Applicazione Algoritmo SMOTE in corso... ---\n")

# Il pacchetto smotefamily richiede di separare le "x" (predittori) dalla "y" (target)
predittori_train <- train_set %>% select(-target)
target_train     <- train_set$target

# Eseguiamo lo SMOTE
# dup_size = 3 crea 3 esempi sintetici per ogni esempio della classe minoritaria
set.seed(123)
smote_output <- SMOTE(X = predittori_train, target = target_train, K = 5, dup_size = 3)

# Estraiamo il nuovo dataframe bilanciato dall'output della funzione
train_set_bilanciato <- smote_output$data

# Attenzione: smotefamily rinomina automaticamente la colonna target in "class". 
# La riportiamo al nome originale e la riconvertiamo in factor per la regressione
train_set_bilanciato <- train_set_bilanciato %>%
  rename(target = class) %>%
  mutate(target = as.factor(target))

cat("\n--- Distribuzione Target DOPO lo SMOTE ---\n")
print(table(train_set_bilanciato$target))
cat("In percentuale:\n")
print(prop.table(table(train_set_bilanciato$target)) * 100)

# ==============================================================================
# Da qui in poi (Addestramento del Modello e Validazione sul Test Set) 
# il codice precedente che ti avevo inviato rimane ESATTAMENTE lo stesso!
# ==============================================================================









# ==============================================================================
# 3. ADDESTRAMENTO DEL MODELLO (SUL TRAINING SET BILANCIATO)
# ==============================================================================
cat("\n--- Addestramento Modello su Train Set Bilanciato ---\n")

# Allentiamo il modello quadratico (Strada A) sui dati riequilibrati dallo SMOTE
modello_smote <- glm(target ~ PC1 + PC2 + PC3 + PC4 + PC5 + campaign + I(campaign^2), 
                     data = train_set_bilanciato, 
                     family = binomial(link = "logit"))


# ==============================================================================
# 4. VALIDAZIONE PREDITTIVA (SUL TEST SET REALE DA 5.000 RIGHE)
# ==============================================================================
cat("\n--- Validazione Predittiva sul Test Set (Dati Reali) ---\n")

# Calcoliamo le probabilità previste sul Test Set (che lo SMOTE NON ha mai visto)
prob_previsioni_smote <- predict(modello_smote, newdata = test_set, type = "response")

# Convertiamo il fattore target del Test Set in formato numerico (0/1) per i calcoli
test_target_reale <- as.numeric(as.character(test_set$target))

# --- A. MATRICE DI CONFUSIONE (Soglia standard 0.5) ---
predetti_smote <- ifelse(prob_previsioni_smote > 0.5, 1, 0)
matrice_smote <- table(Predetti = predetti_smote, Reali = test_target_reale)

# Estrazione dinamica sicura (previene errori se la matrice manca di una colonna/riga)
TN_s <- if("0" %in% rownames(matrice_smote) & "0" %in% colnames(matrice_smote)) matrice_smote["0", "0"] else 0
FP_s <- if("1" %in% rownames(matrice_smote) & "0" %in% colnames(matrice_smote)) matrice_smote["1", "0"] else 0
FN_s <- if("0" %in% rownames(matrice_smote) & "1" %in% colnames(matrice_smote)) matrice_smote["0", "1"] else 0
TP_s <- if("1" %in% rownames(matrice_smote) & "1" %in% colnames(matrice_smote)) matrice_smote["1", "1"] else 0

# Calcolo metriche chiave
accuracy_s    <- (TP_s + TN_s) / (TP_s + TN_s + FP_s + FN_s)
sensitivity_s <- TP_s / (TP_s + FN_s) # La metrica più importante (Recall)
specificity_s <- TN_s / (TN_s + FP_s)

# Stampa a schermo
cat("\n--- PERFORMANCE DEL MODELLO OTTIMIZZATO (SMOTE) ---\n")
print(matrice_smote)
cat("\nAccuracy (Accuratezza Globale): ", round(accuracy_s * 100, 2), "%\n")
cat("Sensitivity (Tasso di Vero Sì): ", round(sensitivity_s * 100, 2), "%\n")
cat("Specificity (Tasso di Vero No): ", round(specificity_s * 100, 2), "%\n")


# --- B. CURVA ROC E AUC ---
# Calcoliamo l'Area Under the Curve (AUC)
roc_smote <- roc(test_target_reale, prob_previsioni_smote, quiet = TRUE)
cat("\nAUC del Modello con SMOTE:      ", round(auc(roc_smote), 4), "\n\n")

# Mostra il grafico immediatamente nel pannello di RStudio
plot(roc_smote, col = "#27AE60", lwd = 3, main = "Curva ROC - Modello Ottimizzato (SMOTE)")
abline(a = 0, b = 1, linetype = "dashed", col = "grey50")
legend("bottomright", 
       legend = paste0("PCA + SMOTE (AUC = ", round(auc(roc_smote), 3), ")"), 
       col = "#27AE60", lwd = 3, bty = "n")

# ESPORTAZIONE GRAFICO CURVA ROC PER LA TESI (Alta Risoluzione)
png(filename = "Curva_ROC_SMOTE_Finale.png", width = 8, height = 8, units = "in", res = 300)
plot(roc_smote, col = "#27AE60", lwd = 3, main = "Curva ROC - Modello Ottimizzato (SMOTE)")
abline(a = 0, b = 1, linetype = "dashed", col = "grey50")
legend("bottomright", 
       legend = paste0("PCA + SMOTE (AUC = ", round(auc(roc_smote), 3), ")"), 
       col = "#27AE60", lwd = 3, bty = "n")
dev.off()





# ==============================================================================
# PHASE 7: SOGLIE OTTIMALI E EXPECTED VALUE FRAMEWORK (PROFIT CURVE)
# ==============================================================================

# --- SETUP LIBRERIE ---
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("scales")) install.packages("scales")
library(ggplot2)
library(scales)

cat("\n--- INIZIALIZZAZIONE ANALISI COSTI-BENEFICI ---\n")

# ==============================================================================
# 1. INIZIALIZZAZIONE MATRICE E VETTORI
# ========================-=====================================================
# Matrice Costi-Benefici (Scenario Macroeconomico Portogallo 2008-2010)
val_TP  <- 120.00  # Valore Vero Positivo (Net Interest Margin)
cost_FP <- -0.50   # Costo Falso Positivo (Costo chiamata a vuoto)
val_TN  <- 0.00    # Nessun costo/ricavo
val_FN  <- 0.00    # Mancato guadagno (costo opportunità, formalmente 0 nel calcolo contabile)

# Sequenza di cut-off da testare
soglie <- seq(0.01, 0.99, by = 0.01)

# Inizializziamo un dataframe vuoto per ospitare i risultati
df_soglie <- data.frame(
  Soglia = soglie,
  TP = numeric(length(soglie)),
  FP = numeric(length(soglie)),
  TN = numeric(length(soglie)),
  FN = numeric(length(soglie)),
  Sensitivity = numeric(length(soglie)),
  Specificity = numeric(length(soglie)),
  Youden = numeric(length(soglie)),
  Profitto = numeric(length(soglie))
)

# ==============================================================================
# 2. CALCOLO METRICHE PER OGNI SOGLIA
# ==============================================================================
cat("Calcolo metriche su", length(soglie), "cut-off differenti in corso...\n")

for (i in seq_along(soglie)) {
  thr <- soglie[i]
  
  # Classificazione binaria basata sulla soglia iterativa
  predetti <- ifelse(prob_previsioni_smote >= thr, 1, 0)
  
  # Elementi della Matrice di Confusione
  TP <- sum(predetti == 1 & test_target_reale == 1)
  FP <- sum(predetti == 1 & test_target_reale == 0)
  TN <- sum(predetti == 0 & test_target_reale == 0)
  FN <- sum(predetti == 0 & test_target_reale == 1)
  
  # Calcolo Metriche Statistiche (con protezione per divisione per zero)
  Sens <- ifelse((TP + FN) > 0, TP / (TP + FN), 0)
  Spec <- ifelse((TN + FP) > 0, TN / (TN + FP), 0)
  Youden <- Sens + Spec - 1
  
  # Calcolo Profitto (Expected Value)
  Profit <- (TP * val_TP) + (FP * cost_FP) + (TN * val_TN) + (FN * val_FN)
  
  # Salvataggio nel dataframe
  df_soglie$TP[i] <- TP
  df_soglie$FP[i] <- FP
  df_soglie$TN[i] <- TN
  df_soglie$FN[i] <- FN
  df_soglie$Sensitivity[i] <- Sens
  df_soglie$Specificity[i] <- Spec
  df_soglie$Youden[i] <- Youden
  df_soglie$Profitto[i] <- Profit
}


# ==============================================================================
# 3. ESTRAZIONE DEI MASSIMI (STATISTICO VS BUSINESS)
# ==============================================================================
# A. Ottimo Statistico (Massimizza l'Indice di Youden)
idx_youden <- which.max(df_soglie$Youden)
soglia_youden <- df_soglie$Soglia[idx_youden]
max_youden <- df_soglie$Youden[idx_youden]

# B. Ottimo di Business (Massimizza il Profitto)
idx_profitto <- which.max(df_soglie$Profitto)
soglia_profitto <- df_soglie$Soglia[idx_profitto]
max_profitto <- df_soglie$Profitto[idx_profitto]

cat("\n--- RISULTATI FINALI ---\n")
cat("1. SOGLIA OTTIMALE STATISTICA (Indice di Youden)\n")
cat("   - Cut-off ideale: ", soglia_youden, "\n")
cat("   - Indice J:       ", round(max_youden, 4), "\n\n")

cat("2. SOGLIA OTTIMALE DI BUSINESS (Expected Value)\n")
cat("   - Cut-off ideale: ", soglia_profitto, "\n")
cat("   - Profitto Max:   ", max_profitto, "€\n\n")


# ==============================================================================
# 4. VISUALIZZAZIONE GRAFICA (PROFIT CURVE)
# ==============================================================================
plot_profit <- ggplot(df_soglie, aes(x = Soglia, y = Profitto)) +
  
  # Linea principale della curva di profitto
  geom_line(color = "#2c3e50", linewidth = 1.3) +
  
  # Linea verticale per la soglia di business ottimale
  geom_vline(xintercept = soglia_profitto, linetype = "dashed", color = "#27AE60", linewidth = 1) +
  
  # Punto di Massimo Profitto
  geom_point(aes(x = soglia_profitto, y = max_profitto), color = "#27AE60", size = 4) +
  
  # Annotazione del valore di picco
  annotate("text", x = soglia_profitto + 0.03, y = max_profitto * 0.95, 
           label = paste0("Soglia Ottimale: ", soglia_profitto, "\nMax Profitto: ", format(max_profitto, big.mark=".", decimal.mark=","), " €"), 
           hjust = 0, color = "#27AE60", fontface = "bold", size = 4.5) +
  
  # Estetica e Scale
  scale_x_continuous(breaks = seq(0, 1, by = 0.1)) +
  scale_y_continuous(labels = scales::comma_format(big.mark = ".", decimal.mark = ",")) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16, margin = margin(b = 10)),
    plot.subtitle = element_text(color = "grey40", size = 12, margin = margin(b = 15)),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold")
  ) +
  
  # Titoli e labels
  labs(
    title = "Curva di Profitto (Expected Value Framework)",
    subtitle = paste0("Massimizzazione del ROI basata sulla Matrice Costi-Benefici (TP = 140€, FP = -0.50€)"),
    x = "Soglia di Classificazione (Cut-off P > x)",
    y = "Profitto Atteso Totale (€)"
  )

# Mostra il grafico nella sessione R
print(plot_profit)

# Esporta in alta risoluzione per il documento di tesi
ggsave("Profit_Curve_Finale.png", plot = plot_profit, width = 10, height = 6, dpi = 300, bg = "white")

cat("\n[OK] Analisi completata. Il grafico 'Profit_Curve_Finale.png' è stato salvato.\n")





# ==============================================================================
# PARAGRAFO 5.3: COEFFICIENT PLOT (CONFRONTO ODDS RATIO STRADA A VS STRADA B)
# ==============================================================================

# --- 1. SETUP LIBRERIE ---
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("broom")) install.packages("broom") # Essenziale per estrarre dati dai modelli

library(tidyverse)
library(broom)

cat("\n--- Estrazione Dati e Generazione Coefficient Plot in corso... ---\n")

# ==============================================================================
# 2. ESTRAZIONE DATI E CALCOLO ODDS RATIO
# ==============================================================================
# La funzione tidy() estrae i coefficienti e i p-value.
# conf.int = TRUE calcola gli intervalli di confidenza al 95%.
# exponentiate = TRUE converte matematicamente i log-odds in Odds Ratio (e^Beta).

dati_pca <- tidy(modello_quadratico, conf.int = TRUE, exponentiate = TRUE) %>%
  mutate(Modello = "Strada A: PCA")

dati_cluster <- tidy(modello_cluster_quadratico, conf.int = TRUE, exponentiate = TRUE) %>%
  mutate(Modello = "Strada B: Cluster")


# ==============================================================================
# 3. CREAZIONE DATAFRAME COMBINATO E FILTRAGGIO
# ==============================================================================
df_plot <- bind_rows(dati_pca, dati_cluster) %>%
  # Escludiamo l'Intercetta e la Marketing Fatigue (trattata altrove)
  filter(!term %in% c("(Intercept)", "campaign", "I(campaign^2)")) %>%
  
  # Pulizia estetica dei nomi delle variabili per il grafico
  mutate(term = str_replace(term, "cluster", "Cluster "))

# Ordiniamo le variabili per avere un grafico più leggibile (opzionale ma consigliato)
df_plot$term <- factor(df_plot$term, levels = rev(sort(unique(df_plot$term))))


# ==============================================================================
# 4. GENERAZIONE DEL GRAFICO (FOREST PLOT)
# ==============================================================================
plot_coef <- ggplot(df_plot, aes(x = estimate, y = term, color = Modello)) +
  
  # Linea di neutralità (Odds Ratio = 1)
  geom_vline(xintercept = 1, linetype = "dashed", color = "black", linewidth = 0.8) +
  
  # Punti e intervalli di confidenza (Pointrange)
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high), 
                  position = position_dodge(width = 0.5), 
                  size = 0.8, linewidth = 1) +
  
  # Colori eleganti e formali: Blu scuro e Grigio antracite
  scale_color_manual(values = c("Strada A: PCA" = "#2C3E50", "Strada B: Cluster" = "#5D6D7E")) +
  
  # Estetica minimalista
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16, margin = margin(b = 10)),
    plot.subtitle = element_text(color = "grey40", size = 12, margin = margin(b = 15)),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(linetype = "dotted", color = "grey80"),
    axis.title = element_text(face = "bold"),
    legend.position = "bottom",
    legend.title = element_blank()
  ) +
  
  # Titoli e Assi
  labs(
    title = "Confronto degli Odds Ratio: Modello PCA vs Clustering",
    subtitle = "Intervalli di Confidenza al 95%. Valori < 1 indicano impatto negativo, > 1 positivo.",
    x = "Odds Ratio (Scala Esponenziale)",
    y = "Variabili Predittive"
  )

# Mostra il grafico nella console di RStudio
print(plot_coef)

# ==============================================================================
# 5. ESPORTAZIONE ALTA RISOLUZIONE
# ==============================================================================
ggsave("Coefficient_Plot_Modelli.png", plot = plot_coef, width = 10, height = 7, dpi = 300, bg = "white")

cat("\n[OK] Coefficient Plot generato ed esportato con successo come 'Coefficient_Plot_Modelli.png'.\n")


# ==============================================================================
# PARAGRAFO 5.5: CONFRONTO CURVE ROC (STRADA A VS STRADA B) PRE-SMOTE
# ==============================================================================

# --- 1. SETUP LIBRERIE ---
if (!require("pROC")) install.packages("pROC", dependencies = TRUE)
if (!require("ggplot2")) install.packages("ggplot2", dependencies = TRUE)

library(pROC)
library(ggplot2)

cat("\n--- Estrazione probabilità e calcolo Curve ROC in corso... ---\n")

# ==============================================================================
# 2. ESTRAZIONE DATI E CALCOLO AUC
# ==============================================================================
# Estraiamo le probabilità previste (P) direttamente dai modelli già in memoria
prob_pca     <- predict(modello_quadratico, type = "response")
prob_cluster <- predict(modello_cluster_quadratico, type = "response")

# Recuperiamo il target reale
target_reale <- df_regressione$target

# Generiamo gli oggetti ROC
roc_pca     <- roc(target_reale, prob_pca, quiet = TRUE)
roc_cluster <- roc(target_reale, prob_cluster, quiet = TRUE)

# Estraiamo automaticamente i valori esatti dell'AUC arrotondati a 4 decimali
auc_pca     <- round(as.numeric(auc(roc_pca)), 4)
auc_cluster <- round(as.numeric(auc(roc_cluster)), 4)

# Costruiamo le etichette per la legenda (inserendo l'AUC estratto)
label_pca     <- paste0("Strada A: Modello PCA (AUC = ", auc_pca, ")")
label_cluster <- paste0("Strada B: Modello Cluster (AUC = ", auc_cluster, ")")


# ==============================================================================
# 3. GENERAZIONE DEL GRAFICO (GGROC)
# ==============================================================================
# Uniamo i due oggetti ROC in una lista per pasarli a ggroc.
# L'argomento legacy.axes = TRUE assicura che l'asse X vada da 0 a 1 (1 - Specificity)
plot_roc <- ggroc(list(PCA = roc_pca, Cluster = roc_cluster), 
                  legacy.axes = TRUE, linewidth = 1.2) +
  
  # Aggiunta della linea diagonale tratteggiata (Classificatore Casuale / No Skill)
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "grey60", linewidth = 0.8) +
  
  # Applicazione dei colori e assegnazione dnaamica delle etichette
  scale_color_manual(
    name = "Modelli a Confronto",
    values = c("PCA" = "#1A3A5A",     # Blu scuro istituzionale
               "Cluster" = "#5D6D7E"), # Grigio antracite
    labels = c("PCA" = label_pca, 
               "Cluster" = label_cluster)
  ) +
  
  # Estetica e layout rigidamente minimalista
  theme_minimal(base_size = 14) +
  theme(
    # Sfondo e griglie
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    
    # Assi definiti per inquadrare il grafico senza usare le griglie interne
    axis.line = element_line(color = "black", linewidth = 0.5),
    axis.title = element_text(face = "bold"),
    
    # Titoli
    plot.title = element_text(face = "bold", size = 16, margin = margin(b = 10)),
    plot.subtitle = element_text(color = "grey40", size = 12, margin = margin(b = 15)),
    
    # Legenda: posizionata all'interno del grafico in basso a destra (spazio tipicamente vuoto nelle ROC)
    legend.position = c(0.75, 0.2), 
    legend.background = element_rect(fill = "white", color = "black", linewidth = 0.3),
    legend.title = element_text(face = "bold", size = 11),
    legend.text = element_text(size = 11)
  ) +
  
  # Etichette descrittive
  labs(
    title = "Confronto Curve ROC: PCA vs Clustering",
    subtitle = "Performance predittiva pre-SMOTE sul dataset originale",
    x = "Tasso di Falsi Positivi (1 - Specificity)",
    y = "Tasso di Veri Positivi (Sensitivity)"
  )

# Mostra il grafico su RStudio
print(plot_roc)

# ==============================================================================
# 4. ESPORTAZIONE ALTA RISOLUZIONE
# ==============================================================================
ggsave("ROC_Curve_Comparative_PreSMOTE.png", plot = plot_roc, 
       width = 8, height = 7, dpi = 300, bg = "white")

cat("\n[OK] Il grafico delle Curve ROC è stato generato e salvato con successo.\n")



# ==============================================================================
# PARAGRAFO 5.6: CONFRONTO SENSITIVITY VS SPECIFICITY (PRE E POST SMOTE)
# ==============================================================================

# --- 1. SETUP LIBRERIE ---
if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)

cat("\n--- Generazione Grafico Trade-off Pre/Post SMOTE in corso... ---\n")

# ==============================================================================
# 2. CREAZIONE DEL DATAFRAME
# ==============================================================================
# Inseriamo i dati reali pre e post ottimizzazione
df_tradeoff <- data.frame(
  Modello = c("Modello Base (Pre-SMOTE)", "Modello Base (Pre-SMOTE)", 
              "Modello Ottimizzato (Post-SMOTE)", "Modello Ottimizzato (Post-SMOTE)"),
  Metrica = c("Sensitivity", "Specificity", "Sensitivity", "Specificity"),
  Valore = c(0.17, 99.92, 32.78, 88.26)
)

# Fissiamo l'ordine dei fattori per garantire la corretta visualizzazione su asse X e legenda
df_tradeoff$Modello <- factor(df_tradeoff$Modello, 
                              levels = c("Modello Base (Pre-SMOTE)", "Modello Ottimizzato (Post-SMOTE)"))
df_tradeoff$Metrica <- factor(df_tradeoff$Metrica, 
                              levels = c("Sensitivity", "Specificity"))

# ==============================================================================
# 3. GENERAZIONE DEL GRAFICO (GROUPED BAR CHART)
# ==============================================================================
plot_tradeoff <- ggplot(df_tradeoff, aes(x = Modello, y = Valore, fill = Metrica)) +
  
  # Barre raggruppate (position_dodge affianca le barre invece di impilarle)
  geom_col(position = position_dodge(width = 0.8), width = 0.7, color = "white") +
  
  # Etichette con i valori percentuali esatti posizionati sopra le barre
  geom_text(aes(label = paste0(Valore, "%")), 
            position = position_dodge(width = 0.8), 
            vjust = -0.8, 
            size = 4.5, 
            fontface = "bold", 
            color = "#2C3E50") +
  
  # Colori formali: Blu notte per Sensitivity, Grigio antracite per Specificity
  scale_fill_manual(values = c("Sensitivity" = "#1A3A5A", "Specificity" = "#5D6D7E")) +
  
  # Estensione asse Y al 110% per evitare che i numeri sopra le barre vengano tagliati
  scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 25), labels = paste0(seq(0, 100, 25), "%")) +
  
  # Tema minimalista
  theme_minimal(base_size = 14) +
  theme(
    # Sfondo bianco puro e pulizia delle griglie
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "grey90", linetype = "dashed"),
    
    # Formattazione testi e legenda
    plot.title = element_text(face = "bold", size = 16, margin = margin(b = 10)),
    plot.subtitle = element_text(color = "grey40", size = 12, margin = margin(b = 15)),
    axis.text.x = element_text(face = "bold", size = 13),
    axis.title.x = element_blank(), # L'asse X si spiega da solo, il titolo è ridondante
    axis.title.y = element_text(face = "bold"),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 12)
  ) +
  
  # Titoli e didascalie
  labs(
    title = "Trade-off Sensitivity vs Specificity",
    subtitle = "Impatto della tecnica SMOTE sul bilanciamento predittivo del modello PCA",
    y = "Performance (%)"
  )

# Mostra il grafico su RStudio
print(plot_tradeoff)

# ==============================================================================
# 4. ESPORTAZIONE IN ALTA RISOLUZIONE PER WORD/LATEX
# ==============================================================================
ggsave("TradeOff_SMOTE_BarChart.png", plot = plot_tradeoff, 
       width = 9, height = 6, dpi = 300, bg = "white")

cat("\n[OK] Grafico a barre generato ed esportato con successo come 'TradeOff_SMOTE_BarChart.png'.\n")



# ==============================================================================
# PARAGRAFO 5.7: CURVA ROC POST-SMOTE E VISUALIZZAZIONE INDICE DI YOUDEN
# ==============================================================================

# --- 1. SETUP LIBRERIE ---
if (!require("pROC")) install.packages("pROC", dependencies = TRUE)
if (!require("ggplot2")) install.packages("ggplot2", dependencies = TRUE)

library(pROC)
library(ggplot2)

cat("\n--- Generazione Grafico ROC con Indice di Youden in corso... ---\n")

# ==============================================================================
# 2. CALCOLO ROC E ESTRAZIONE COORDINATE ESATTE
# ==============================================================================
# Calcoliamo l'oggetto ROC usando le predizioni del modello SMOTE
roc_smote <- roc(test_target_reale, prob_previsioni_smote, quiet = TRUE)

# Creiamo un dataframe per ggplot estraendo i valori dalla curva
df_roc <- data.frame(
  FPR = 1 - roc_smote$specificities, # Asse X: 1 - Specificity (Falsi Positivi)
  TPR = roc_smote$sensitivities      # Asse Y: Sensitivity (Veri Positivi)
)

# Estraiamo le coordinate geometriche esatte per il cut-off ottimale (0.37)
youden_coords <- coords(roc_smote, x = 0.37, input = "threshold", ret = c("specificity", "sensitivity"))
youden_fpr <- 1 - youden_coords$specificity
youden_tpr <- youden_coords$sensitivity

# ==============================================================================
# 3. GENERAZIONE DEL GRAFICO (GGPLOT2)
# ==============================================================================
plot_roc_youden <- ggplot(df_roc, aes(x = FPR, y = TPR)) +
  
  # 1. Curva ROC (Linea continua ed elegante blu notte)
  geom_line(color = "#1A3A5A", linewidth = 1.2) +
  
  # 2. Diagonale del classificatore casuale
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "grey60", linewidth = 0.8) +
  
  # 3. Segmento verticale dell'Indice di Youden (connette la diagonale alla curva)
  geom_segment(aes(x = youden_fpr, y = youden_fpr, xend = youden_fpr, yend = youden_tpr),
               linetype = "dotted", color = "#C0392B", linewidth = 1) +
  
  # 4. Punto sulla curva in corrispondenza della Soglia Ottimale
  geom_point(aes(x = youden_fpr, y = youden_tpr), color = "#C0392B", size = 4) +
  
  # 5. Etichetta descrittiva elegante
  annotate("text", x = youden_fpr + 0.03, y = youden_tpr - 0.04, 
           label = "Soglia Ottimale di Youden\n(Cut-off = 0.37)", 
           hjust = 0, fontface = "bold", color = "#2C3E50", size = 4.5) +
  
  # ============================================================================
# 4. ESTETICA MINIMALISTA E ACCADEMICA
# ============================================================================
theme_minimal(base_size = 14) +
  theme(
    # Sfondo totalmente bianco e rimozione griglie interne
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    
    # Assi neri ben definiti per contenere il grafico
    axis.line = element_line(color = "black", linewidth = 0.5),
    
    # Formattazione testuale
    plot.title = element_text(face = "bold", size = 16, margin = margin(b = 10)),
    plot.subtitle = element_text(color = "grey40", size = 12, margin = margin(b = 15)),
    axis.title = element_text(face = "bold")
  ) +
  
  # Titoli e Didascalie
  labs(
    title = "Curva ROC - Modello Ottimizzato (Post-SMOTE)",
    subtitle = "Visualizzazione geometrica dell'Indice di Youden (J = 0.324)",
    x = "Tasso di Falsi Positivi (1 - Specificity)",
    y = "Tasso di Veri Positivi (Sensitivity)"
  )

# Mostra il grafico su RStudio
print(plot_roc_youden)

# ==============================================================================
# 5. ESPORTAZIONE ALTA RISOLUZIONE
# ==============================================================================
ggsave("ROC_Curve_Youden_PostSMOTE.png", plot = plot_roc_youden, 
       width = 9, height = 7, dpi = 300, bg = "white")

cat("\n[OK] Grafico esportato con successo come 'ROC_Curve_Youden_PostSMOTE.png'.\n")


# ==============================================================================
# PARAGRAFO 5.8 e 5.9: CURVA DI PROFITTO COMPARATIVA (PARADOSSO DELLA SOGLIA)
# ==============================================================================

# --- 1. SETUP LIBRERIE ---
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("scales")) install.packages("scales")

library(tidyverse)
library(scales)

cat("\n--- Calcolo Dinamico delle Curve di Profitto in corso... ---\n")

# ==============================================================================
# 2. INIZIALIZZAZIONE PARAMETRI E SCENARI
# ==============================================================================
# Valori economici base
vtp <- 120.00       # Valore Vero Positivo
cfp_base <- -0.50   # Costo Falso Positivo (Scenario 1: Solo OPEX)
cfp_fatigue <- -2.00 # Costo Falso Positivo (Scenario 2: OPEX + Nuisance Penalty)

# Sequenza di soglie
soglie <- seq(0.01, 0.99, by = 0.01)

# Inizializziamo il dataframe
df_profitto <- data.frame(
  Soglia = soglie,
  Scenario_Standard = numeric(length(soglie)),
  Scenario_Fatigue = numeric(length(soglie))
)

# ==============================================================================
# 3. CALCOLO DINAMICO DEI PROFITTI (CICLO SULLE SOGLIE)
# ==============================================================================
for (i in seq_along(soglie)) {
  thr <- soglie[i]
  
  # Classificazione binaria dinamica per ogni soglia
  predetti <- ifelse(prob_previsioni_smote >= thr, 1, 0)
  
  # Estrazione TP e FP
  TP <- sum(predetti == 1 & test_target_reale == 1)
  FP <- sum(predetti == 1 & test_target_reale == 0)
  
  # Calcolo Profitto per entrambi gli scenari
  df_profitto$Scenario_Standard[i] <- (TP * vtp) + (FP * cfp_base)
  df_profitto$Scenario_Fatigue[i]  <- (TP * vtp) + (FP * cfp_fatigue)
}

# Trasformiamo i dati in formato "Long" per facilitare la mappatura in ggplot2
df_long <- df_profitto %>%
  pivot_longer(
    cols = c(Scenario_Standard, Scenario_Fatigue),
    names_to = "Scenario",
    values_to = "Profitto"
  ) %>%
  mutate(Scenario = case_when(
    Scenario == "Scenario_Standard" ~ "Scenario 1: Standard (CFP = -0.50€)",
    Scenario == "Scenario_Fatigue" ~ "Scenario 2: Reputazionale (CFP = -2.00€)"
  ))

# ==============================================================================
# 4. INDIVIDUAZIONE AUTOMATICA DEI MASSIMI
# ==============================================================================
# Estrazione del massimo per Scenario 1
max_idx_1 <- which.max(df_profitto$Scenario_Standard)
thr_opt_1 <- df_profitto$Soglia[max_idx_1]
prof_max_1 <- df_profitto$Scenario_Standard[max_idx_1]

# Estrazione del massimo per Scenario 2
max_idx_2 <- which.max(df_profitto$Scenario_Fatigue)
thr_opt_2 <- df_profitto$Soglia[max_idx_2]
prof_max_2 <- df_profitto$Scenario_Fatigue[max_idx_2]

cat("\n--- RISULTATI OTTIMIZZAZIONE ESTRAZIONE ---\n")
cat(sprintf("Scenario 1 (Standard): Soglia = %.2f | Profitto Max = € %s\n", 
            thr_opt_1, format(prof_max_1, big.mark=".", decimal.mark=",")))
cat(sprintf("Scenario 2 (Fatigue):  Soglia = %.2f | Profitto Max = € %s\n", 
            thr_opt_2, format(prof_max_2, big.mark=".", decimal.mark=",")))


# ==============================================================================
# 5. GENERAZIONE DEL GRAFICO COMPARATIVO (GGPLOT2)
# ==============================================================================
plot_comparativo <- ggplot(df_long, aes(x = Soglia, y = Profitto, color = Scenario)) +
  
  # Linee continue e distinte per i due scenari
  geom_line(linewidth = 1.2) +
  
  # Linea verticale per il Cut-off Ottimale (usiamo thr_opt_1 poiché coincidono)
  geom_vline(xintercept = thr_opt_1, linetype = "dotted", color = "#C0392B", linewidth = 1) +
  
  # Punti di Massimo
  geom_point(data = filter(df_long, Soglia == thr_opt_1), 
             aes(x = Soglia, y = Profitto), size = 3, show.legend = FALSE) +
  
  # Etichette di Testo per i Massimi
  annotate("text", x = thr_opt_1 + 0.03, y = prof_max_1 + 2000, 
           label = paste0("Max: ", format(prof_max_1, big.mark=".", decimal.mark=","), " €"), 
           hjust = 0, fontface = "bold", color = "#1A3A5A", size = 4) +
  
  annotate("text", x = thr_opt_2 + 0.03, y = prof_max_2 - 2000, 
           label = paste0("Max: ", format(prof_max_2, big.mark=".", decimal.mark=","), " €"), 
           hjust = 0, fontface = "bold", color = "#4D5656", size = 4) +
  
  # Annotazione per la linea di Cut-off
  annotate("text", x = thr_opt_1 - 0.02, y = min(df_long$Profitto) + 10000, 
           label = paste0(thr_opt_1),
           hjust = 1, color = "#C0392B", fontface = "italic", size = 4) +
  
  # Estetica, Colori e Scale (Minimalismo Accademico)
  scale_color_manual(values = c("Scenario 1: Standard (CFP = -0.50€)" = "#1A3A5A", 
                                "Scenario 2: Reputazionale (CFP = -2.00€)" = "#4D5656")) +
  scale_x_continuous(breaks = seq(0, 1, by = 0.1)) +
  scale_y_continuous(labels = scales::comma_format(big.mark = ".", decimal.mark = ",")) +
  
  theme_minimal(base_size = 14) +
  theme(
    # Sfondo bianco assoluto e rimozione griglie invadenti
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(linetype = "dotted", color = "grey80"),
    
    # Assi e Testi
    axis.line.x = element_line(color = "black", linewidth = 0.5),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold", size = 16, margin = margin(b = 10)),
    plot.subtitle = element_text(color = "grey40", size = 12, margin = margin(b = 15)),
    
    # Legenda integrata in alto a destra
    legend.position = c(0.75, 0.85),
    legend.title = element_blank(),
    legend.background = element_rect(fill = "white", color = "grey80", linewidth = 0.5),
    legend.text = element_text(size = 11)
  ) +
  
  # Titoli e didascalie
  labs(
    title = "Curva di Profitto Comparativa (Expected Value Framework)",
    subtitle = "Impatto della Nuisance Penalty sul Profitto Globale e Paradosso della Soglia Invariante",
    x = "Soglia di Probabilità (Cut-off)",
    y = "Profitto Totale Atteso (€)"
  )

# Visualizzazione in RStudio
print(plot_comparativo)

# ==============================================================================
# 6. ESPORTAZIONE ALTA RISOLUZIONE
# ==============================================================================
ggsave("Profit_Curve_Comparativa_Finale.png", plot = plot_comparativo, 
       width = 10, height = 7, dpi = 300, bg = "white")

cat("\n[OK] L'analisi comparativa è completata. Il grafico è salvato come 'Profit_Curve_Comparativa_Finale.png'.\n")

