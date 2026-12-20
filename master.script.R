# Master's thesis on Tropical Mammaliam Ecology: research script ####

# Summary:
# 01 Pachages 
# 02 Data import
# 03 Species richness (S)


## 01 Packages ####
R.version.string # versione di R

install.packages("vegan") # for diversity indices and species-area curve and "vegdist()" function
library(vegan)
install.packages("dplyr") # for data manipulation
library(dplyr)
install.packages("tidyr") # for tables manipulation
library(tidyr)
install.packages("ggplot2") # for graphs
library(ggplot2)
install.packages("flexdashboard") # for gauge charts
library(flexdashboard) 
install.packages("ggVennDiagram") # for Venn Diagrams
library(ggVennDiagram)
install.packages("viridis") # for color palettes
library(viridis)
install.packages("tidyverse")
library(tidyverse) # for accumulation-rarefaction curves
install.packages("reshape2")
library(reshape2) # for "melt()" function (graphs)
install.packages("betapart")
library(betapart) # for turnover e nestedness
install.packages("grid")
library(grid) # for side-by-side charts
install.packages("gridExtra")
library(gridExtra) # for extra stuff
install.packages("adespatial")
library(adespatial) # for Whittaker beta-diversity
install.packages("geosphere")
library(geosphere) # for coordinate
install.packages("cowplot")
library(cowplot) # for publication-quality figures, it is as an add-on to ggplot
install.packages("magick")
library(magick) # for advanced graphs and image processing
install.packages("ggpattern")
library(ggpattern)  # for patterns in bar charts
install.packages("patchwork")
library(patchwork) # to combine different ggplot2 charts into one picture

## 02 Data import ####
# Upload excel table chart
data <- read.csv2("avvistamenti_iracambi.csv") # Excel sheet with a list of sightings divided by plot, date and time
data <- data[-c((nrow(data)-1):nrow(data)), ] # removing the last 2 rows that don't contain data
data <- subset(data, !(species %in% c("dog", "horse"))) # removing "dog" and "horse" categories
data <- data %>%
  mutate(station_id = gsub("([a-z]+)0([0-9]+)", "\\1\\2", station_id)) # rimuovo gli zeri dai nomi dei plot, ad esempio da pf01 a pf1 
getwd() # dove si trova
# Controllo tipi di variabili
str(data)

# Controllo valori mancanti
summary(data)

## 03 Species richness (S) ####
# transforming the total list of sightings into a summary table with columns: station_id and species
paired_data <- data %>%
  group_by(station_id, species) %>%
  summarise(observations = n()) %>%
  ungroup()
str(paired_data)
paired_data$observations <- as.numeric(paired_data$observations) # trasformo la colonna observations da integer a numeric

# Crea la categoria PF / SE / RE in base al nome della stazione
paired_data <- paired_data %>%
  mutate(category = toupper(substr(station_id, 1, 2)))

# Raggruppa per categoria, stazione e specie, sommando le osservazioni
species_per_station <- paired_data %>%
  group_by(station_id) %>%
  summarise(num_species = n_distinct(species), .groups = "drop")
species_per_station <- species_per_station %>%
  mutate(category = toupper(substr(station_id, 1, 2)))
str(species_per_station)
mean(species_per_station$num_species)
r <- (species_per_station$num_species)

# Media e standard error (SE)
mean_r <- mean(r)
sd_r <- sd(r)
se_r <- sd_r / sqrt(length(r))

mean_r
se_r

## Specie uniche di ciascuna categoria ###

unique_species <- list()

for (cat in rownames(com_mat_pa_grouped)) {
  
  # specie presenti nella categoria i
  present_i <- which(com_mat_pa_grouped[cat, ] == 1)
  
  # specie presenti in tutte le altre categorie
  present_other <- which(colSums(com_mat_pa_grouped[rownames(com_mat_pa_grouped) != cat, ]) > 0)
  
  # specie uniche = presenti in i ma assenti in tutte le altre
  unique_species[[cat]] <- setdiff(present_i, present_other)
}

unique_species
colnames(com_mat_pa_grouped)[unique_species$PF]
colnames(com_mat_pa_grouped)[unique_species$SE]
colnames(com_mat_pa_grouped)[unique_species$RE]

## Specie presenti in solo due categorie ####
species_mat <- com_mat_pa_grouped[, 1:17]
species_two_categories <- list()

# ciclo sulle combinazioni di categorie
categories <- rownames(species_mat)
for (i in 1:(length(categories)-1)) {
  for (j in (i+1):length(categories)) {
    cat1 <- categories[i]
    cat2 <- categories[j]
    
    # specie presenti in entrambe le categorie
    present_both <- which(species_mat[cat1, ] == 1 & species_mat[cat2, ] == 1)
    
    # specie assenti in tutte le altre categorie
    present_other <- which(colSums(species_mat[!(rownames(species_mat) %in% c(cat1, cat2)), ]) > 0)
    
    # specie presenti solo in queste due categorie
    species_two_categories[[paste(cat1, cat2, sep = "_")]] <- setdiff(present_both, present_other)
  }
}

species_two_categories
# species_two_categories è una lista di vettori di indici
species_two_categories_names <- lapply(species_two_categories, function(x) colnames(species_mat)[x])

# Mostrare i risultati
species_two_categories_names

# Specie presenti in tutte le categorie 
# Numero di categorie = numero di righe
n_categories <- nrow(species_mat)

# Trova le specie presenti in tutte le categorie
species_all_categories <- which(colSums(species_mat) == n_categories)

# Nomi delle specie
species_all_categories_names <- colnames(species_mat)[species_all_categories]

species_all_categories_names

library(ggplot2)

ggplot(species_per_station, aes(x = category, y = num_species, color = category, fill = category)) +
  geom_boxplot(alpha = 0.3, outlier.shape = NA, size = 1.2) +  # solo bordo colorato con fill trasparente
  stat_summary(fun = median, geom = "point", size = 4, shape = 18) +      # punti mediani
  geom_jitter(width = 0.15, height = 0, size = 3) +                        # punti dei singoli plot
  scale_fill_manual(values = c(
    "PF" = "#C08080",
    "RE" = "#D9BF8A",
    "SE" = "#F2A65A"
  )) +
  scale_color_manual(values = c(
    "PF" = "#C08080",
    "RE" = "#D9BF8A",
    "SE" = "#F2A65A"
  )) +
  labs(
    x = "Forest management category",
    y = "Species richness",
 ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(size = 16, face = "bold")
  )



# vediamo se la distribuzione è normale
hist(species_per_station$num_species, 
     breaks = 15, 
     main = "Distribuzione della ricchezza S", 
     xlab = "Ricchezza (S)", 
     col = "lightgreen")

boxplot(num_species ~ station_id, data  = species_per_station,
        main = "Boxplot della ricchezza per gruppo",
        xlab = "Gruppo", ylab = "Ricchezza (S)",
        col = "lightblue")

# no (nessuna curva a campana) quindi per verificare la significatività usiamo test non parametrici
### SIGNIFICATIVITÀ DELLA RICCHEZZA SPECIFICA: ok ####
# Controllo e preparazione dati
species_per_station$station_id <- as.factor(species_per_station$station_id)

# Test di normalità Shapiro-Wilk
# Ipotesi nulla (H₀): i dati provengono da una distribuzione normale
# Ipotesi alternativa (H₁): i dati non sono distribuiti normalmente

shapiro.test(species_per_station$num_species) # output W = 0.88305, p-value = 0.169
# p-value = 0.169 > 0.05, non rifiutiamo l'ipotesi nulla per cui la distribuzione della ricchezza specifica (num_species) è compatibile con una distribuzione normale (al livello di significatività 0.05).

# Posso usare il test ANOVA per dati normali o Kruscal-Wallis per dati non normali (questo è anche adatto a campioni piccoli)
# Kruskal-Wallis
# Ipotesi nulla (H₀): la distribuzione (mediana) della ricchezza specifica num_species è uguale in tutti i gruppi (station_id).
# Ipotesi alternativa (H₁): almeno un gruppo ha una distribuzione diversa.
kruskal_res <- kruskal.test(num_species ~ station_id, data = species_per_station)
kruskal_res # p = 0.4335 > 0.05, non ci sono differenze significative nella ricchezza specifica tra le tue stazioni, non rifiuto l'ipotesi nulla

boxplot(num_species ~ station_id, data = species_per_station,
        main = "Ricchezza specifica per stazione",
        xlab = "Stazione", ylab = "Numero di specie (S)",
        col = "lightblue")


### Barplot con trapping events ####
library(dplyr)
library(ggplot2)
library(ggpattern)

# 1. Rimuovere Bat e Mouse e rinominare "Hamster" con Cavia aperea
filtered_data <- paired_data_cat %>%
  filter(!species %in% c("bat", "mouse")) %>%
  mutate(species = ifelse(species == "hamster", "Cavia aperea", species))

table(filtered_data$species) # controllare i risultati

# 2. Sommare le osservazioni per specie × categoria
events_species_cat <- filtered_data %>%
  group_by(species, category) %>%
  summarise(total_events = sum(observations), .groups = "drop")

# 3. Calcolare % per specie
events_species_cat <- events_species_cat %>%
  group_by(species) %>%
  mutate(percent = 100 * total_events / sum(total_events)) %>%
  ungroup()

# 4. Barplot impilato con pattern a righe
ggplot(events_species_cat,
       aes(x = species,
           y = percent,
           pattern = category,
           fill = category)) +
  
  geom_col_pattern(
    color = "white",
    pattern = "stripe",
    pattern_fill = "white",      # colore delle righe
    pattern_colour = "white",    # bordo delle righe
    pattern_density = 0.15,
    pattern_spacing = 0.02,
    pattern_angle = 45,          # righe oblique
    pattern_key_scale_factor = 0.7
  ) +
  
  scale_fill_manual(values = c("PF" = "#C08080",
                               "RE" = "#D9BF8A",
                               "SE" = "#F2A65A")) +
  
  labs(
    x = "Species",
    y = "Percentage of trapping events (%)",
    fill = "Category"
  ) +
  
  theme_minimal(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))





## Beta-diversity: ok ####
# Creazione matrice presenza–assenza (plot x specie)
com_mat_pa <- iracambi %>%
  group_by(station_id, species) %>%
  summarise(presente = ifelse(sum(observations) > 0, 1, 0), .groups = "drop") %>%
  pivot_wider(
    names_from = species,
    values_from = presente,
    values_fill = 0
  ) %>%
  as.data.frame()

# Imposta i nomi di riga (le stazioni)
rownames(com_mat_pa) <- com_mat_pa$station_id

# Rimuovi la colonna station_id
com_mat_pa <- com_mat_pa %>% select(-station_id)

# Conversione finale in matrice numerica pura
com_mat_pa <- as.data.frame(com_mat_pa)

# Trasformiamo i rownames in una colonna temporanea
com_mat_pa$station_id <- rownames(com_mat_pa)

# Creiamo una nuova colonna 'group' (PF, RE, SE) in base al nome del plot
com_mat_pa <- com_mat_pa %>%
  mutate(group = case_when(
    grepl("^PF", station_id, ignore.case = TRUE) ~ "PF",
    grepl("^RE", station_id, ignore.case = TRUE) ~ "RE",
    grepl("^SE", station_id, ignore.case = TRUE) ~ "SE",
    TRUE ~ "ALTRO"   # opzionale, se ci fossero altri plot
  ))

# Raggruppiamo per 'group' e calcoliamo la presenza totale (1 se presente in almeno un plot)
com_mat_pa_grouped <- com_mat_pa %>%
  group_by(group) %>%
  summarise(across(where(is.numeric), ~ as.numeric(any(. > 0)))) %>%
  as.data.frame()

# Impostiamo i nomi di riga come i gruppi
rownames(com_mat_pa_grouped) <- com_mat_pa_grouped$group

# Rimuoviamo la colonna del gruppo
com_mat_pa_grouped <- com_mat_pa_grouped %>% select(-Richness)

# Matrice finale presenza–assenza per gruppo
com_mat_pa_grouped <- as.data.frame(com_mat_pa_grouped)


### Whittaker: ok ####
# Calcolo della ricchezza (numero di specie) per ciascun gruppo (alfa)
alpha_values <- specnumber(com_mat_pa_grouped)
alpha_values # pf = 11, re = 12, se = 10

# Ricchezza totale tra tutti i gruppi (gamma)
gamma_total <- specnumber(colSums(com_mat_pa_grouped > 0))
gamma_total # n = 17

# Calcolo della media alfa
mean_alpha <- mean(alpha_values)

# Calcolo della Beta di Whittaker
beta_whittaker <- gamma_total / mean_alpha
beta_whittaker # β = 1.545455 → significa che la ricchezza regionale è circa 1,6 volte maggiore della ricchezza media dei singoli habitat. In termini ecologici, c’è una moderata differenziazione nella composizione di specie tra PF, RE e SE — alcune specie sono condivise, ma ciascun habitat ospita anche specie uniche.

# com_mat_pa = matrice presenza/assenza, righe = plot, colonne = specie
# Assicurati che sia numerica
com_mat_pa <- com_mat_pa[, -((ncol(com_mat_pa) - 2):ncol(com_mat_pa))]
com_mat_pa_num <- as.data.frame(lapply(com_mat_pa, as.numeric))
rownames(com_mat_pa_num) <- rownames(com_mat_pa)

n_plots <- nrow(com_mat_pa_num)

# Funzione beta-diversità di Whittaker
whittaker_B <- function(comm_matrix){
  gamma_div <- vegan::specnumber(colSums(comm_matrix > 0)) # gamma-diversity
  alpha_div <- mean(vegan::specnumber(comm_matrix))        # media alpha-diversity
  B_W <- (gamma_div / alpha_div) - 1
  return(B_W)
}

# --- Beta-diversità tra plot ---
# Tutta la matrice dei plot insieme
B_plot <- whittaker_B(com_mat_pa)
cat("Beta-diversità tra plot:\n")
print(B_plot)

# --- Beta-diversità tra categorie ---
B_category <- whittaker_B(com_mat_pa_grouped)
cat("\nBeta-diversità tra categorie:\n")
print(B_category)

#### Matrice di dissimilarità tra plot: ok ####
# Contributo di ciascun plot
beta_matrix <- betadiver(com_mat_pa, method="w") # metodo Whittaker
cat("\nMatrice di dissimilarità tra plot:\n")
print(beta_matrix)

beta_matrix <- as.matrix(betadiver(com_mat_pa, method="w"))
plot_contrib <- rowMeans(beta_matrix)
plot_contrib


# Contributo medio di ciascuna categoria
beta_matrix_cat <- as.matrix(betadiver(com_mat_pa_grouped, method="w"))
cat("\nMatrice di dissimilarità tra categorie:\n")
print(beta_matrix_cat)
category_contrib <- rowMeans(beta_matrix_cat)
cat("\nContributo medio di ogni categoria alla beta-diversità:\n")
print(category_contrib)
??mantel()

### Analisi di regressione tra geographic distance e dissimilarity ####

dms_to_dd <- function(dms) {
  sign <- ifelse(dms < 0, -1, 1)
  dms <- abs(dms)
  degrees <- floor(dms / 10000)
  minutes <- floor((dms %% 10000) / 100)
  seconds <- dms %% 100
  dd <- sign * (degrees + minutes/60 + seconds/3600)
  return(dd)
}

# tieni solo una riga per station_id da data
data_unique <- data %>% 
  distinct(station_id, .keep_all = TRUE)

# conversione delle coordinate
data_unique$longitude <- sapply(data_unique$longitude, dms_to_dd)
data_unique$latitude  <- sapply(data_unique$latitude,  dms_to_dd)

# selezione dei plot presenti in beta_matrix
selected_plots <- rownames(beta_matrix)

data_sub <- data_unique %>%
  filter(station_id %in% selected_plots) %>%
  arrange(match(station_id, selected_plots))

# calcolo distanza geografica
coords <- data_sub[, c("longitude", "latitude")]

geo_dist <- distm(coords, fun = distHaversine) / 1000  # in km
geo_dist <- as.dist(geo_dist)

#### Valori di Whittaker pairwise ####
beta_dist <- as.dist(beta_matrix) 
# I valori vanno generalmente da 0 a 1:
# 0.0 – 0.2 ⇒ comunità molto simili
# 0.2 – 0.5 ⇒ turnover moderato
# 0.5 – 1.0 ⇒ turnover elevato
# 1 ⇒ nessuna specie condivisa tra i plot
min(beta_dist)
max(beta_dist)


 # Mantel test
mantel_test <- mantel(
  beta_dist,
  geo_dist,
  method = "spearman",
  permutations = 999
)

print(mantel_test)

# scatterplot distance-decay
beta_vec <- as.vector(beta_dist)
geo_vec  <- as.vector(geo_dist)

dev.new()  # apre un nuovo dispositivo grafico

plot(
  geo_vec, beta_vec,
  pch = 21, bg = "yellow",
  xlab = "Geographic distance (km)",
  ylab = "Beta-diversity (Whittaker)",
  main = "Distance–decay relationship"
)

model <- lm(beta_vec ~ geo_vec)
abline(model, lwd = 2)

#Heatmap 
# La heatmap mostra i valori di beta-diversità per tutte le coppie di plot.
# Colori più scuri/rossi → più elevata dissimilarità (maggiore turnover di specie)
# Colori più chiari/blu → comunità simili (basso turnover)

# Trasforma beta_dist in matrice
beta_mat <- as.matrix(beta_dist)

# Imposta i nomi dei plot come rownames e colnames
rownames(beta_mat) <- rownames(beta_matrix)
colnames(beta_mat) <- rownames(beta_matrix)

# Heatmap base R
heatmap(
  beta_mat,
  Rowv = NA, Colv = NA,      # disabilita clustering
  col = colorRampPalette(c("blue", "white", "red"))(100),  # colori: blu = simile, rosso = diverso
  scale = "none",
  margins = c(6,6),
  main = "Whittaker Beta-Diversity Heatmap",
  xlab = "Plots", ylab = "Plots"
)



### Sorensen e Jaccard, comparare composizione tra gruppi ####
# utili per misurare similitudini tra comunità: Beta-diversità alta = comunità molto diverse, Beta-diversità bassa = comunità simili

# Calcola beta-diversità totale e scomposizione in turnover e nestedness

# Turnover = parte di beta-diversità dovuta a sostituzione di specie tra siti. Misura quante specie cambiano tra siti senza considerare se un sito ha un sottoinsieme dell’altro
# Nestdedness = parte di beta-diversità dovuta a nestedness, cioè quando un sito ha un sottoinsieme delle specie di un altro sito
# Beta diversità (Sorensen o Jaccard) = la somma della componente turnover e nestedness

# Sørensen
beta_sor <- beta.multi(com_mat_pa_grouped, index.family = "sorensen") # dà beta totale, turnover e nestedness
sor_values <- data.frame(
  component = c("Alfa media", "Gamma totale", "Beta totale", "Turnover", "Nestedness"),
  value = c(mean_alpha, gamma_total, beta_sor$beta.SOR, beta_sor$beta.SIM, beta_sor$beta.SNE)
) # creiamo un dataframe

# Jaccard
beta_jac <- beta.multi(com_mat_pa_grouped, index.family = "jaccard") # dà beta totale, turnover e nestedness
jac_values <- data.frame(
  component = c("Alfa media", "Gamma totale", "Beta totale", "Turnover", "Nestedness"),
  value = c(mean_alpha, gamma_total, beta_jac$beta.JAC, beta_jac$beta.JTU, beta_jac$beta.JNE)
) # creiamo un dataframe


# Stampa risultati in modo chiaro
cat("Ricchezza per gruppo (α):\n")
print(alpha_values)
cat("\nRicchezza totale (γ):", gamma_total, "\n")
cat("Media alfa:", round(mean_alpha, 2), "\n")
cat("β di Whittaker =", round(beta_whittaker, 2), "\n")


plot_beta <- function(df, title){
  ggplot(df, aes(x = component, y = value, fill = component)) +
    geom_bar(stat = "identity", width = 0.6, color = "black") +
    geom_text(aes(label = round(value,2)), vjust = -0.5, size = 4) +
    scale_fill_viridis_d(option = "D") +  # palette viridis discreta, puoi cambiare option A-D
    labs(title = title, x = "", y = "Valore") +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "none",
      plot.title = element_text(face = "bold", hjust = 0.5),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}






calc_jaccard_sorensen <- function(mat){
  
  categories <- rownames(mat)
  pairs <- t(combn(categories, 2))
  
  results <- data.frame(
    Category1 = character(),
    Category2 = character(),
    Jaccard = numeric(),
    Sorensen = numeric(),
    stringsAsFactors = FALSE
  )
  
  for(i in 1:nrow(pairs)){
    
    cat1 <- pairs[i, 1]
    cat2 <- pairs[i, 2]
    
    vec1 <- mat[cat1, ]
    vec2 <- mat[cat2, ]
    
    # Parametri binari
    a <- sum(vec1 == 1 & vec2 == 1)
    b <- sum(vec1 == 1 & vec2 == 0)
    c <- sum(vec1 == 0 & vec2 == 1)
    
    # Jaccard
    J <- a / (a + b + c)
    
    # Sørensen
    S <- (2 * a) / (2 * a + b + c)
    
    results[nrow(results) + 1, ] <- c(cat1, cat2, J, S)
  }
  
  return(results)
}
jaccard_sorensen_results <- calc_jaccard_sorensen(com_mat_pa_grouped)
print(jaccard_sorensen_results)

js <- calc_jaccard_sorensen(com_mat_pa_grouped, cat1, cat2)
cr <- calc_cody_routledge(com_mat_pa_grouped, cat1, cat2)

results <- rbind(
  results,
  data.frame(Pair = pair_name, Index = "Jaccard",   Value = js["Jaccard"]),
  data.frame(Pair = pair_name, Index = "Sorensen",  Value = js["Sorensen"]),
  data.frame(Pair = pair_name, Index = "Cody",      Value = cr["Cody"]),
  data.frame(Pair = pair_name, Index = "Routledge", Value = cr["Routledge"])
)
}

ggplot(results, aes(x = Pair, y = Value, fill = Index)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7, color = "black") +
  scale_fill_viridis(discrete = TRUE, option = "D") +
  geom_text(aes(label = round(Value, 3)),
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 4) +
  labs(title = "Comparison of Dissimilarity Indices Between Categories",
       x = "Category Pair",
       y = "Index Value",
       fill = "Index") +
  theme_minimal(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


#### ISTOGRAMMA DIVERSITÀ, NESTEDNESS E TURNOVER ####
p1 <- plot_beta(sor_values, "Beta-diversità Sørensen (PF, RE, SE)")
p2 <- plot_beta(jac_values, "Beta-diversità Jaccard (PF, RE, SE)")
grid.arrange(p1, p2, ncol = 2)

# Alfa media: ricchezza media dei gruppi (α)
# Gamma totale: ricchezza totale regionale (γ)
# Beta totale (β): differenziazione complessiva tra gruppi (Whittaker)
# Turnover: parte di β dovuta a specie uniche presenti in un gruppo ma assenti negli altri
# Nestedness: parte di β dovuta alla perdita/assenza di specie in alcune comunità rispetto ad altre


# GRAFICO STACKED DIVERSITÀ, NESTEDNESS E TURNOVER (fa cagare)
# Creiamo un data frame per il grafico
beta_stacked_df <- data.frame(
  component = c("Turnover", "Nestedness"),
  value = c(beta_turnover, beta_nestedness)
)

# Opzionale: aggiungiamo Alfa e Gamma come barre separate (non stacked)
alpha_gamma_df <- data.frame(
  component = c("Alfa media", "Gamma totale"),
  value = c(mean_alpha, gamma_total)
)

ggplot(beta_stacked_df, aes(x = "Beta totale", y = value, fill = component)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = round(value,2)), position = position_stack(vjust = 0.5), color = "white", size = 5) +
  # Aggiungiamo alfa e gamma come barre separate
  geom_bar(data = alpha_gamma_df, aes(x = component, y = value, fill = component), stat = "identity", width = 0.6) +
  geom_text(data = alpha_gamma_df, aes(x = component, y = value, label = round(value,2)), vjust = -0.5, size = 5) +
  labs(
    title = "Decomposizione della diversità tra PF, RE e SE",
    x = "", y = "Valore"
  ) +
  scale_fill_manual(values = c("Turnover" = "steelblue", "Nestedness" = "orange", "Alfa media" = "lightgreen", "Gamma totale" = "darkgreen")) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "top",
        plot.title = element_text(face = "bold", hjust = 0.5))


### Dendrogramma gerarchico tra tutte le categorie ####
# com_mat_pa = matrice presenza-assenza originale (9 plot x specie)
str(com_mat_pa)
# Assicurati che station_id non sia inclusa
com_mat_pa_num <- com_mat_pa %>% select_if(is.numeric)
beta_dist <- vegdist(com_mat_pa_num, method = "jaccard", binary = TRUE)
beta_dist 
# Clustering gerarchico UPGMA
beta_hclust <- hclust(beta_dist, method = "average")

# Plot dendrogramma
plot(beta_hclust, 
     main = "Dendrogramma della beta-diversità (Jaccard) - tutti i 9 plot",
     xlab = "", sub = "", ylab = "Jaccard Distance",
     hang = -1, cex = 1.2)# mostra la distanza tra i gruppi: se sono vicini allora la composizione è simile, se sono lontani hanno specie diverse

## NMDS con Sørensen #####
# Per dati binari, Sørensen = Bray-Curtis binario
beta_dist_sor <- vegdist(com_mat_pa_num, method = "bray", binary = TRUE)
set.seed(123)  # per riproducibilità: serve a garantire che ogni volta che calcoli la NMDS con gli stessi dati, ottieni esattamente gli stessi risultati (stesse coordinate dei punti e stesso stress).
# Senza set.seed(), NMDS potrebbe trovare una soluzione leggermente diversa ad ogni esecuzione, a causa dell’inizializzazione casuale.
nmds <- metaMDS(beta_dist_sor, k = 2, trymax = 100)
# Risultati e stress
nmds
nmds$stress  # misura quanto bene la rappresentazione a 2 dimensioni preserva le distanze tra i plot calcolate originariamente (qui con Sørensen).
# Con 0.073, la NMDS rappresenta molto bene le distanze(Clarke, 1993)

plot <- rownames(com_mat_pa)

# assegno 3 colori diversi automaticamente
colors <- c("#C08080", "#C08080","#C08080","#D9BF8A","#D9BF8A","#D9BF8A", "#F2A65A", "#F2A65A", "#F2A65A")[factor(plot)]

# Calcolare la NMDS delle categorie
# Calcolo della distanza di Sørensen (Bray-Curtis su dati binari)
dist_mat <- vegdist(com_mat_pa_grouped, method = "bray", binary = TRUE)

nmds_categories <- metaMDS(dist_mat, k = 2, trymax = 100) 

nmds_categories$stress
print(nmds_categories)

# Definire colori per ciascuna categoria
cols <- c("PF" = "#C08080", "SE" = "#D9BF8A", "RE" = "#F2A65A")

# Plottare i punti dei diversi plot
plot(nmds, type = "n") # plot vuoto a cui aggiungere i punti dei plot e delle categorie
points(nmds, display = "sites", pch = 19, cex = 1.5, col = colors)
text(nmds, display = "sites", pos = 3, cex = 1)  # mostra i plot 
# NMDS: riduce le differenze in 2 dimensioni, punti vicini = comunità simili, punti lontani = comunità diverse.

# Plottare i punti delle diverse categorie
points(nmds_categories$points, 
       col = cols, 
       pch = 19, cex = 2.5)
text(nmds_categories, display = "sites", pos = 3, cex = 1) 



## NMDS con Jaccard ####
set.seed(123)  # per riproducibilità
nmdsj <- metaMDS(beta_dist, k = 2, trymax = 100)

# Risultati e stress
print(nmdsj)
nmdsj$stress  # misura quanto bene la NMDS a 2 dimensioni preserva le distanze

# Calcolare la NMDS delle categorie
# Calcolo della distanza di Sørensen (Bray-Curtis su dati binari)
dist_matj <- vegdist(com_mat_pa_grouped, method = "jaccard", binary = TRUE)

nmds_categoriesj <- metaMDS(dist_matj, k = 2, trymax = 100) 

nmds_categoriesj$stress
print(nmds_categoriesj)

# Plottare i punti dei diversi plot
plot(nmdsj, type = "n") # plot vuoto a cui aggiungere i punti dei plot e delle categorie
points(nmdsj, display = "sites", pch = 19, cex = 1.5, col = colors)
text(nmdsj, display = "sites", pos = 3, cex = 1)  # mostra i plot 
# NMDS: riduce le differenze in 2 dimensioni, punti vicini = comunità simili, punti lontani = comunità diverse.

# Plottare i punti delle diverse categorie
points(nmds_categoriesj$points, 
       col = cols, 
       pch = 19, cex = 2.5)
text(nmds_categoriesj, display = "sites", pos = 3, cex = 1) 

### Cody and Routledge, misurare turnover tra siti ####
# utili se vuoi capire quale habitat o plot ha specie uniche o quali siti hanno comunità simili.
# Calcolo indici di Cody e Routledge
calc_cody_routledge <- function(mat) {
  # Assicurati che sia presenza/assenza (0/1)
  mat <- as.matrix(mat > 0) * 1
  
  n_sites <- nrow(mat)
  
  # 1️⃣ Indice di Cody
  # Calcola guadagni e perdite di specie tra siti adiacenti
  G <- L <- numeric(n_sites - 1)
  for (i in 1:(n_sites - 1)) {
    diff <- mat[i + 1, ] - mat[i, ]
    G[i] <- sum(diff == 1)  # specie guadagnate
    L[i] <- sum(diff == -1) # specie perse
  }
  beta_cody <- sum(G + L) / (n_sites - 1)  # media del turnover
  
  # 2️⃣ Indice di Routledge
  S_i <- rowSums(mat)
  beta_routledge <- var(S_i) / mean(S_i)
  
  return(list(
    beta_Cody = beta_cody,
    beta_Routledge = beta_routledge,
    dettagli = data.frame(Site = 1:n_sites, Richness = S_i)
  ))
}

# Esegui la funzione sulla tua matrice
cody_rout <- calc_cody_routledge(com_mat_pa_grouped)

# Mostra i risultati
cody_rout



# Funzione per calcolare Cody e Routledge tra due categorie

calc_cody_routledge <- function(mat, cat1, cat2){
  sub_mat <- mat[c(cat1, cat2), ]  # seleziono le due categorie
  
  # beta.pair calcola dissimilarità a coppie
  beta_pair <- beta.pair(sub_mat, index.family = "jaccard")  # o "sorensen"
  
  # Convertiamo in matrice per estrarre i valori
  beta_jtu_mat <- as.matrix(beta_pair$beta.jtu)
  beta_jne_mat <- as.matrix(beta_pair$beta.jne)
  
  # Cody ~ turnover (beta.jtu), Routledge ~ nestedness (beta.jne)
  c(Cody = beta_jtu_mat[1,2],
    Routledge = beta_jne_mat[1,2])
}



# Calcolo Cody e Routledge tra tutte le categorie

calc_cody_routledge <- function(mat){
  
  categories <- rownames(mat)
  pairs <- t(combn(categories, 2))
  
  results <- data.frame(
    Category1 = character(),
    Category2 = character(),
    Cody = numeric(),
    Routledge = numeric(),
    stringsAsFactors = FALSE
  )
  
  for(i in 1:nrow(pairs)){
    
    cat1 <- pairs[i, 1]
    cat2 <- pairs[i, 2]
    
    vec1 <- mat[cat1, ]
    vec2 <- mat[cat2, ]
    
    # Parametri binari a, b, c
    a <- sum(vec1 == 1 & vec2 == 1)
    b <- sum(vec1 == 1 & vec2 == 0)
    c <- sum(vec1 == 0 & vec2 == 1)
    
    # Formule richieste
    Cody <- abs(b - c) / (a + b + c)
    
    if(max(b, c) == 0){
      Routledge <- NA
    } else {
      Routledge <- abs(b - c) / max(b, c)
    }
    
    results[nrow(results) + 1, ] <- c(cat1, cat2, Cody, Routledge)
  }
  
  return(results)
}

cody_routledge_results <- calc_cody_routledge(com_mat_pa_grouped)
print(cody_routledge_results)





# Calcolare per tutte le coppie

results_list <- apply(category_pairs, 1, function(x){
  vals <- calc_cody_routledge(com_mat_pa_grouped, x[1], x[2])
  data.frame(
    Pair = paste(x[1], "vs", x[2]),
    Cody = vals["Cody"],
    Routledge = vals["Routledge"]
  )
})

# Unire i risultati in un unico dataframe
results_df <- bind_rows(results_list)


# Convertire in formato long per ggplot

indexes_long <- results_df %>%
  pivot_longer(cols = c("Cody", "Routledge"), names_to = "Index", values_to = "Value")


# Grafico affiancato con Viridis

ggplot(indexes_long, aes(x = Pair, y = Value, fill = Index)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7, color = "black") +
  geom_text(aes(label = round(Value, 3)),
            position = position_dodge(width = 0.8), vjust = -0.5, size = 4) +
  scale_fill_viridis_d(option = "D", end = 0.8) +
  labs(
       x = "Couples of categories",
       y = "Index value",
       fill = "Index") +
  theme_minimal(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


## Istogramma per il contributo di ogni categoria al turnover con Routledge e Cody affiancati ####
# ROUTLEDGE
gamma <- ncol(com_mat_pa_grouped)
n_categories <- nrow(com_mat_pa_grouped)

contribution_routledge <- numeric(n_categories)

# funzione per verificare se due specie si sovrappongono
overlap <- function(vec1, vec2) any(vec1 & vec2)

for (i in 1:n_categories) {
  
  plot_i <- com_mat_pa_grouped[i, ]      # specie nella categoria i
  others <- com_mat_pa_grouped[-i, ]     # specie nelle altre categorie
  
  species_i <- which(plot_i == 1)
  species_others <- 1:ncol(com_mat_pa_grouped)
  
  # contatore r_i
  r_i <- 0
  
  for (s in species_i) {
    for (t in species_others) {
      if (s != t) {
        if (overlap(com_mat_pa_grouped[, s], com_mat_pa_grouped[, t])) {
          r_i <- r_i + 1
        }
      }
    }
  }
  
  contribution_routledge[i] <- (gamma^2 / (2 * r_i + gamma)) 
}

names(contribution_routledge) <- rownames(com_mat_pa_grouped)


## CODY (g_i + l_i)/2 ##
n_categories <- nrow(com_mat_pa_grouped)
category_names <- rownames(com_mat_pa_grouped)

# inizializzo lista per i valori di Cody
cody_values <- data.frame(
  Transition = character(0),
  Cody = numeric(0)
)

for (i in 1:(n_categories - 1)) {
  for (j in (i + 1):n_categories) {
    sp_i <- com_mat_pa_grouped[i, ]
    sp_j <- com_mat_pa_grouped[j, ]
    
    g_ij <- sum(!sp_i & sp_j)  # specie che compaiono
    l_ij <- sum(sp_i & !sp_j)  # specie che scompaiono
    
    cody_values <- rbind(cody_values, 
                         data.frame(Transition = paste0(category_names[i], " → ", category_names[j]),
                                    Cody = (g_ij + l_ij)/2))
  }
}

cody_values

# Grafici
p_routledge <- ggplot(
  data.frame(Category = names(contribution_routledge),
             Contribution = contribution_routledge),
  aes(x = Category, y = Contribution, fill = Category)
) +
  geom_col(width = 0.1) +
  scale_fill_manual(values = cols) +
  labs(
    title = "Routledge contribution per category",
    x = "Category",
    y = "Contribution"
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none") 

p_cody <- ggplot(cody_values, aes(x = Transition, y = Cody)) +
  geom_col(fill = "#E8D4A0", width = 0.1) +
  labs(
    title = "Cody index for all transitions",
    x = "Transition",
    y = "Cody"
  ) +
  theme_minimal(base_size = 14)


p_routledge + p_cody






# Cody alto (7.5) → elevato turnover di specie → comunità diverse nella composizione.
# Routledge basso (0.09) → ricchezza simile tra siti → differenze dovute al ricambio più che alla perdita complessiva di specie.
# Le comunità PF, RE e SE hanno un livello simile di ricchezza specifica, ma differiscono sensibilmente nelle specie che ospitano.

# unisci tutti i risultati in un grafico
cody_rout_values <- data.frame(
  component = c("Beta Cody", "Beta Routledge"),
  value = c(cody_rout$beta_Cody, cody_rout$beta_Routledge)
)

all_values <- rbind(sor_values, jac_values, cody_rout_values)

# grafico a barre
ggplot(all_values, aes(x = component, y = value, fill = component)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = round(value, 3)), vjust = -0.5) +
  labs(title = "Confronto tra indici di diversità beta",
       x = NULL, y = "Valore dell'indice") +
  theme_minimal(base_size = 14)

### Grafico a linea del turnover tra tutti i plot ####
# Funzione per calcolare i cambiamenti tra siti consecutivi
calc_turnover_from_incidence <- function(mat) {
  mat <- as.matrix(mat > 0) * 1   # garantisce 0/1
  n_sites <- nrow(mat)
  site_names <- rownames(mat)
  
  df <- data.frame(
    From = site_names[-n_sites],
    To = site_names[-1],
    Gains = NA,
    Losses = NA,
    TotalTurnover = NA
  )
  
  for (i in 1:(n_sites - 1)) {
    diff <- mat[i + 1, ] - mat[i, ]
    df$Gains[i] <- sum(diff == 1)    # specie nuove nel sito successivo
    df$Losses[i] <- sum(diff == -1)  # specie perse
    df$TotalTurnover[i] <- df$Gains[i] + df$Losses[i]
  }
  
  return(df)
}

# Calcola il turnover sulla tua tabella
turnover_df <- calc_turnover_from_incidence(com_mat_pa)
turnover_df

ggplot(turnover_df, aes(x = paste(From, To, sep = " → "), y = TotalTurnover, group = 1)) +
  geom_line(color = "darkred", size = 1.2) +
  geom_point(size = 4, color = "darkred") +
  geom_text(aes(label = TotalTurnover), vjust = -1, size = 5) +
  labs(
    title = "Turnover totale tra plot",
    x = "Transizione tra plot",
    y = "Numero di specie che cambiano"
  ) +
  theme_minimal(base_size = 14)

# Grafico a linea di guadagni e perdite separati
turnover_long <- melt(turnover_df[, c("From", "To", "Gains", "Losses")], id.vars = c("From", "To"))
turnover_long$Transition <- paste(turnover_long$From, turnover_long$To, sep = " → ")

ggplot(turnover_long, aes(x = Transition, y = value, color = variable, group = variable)) +
  geom_line(size = 1.2) +
  geom_point(size = 4) +
  geom_text(aes(label = value), vjust = -1, size = 5) +
  scale_color_manual(values = c("Gains" = "#1B9E77", "Losses" = "#D95F02")) +
  labs(
    title = "Guadagni e perdite di specie tra plot",
    x = "Transizione tra plot",
    y = "Numero di specie",
    color = "Tipo di cambiamento"
  ) +
  theme_minimal(base_size = 14)

# Barplot affiancato tra sorensen e jaccard
beta_sor$Index <- "Sørensen"
beta_jac$Index <- "Jaccard"

# Trasformiamo tutto in data.frame e assicuriamoci che le colonne siano coerenti
beta_sor <- as.data.frame(beta_sor)
beta_jac <- as.data.frame(beta_jac)

# Sørensen
beta_sor_long <- beta_sor %>%
  pivot_longer(
    cols = c(beta.SOR, beta.SIM, beta.SNE),
    names_to = "component",
    values_to = "value"
  ) %>%
  mutate(
    Index = "Sørensen",
    component = recode(component,
                       beta.SOR = "Beta totale",
                       beta.SIM = "Turnover",
                       beta.SNE = "Nestedness")
  )

# Jaccard
beta_jac_long <- beta_jac %>%
  pivot_longer(
    cols = c(beta.JAC, beta.JTU, beta.JNE),
    names_to = "component",
    values_to = "value"
  ) %>%
  mutate(
    Index = "Jaccard",
    component = recode(component,
                       beta.JAC = "Beta totale",
                       beta.JTU = "Turnover",
                       beta.JNE = "Nestedness")
  )

# Unisci i due dataset
indexes <- rbind(beta_sor_long, beta_jac_long)

# Controlla i nomi delle colonne
str(indexes)

### Grafico a barre affiancate di Sorensen e Jaccard ####
ggplot(indexes, aes(x = component, y = value, fill = Index)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = round(value, 3)), 
            position = position_dodge(width = 0.8), vjust = -0.5, size = 4) +
  scale_fill_manual(values = c("Sørensen" = "#1f77b4", "Jaccard" = "#ff7f0e")) +
  labs(title = "Confronto tra indici di beta diversità",
       x = "Componente",
       y = "Valore dell'indice",
       fill = "Indice") +
  theme_minimal(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


### Curve di accumulazione e rarefazione ####
# com_mat_pa = matrice presenza/assenza:
# righe = plot (pf1, pf2, ..., se3)
# colonne = specie (1 = presente, 0 = assente)
# Esempio: head(com_mat_pa)

# Area di ogni plot
plot_area <- 20 * 20   # m² = 400
n_plots <- nrow(com_mat_pa)

# CURVA SPECIE–AREA DI ACCUMULAZIONE E RAREFAZIONE (accumulo progressivo per area) 
species_cum <- numeric(n_plots)
area_cum <- numeric(n_plots)

for (i in 1:n_plots) {
  sub <- com_mat_pa[1:i, , drop = FALSE]
  species_cum[i] <- specnumber(colSums(sub > 0))
  area_cum[i] <- i * plot_area
}

sar_data <- data.frame(
  Area_m2 = area_cum,
  Species = species_cum
)

# Calcola la curva di rarefazione (metodo chiamato "random" cioè della randomizzazione dei campioni)
raref_accum <- specaccum(species_mat, method = "random", permutations = 100)
??specacc

# Converti l’oggetto specaccum in un data frame compatibile con ggplot2
raref_data <- data.frame(
  Area_m2 = raref_accum$sites * plot_area,
  Species = raref_accum$richness
)

### SAC: CURVA SPECIE–AREA DI ACCUMULAZIONE E RAREFAZIONE (accumulo progressivo per area) ####

library(ggplot2)

ggplot() +
  # Curva osservata (blu tratteggiata)
  geom_point(data = sar_data,
             aes(x = Area_m2, y = Species, color = "Species Accumulation Curve"),
             size = 1) +
  geom_line(data = sar_data,
            aes(x = Area_m2, y = Species, color = "Species Accumulation Curve", linetype = "Species Accumulation Curve"),
            linewidth = 0.7) +
  
  # Curva di rarefazione (rossa continua)
  geom_point(data = raref_data,
             aes(x = Area_m2, y = Species, color = "Species Rarefaction Curve"),
             size = 1) +
  geom_line(data = raref_data,
            aes(x = Area_m2, y = Species, color = "Species Rarefaction Curve", linetype = "Species Rarefaction Curve"),
            linewidth =1) +
  
  # Colori e tipi di linea della legenda
  scale_color_manual(
    name = "Curve type",
    values = c(
      "Species Accumulation Curve" = "blue",
      "Species Rarefaction Curve" = "red"
    )
  ) +
  scale_linetype_manual(
    name = "Curve type",
    values = c(
      "Species Accumulation Curve" = "dashed",
      "Species Rarefaction Curve" = "solid"
    )
  ) +
  
  # Titoli e tacche automatiche sugli assi
  labs(
    x = "Sampled area (m²)",
    y = "Cumulative number of species"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.line = element_line(color = "black"),
    panel.grid = element_blank(),
    axis.ticks = element_line(color = "black")  # aggiunge le tacche sugli assi
  )



# CURVA SPECIE-CAMPIONI CUMULATI DI ACCUMULAZIONE E RAREFAZIONE (specie vs campioni cumulati)
# Funzione specaccum del pacchetto vegan
# 1️⃣ Seleziona solo le colonne delle specie
species_mat <- com_mat_pa[, sapply(com_mat_pa, is.numeric)]

# 2️⃣ Curva di accumulazione semplice (somma cumulativa delle specie)
# cumulativa per numero di siti
cumulative_species <- sapply(1:nrow(species_mat), function(n) {
  sum(colSums(species_mat[1:n, ]) > 0)
})

accum_df <- data.frame(
  Sites = 1:nrow(species_mat),
  Richness = cumulative_species
)

# 3️⃣ Curva di rarefazione usando specaccum (random)
raref_accum <- specaccum(species_mat, method = "random", permutations = 100)
raref_df <- data.frame(
  Sites = raref_accum$sites,
  Richness = raref_accum$richness,
  SD = raref_accum$sd
)

ggplot() +
  # curva di accumulazione semplice
  geom_line(data = accum_df, aes(x = Sites, y = Richness), color = "blue", size = 1.5) +
  # curva di rarefazione con intervallo di confidenza
  geom_line(data = raref_df, aes(x = Sites, y = Richness), color = "red", linetype = "dashed", size = 1.2) +
  geom_ribbon(data = raref_df, aes(x = Sites, ymin = Richness - SD, ymax = Richness + SD),
              fill = "pink", alpha = 0.3) +
  labs(title = "Curva di accumulazione e rarefazione",
       x = "Numero di siti",
       y = "Numero di specie") +
  theme_minimal(base_size = 14) +
  scale_x_continuous(breaks = 1:nrow(species_mat)) +
  theme(legend.position = "none")


## Modello log-log della curva specie-area per derivare AREA MINIMA DI CAMPIONAMENTO ####
sar_model <- lm(log(Species) ~ log(Area_m2), data = sar_data)
summary(sar_model) #Stima il modello lineare: log⁡(S)=log⁡(c)+zlog⁡(A), i cui coefficienti del modello sono: Intercept = log(c) e Slope = z
cat("SAR model: S = ", round(exp(coef(sar_model)[1]), 2),
    " * A^", round(coef(sar_model)[2], 3), "\n") #shows that SAR model is S =  0.48  * A^ 0.436, which I can use to understand the sampling area to sample a specific number of species or the amount of species that can be sampled in a specific area

# Percentuale di specie campionate rispetto al totale
# area totale di Iracambi = 5 000 ettari 

# Parametri del tuo modello
c <- 0.48
z <- 0.436

# Ricchezza target
S_target <- 24

# Formula inversa per l'area minima richiesta
A_min_m2 <- (S_target / c)^(1 / z)

cat("Area minima in m2:", round(A_min_m2, 2), "\n")

# Incertezza del dato di area

# dati originali: sar_data con colonne Area_m2 e Species
# modello originale
sar_model <- lm(log(Species) ~ log(Area_m2), data = sar_data)
summary(sar_model)

# funzione per calcolare A_min per target S usando i coefficienti del modello
calc_A_min <- function(coefs, S_target) {
  c_est <- exp(coefs[1])   # intercept on original scale
  z_est <- coefs[2]
  A_min <- (S_target / c_est)^(1 / z_est)
  return(A_min)
}

# Robust bootstrap for A_min (S_target = 24)
set.seed(2025)

# parameters
B_target <- 5000        # numero di bootstrap desiderati
S_target <- 24

# check sar_data
if (!exists("sar_data")) stop("sar_data not found")
if (!all(c("Area_m2","Species") %in% names(sar_data))) stop("sar_data must have Area_m2 and Species")
sar_data <- na.omit(sar_data)
n <- nrow(sar_data)
if (n < 2) stop("Not enough rows in sar_data")

# point estimate from original model
sar_model <- lm(log(Species) ~ log(Area_m2), data = sar_data)
coef_orig <- coef(sar_model)
c_orig <- exp(coef_orig[1]); z_orig <- coef_orig[2]
A_min_hat <- (S_target / c_orig)^(1 / z_orig)

# bootstrap with error handling
A_boot <- numeric(0)
attempts <- 0
max_attempts <- B_target * 10   # limite per non loopare all'infinito

while(length(A_boot) < B_target && attempts < max_attempts) {
  attempts <- attempts + 1
  idx <- sample(seq_len(n), size = n, replace = TRUE)
  samp <- sar_data[idx, ]
  # check variance: if log(Species) or log(Area) constant, lm may fail or give NA slope
  if (var(log(samp$Area_m2)) == 0 || var(log(samp$Species)) == 0) next
  
  mod <- tryCatch(
    lm(log(Species) ~ log(Area_m2), data = samp),
    error = function(e) NULL,
    warning = function(w) {
      # convert warnings to continue but still try to use the model
      invokeRestart("muffleWarning")
    }
  )
  if (is.null(mod)) next
  coefs <- try(coef(mod), silent = TRUE)
  if (inherits(coefs, "try-error")) next
  if (any(is.na(coefs))) next
  c_est <- exp(coefs[1]); z_est <- coefs[2]
  # protect against nonsensical z_est (zero or negative can break inversion or be meaningless)
  if (!is.finite(z_est) || z_est <= 0) next
  
  A_val <- try((S_target / c_est)^(1 / z_est), silent = TRUE)
  if (inherits(A_val, "try-error") || !is.finite(A_val) || A_val <= 0) next
  
  A_boot <- c(A_boot, A_val)
}

# check results
n_success <- length(A_boot)
if (n_success < B_target) {
  warning(sprintf("Only %d successful bootstrap samples (requested %d). Consider lowering B or checking data.", n_success, B_target))
}

# summary
ci_lower <- quantile(A_boot, 0.025, na.rm = TRUE)
ci_upper <- quantile(A_boot, 0.975, na.rm = TRUE)

cat("Point estimate A_min (m2):", round(A_min_hat,0), "\n")
cat("Bootstrap (n =", n_success, ") 95% CI (m2):", round(ci_lower,0), "-", round(ci_upper,0), "\n")
cat("Point estimate A_min (ha):", round(A_min_hat/10000,3), "\n")
cat("Bootstrap 95% CI (ha):", round(ci_lower/10000,3), "-", round(ci_upper/10000,3), "\n")

# plot bootstrap distribution
hist(A_boot/10000, breaks = 60, main = paste0("Bootstrap distribution of A_min (ha), S=", S_target),
     xlab = "Minimim Sampling Area (ha)", col = "lightgray", border = "white")
abline(v = A_min_hat/10000, col = "red", lwd = 2)
abline(v = ci_lower/10000, col = "blue", lty = 2)
abline(v = ci_upper/10000, col = "blue", lty = 2)
legend("topright", legend = c("Point est.", "95% CI"), col = c("red","blue"), lty = c(1,2), bty = "n")


### Test del Chi-quadro: goodness-of-fit test ####
# Misura l'efficacia della tecnica di campionamento: quanto il dato atteso di specie campionato per forest management category si avvicina a quello osservato?-
# Chi-quadrato per presenza/assenza con somma per categoria

# Chi-quadrato con gestione frequenze basse (Monte Carlo)
# Righe = plot, colonne = specie


# species_mat: righe = plot, colonne = specie
# nomi righe = PF1, PF2..., RE1..., SE1...

# Identificare categoria dei plot
plot_cats <- ifelse(grepl("pf", rownames(species_mat)), "PF",
                    ifelse(grepl("re", rownames(species_mat)), "RE",
                           ifelse(grepl("se", rownames(species_mat)), "SE", NA)))

# Somma delle presenze per categoria (otteniamo specie x categoria)
species_sum <- aggregate(species_mat, by = list(Category = plot_cats), FUN = sum)
species_sum_t <- t(species_sum[,-1])
colnames(species_sum_t) <- species_sum$Category
rownames(species_sum_t) <- colnames(species_mat)

# Funzione chi-quadrato con gestione valori bassi
chi_sq_species <- function(obs_vec){
  observed <- as.numeric(obs_vec)
  expected <- rep(sum(observed)/length(observed), length(observed))
  
  if(all(expected >= 5)){
    test <- chisq.test(x = observed, p = rep(1/length(observed), length(observed)))
  } else {
    test <- chisq.test(x = observed, p = rep(1/length(observed), length(observed)),
                       simulate.p.value = TRUE, B = 10000)
  }
  return(list(chi2 = test$statistic, p = test$p.value, observed = observed, expected = expected))
}                   
# Applicare il test a ciascuna specie
results <- lapply(1:nrow(species_sum_t), function(i){
  chi_sq_species(species_sum_t[i, ])
})
names(results) <- rownames(species_sum_t)

# Stampare risultati
for(i in 1:length(results)){
  sp <- names(results)[i]
  pval <- results[[i]]$p
  if(pval < 0.05){
    cat(sp, ": p =", round(pval,4), "→ frequenze osservate differiscono significativamente dalle attese\n")
  } else {
    cat(sp, ": p =", round(pval,4), "→ frequenze osservate non differiscono significativamente dalle attese\n")
  }
}


### Kruskal-Wallis test ####
# confronto tra 3 o più gruppi (non parametrico, equivalente a ANOVA non parametrica)

# Seleziona le colonne delle specie (presenza/assenza)
species_cols <- sapply(species_sum, is.numeric)
species_mat <- species_sum[, species_cols]

# Calcola la ricchezza per sito
species_sum$Richness <- rowSums(species_mat)

# Assegna i nomi delle righe come gruppo
species_sum$group <- factor(rownames(species_sum))

# Kruskal–Wallis test tra gruppi
kruskal_res <- kruskal.test(Richness ~ group, data = species_sum)
print(kruskal_res)
 # p-value = 0.368 > 0.05 → non ci sono differenze statisticamente significative nella ricchezza di specie tra i tre gruppi forestali (PF, SE, RE)


## Post-hoc pairwise Wilcoxon ####
pairwise_res <- pairwise.wilcox.test(species_sum$Richness,
                                     species_sum$group,
                                     p.adjust.method = "BH")  # correzione Benjamini-Hochberg
print(pairwise_res)

#  Riassunto con medie e deviazioni standard per ciascun gruppo

summary_df <- com_mat_pa %>%
  group_by(group) %>%
  summarise(
    mean_richness = mean(Richness),
    sd_richness = sd(Richness),
    .groups = "drop"
  )
print(summary_df)














# CONNECTIVITY 
install.packages("tidyverse")
library(tidyverse)  # gestione dati e grafici
install.packages("ggplot2")
library(ggplot2)
install.packages("dplyr")
library(dplyr)


# 2️⃣ Leggi i dati
data <- read.csv2("connectivity_variables.csv")

# Controllo tipi di variabili
str(data)

# Controllo valori mancanti
summary(data)


## Indici sintetici 
### Vegetation diversity: somma di specie/strutture vegetali 
# indice sintetico che rappresenta quante tipologie di vegetazione ci sono per punto

species_columns <- c("big_trees", "cecropias", "palms", "arboreal_ferns", 
                  "climbers", "lianas", "orchids", "epiphytic_bromeliads",
                  "epilithic_bromeliads", "epiphytic_ferns", "marantaceae",
                  "araceae", "bamboo")
# check that the names are correct
names(data)

data$vegetation_diversity <- rowSums(data[, species_columns], na.rm = TRUE)


# 4️⃣ Esplorazione dati

# Istogramma vegetation diversity
# valori bassi, curva spostata verso sinistra = maggior parte dei punti ha scarsa vegetazione, valori alti, istogramma spostato verso destra = maggior parte dei punti con vegetazione ricca
ggplot(data, aes(x=vegetation_diversity)) + 
  geom_histogram(binwidth=1, fill="forestgreen", color="black") +
  theme_minimal() +
  labs(title="Vegetation Diversity Distribution", x="Vegetation Diversity", y="Count")
hist(data$vegetation_diversity)

# L’habitat è abbastanza continuo e omogeneo in termini di struttura vegetale, senza forti contrasti tra punti molto degradati e punti molto intatti. Questo è coerente con l’idea di una foresta secondaria in rigenerazione o paesaggio semi-connesso come quello di Iracambi. La distribuzione quasi normale o Gaussiana permette di usare le variabili come predittore ambientale per spiegare presenza/assenza o frequenza dei mammiferi e/o variazioni del loro activity pattern.


# Scatterplot canopy complexity vs vegetation diversity
ggplot(data, aes(x=canopy_complexity, y=vegetation_diversity)) +
  geom_point() +
  geom_smooth(method="lm", se=FALSE, color="red") +
  theme_minimal() +
  labs(title="Canopy Complexity vs Vegetation Diversity", x="Canopy Complexity", y="Vegetation Diversity")
# mostra come punti con canopy più complessa hanno anche maggiore diversità vegetale

# Boxplot human disturbance
ggplot(data, aes(x=factor(human_disturbance), y=vegetation_diversity)) +
  geom_boxplot(fill="lightblue") +
  theme_minimal() +
  labs(title="Vegetation Diversity vs Human Disturbance", x="Human Disturbance (0-2)", y="Vegetation Diversity")


# 🔧 Normalizzazione delle variabili

# Serve a portare tutte le variabili su scala 0–1, per poterle sommare correttamente

data$human_disturbance_norm <- data$human_disturbance / 2  # già su 0–2, quindi /2

# distanza dalla strada (valori alti = meno disturbo) → invertiamo
data$dist_to_road_norm <- 1 - ((data$dist_to_road_m - min(data$dist_to_road_m, na.rm=TRUE)) /
                                 (max(data$dist_to_road_m, na.rm=TRUE) - min(data$dist_to_road_m, na.rm=TRUE)))

# canopy complexity (più aperto = più disturbo)
data$canopy_norm <- (data$canopy_complexity - min(data$canopy_complexity, na.rm=TRUE)) /
  (max(data$canopy_complexity, na.rm=TRUE) - min(data$canopy_complexity, na.rm=TRUE))


### Disturbo forestale: combinazione di disturbo, strade e canopea

# Pesiamo ugualmente tutte le componenti (puoi modificare i pesi se vuoi)
data$disturbance_index <- (data$human_disturbance_norm + data$dist_to_road_norm + data$canopy_norm) / 3


# 🔍 Controllo risultato

summary(data$disturbance_index)
hist(data$disturbance_index, col="tomato", main="Disturbance Index", xlab="Index value (0–1)")

# NDVI https://www.scielo.br/j/rbeaa/a/7H4yVbZfjcy5c95VzrkFmhd/?lang=pt


### LANDSCAPE ANALYSIS in R (NDVI -> habitat -> fragmentation -> connectivity)

library(terra)            # gestione raster
library(sf)               # vettoriale
library(tidyverse)        # dplyr, ggplot2
library(ggplot2)
library(landscapemetrics) # metriche di paesaggio
library(exactextractr)    # estrazione efficace per buffer
library(gdistance)        # least-cost path
library(raster)           # utility varie (alcune funzioni compatibilità)
library(sp)
library(units)


# 0) Impostazioni - modifica questi percorsi

ndvi_path <- "/Users/anita/Desktop/Unibo/Final intership/Tesi/Thesis/2025-07-18-00_00_2025-07-18-23_59_Sentinel-2_L2A_NDVI16bit.tiff"          # il tuo file NDVI (GeoTIFF)
cams_csv  <- "connectivity_variables.csv"       # file con station_id, lon, lat, trap_nights, ecc.
out_dir   <- "output"                 # cartella output

dir.create(out_dir, showWarnings = FALSE)


# 1) Leggere il raster NDVI e dare uno sguardo ai valori

ndvi <- rast(ndvi_path)
print(ndvi)
hist(ndvi, main="Histogram NDVI (raw)", breaks=50)

# mostriamo summary statistico (min, max, mean)
vals <- values(ndvi, mat = FALSE)
min_val <- min(vals, na.rm = TRUE)
max_val <- max(vals, na.rm = TRUE)
mean_val <- mean(vals, na.rm = TRUE)
sd_val <- sd(vals, na.rm = TRUE)
cat("NDVI stats: min =", min_val, " max =", max_val, 
    " mean =", mean_val, " sd =", sd_val, "\n")

# importo i Geotiff true e false color
tc_ir <- rast("/Users/anita/Desktop/Unibo/Final intership/Tesi/Thesis/2025-07-18-00_00_2025-07-18-23_59_Sentinel-2_L2A_True_color.tiff") 
fc_ir <- rast("/Users/anita/Desktop/Unibo/Final intership/Tesi/Thesis/2025-07-18-00_00_2025-07-18-23_59_Sentinel-2_L2A_False_color.tiff") 
tc_ir
fc_ir
# La funzione rgb() in R si aspetta che i valori siano compresi tra 0 e maxColorValue, che di default è 255, dove = assenza di colore e 255 = colore pieno. Se il tuo raster ha valori più grandi , R non può mappare quelle zone, dando errore.

# bisogna scalarli tra 0 e 1
fc_scaled <- fc_ir / max(values(fc_ir), na.rm=TRUE)
tc_scaled <- tc_ir / max(values(tc_ir), na.rm=TRUE)
# plot them
par(mfrow=c(1,2))  # layout 1 riga 2 colonne

plot(tc_scaled, main="True Color (scaled 0-1)")
plot(fc_scaled, main="False Color (scaled 0-1)")
dev.off()

# prendiamo le bande che ci servono per l'NDVI
NIR <- fc_ir[[1]] # piante lo riflettono perche l'energia è troppo bassa per essere utilizzata: alta nelle zone vegetate
RED <- tc_ir[[1]] # pianto lo assorbono: bassa in zone vegetate

# Normalized Difference Vegetation Index: NDVI = NIR - RED/ NIR + RED
ndvi = (fc_ir[[1]] - tc_ir[[1]]) / (fc_ir[[1]] + tc_ir[[1]]) 
        
plot(ndvi)
cols <- colorRampPalette(c("brown", "orange", "darkgreen"))(50)
cols1 <- colorRampPalette(c("brown","red","orange", "yellow", "darkgreen"))(50) # best palette secondo me
plot(ndvi, col = cols1, legend = TRUE, main = "NDVI")
ndvi

# Crea raster classificato: 0 = absent, 1 = stressed, 2 = healthy
rcl <- matrix(c(
  -1.0, 0.3, 1,
  0.3, 0.6, 2,
  0.6, 1.0001, 3
), ncol=3, byrow=TRUE)

ndvi_class <- classify(ndvi, rcl=rcl)

plot(ndvi_class,
     main = "NDVI Classes on Vegetation status",
     type = "classes",
     levels = c("absent", "stressed", "healthy"),
     col = c("brown", "orange", "darkgreen"))


# 4) Crea raster binario habitat/non-habitat (habitat = ndvi_class >=1)

rcl_habitat <- matrix(c(
  -1.0, 0.3, 1,
  0.3, 1.0001, 2
), ncol=3, byrow=TRUE)

ndvi_class_habitat <- classify(ndvi, rcl=rcl_habitat)

plot(ndvi_class_habitat,
     main = "NDVI Classes on Habitat availability",
     type = "classes",
     levels = c("non-habitat", "habitat"),
     col = c("red", "green")(50))

# Salva i raster
writeRaster(ndvi_scaled, file.path(out_dir,"NDVI_scaled.tif"), overwrite=TRUE)
writeRaster(ndvi_class, file.path(out_dir,"NDVI_class.tif"), overwrite=TRUE)
writeRaster(hab_raster, file.path(out_dir,"habitat_bin.tif"), overwrite=TRUE)


# 5) Delineare patch (clumping) - raster a singolo valore per habitat

# converti in raster con valori 1/NA per usarlo con landscapemetrics
hab_binary <- classify(hab_raster, rbind(c(0,0,NA), c(1,1,1))) # 1 = habitat, NA = no-habitat
writeRaster(hab_binary, file.path(out_dir,"hab_binary_for_metrics.tif"), overwrite=TRUE)

# usa landscapemetrics: meglio lavorare con raster as integer e factors
# crea una directory temporanea per i risultati
patch_raster <- util_patch_id(hab_binary, directions = 8) # funzione utilitaria di terra? (in alternativa clump)
# se util_patch_id non esiste, usa terra::patches o raster::clump via raster
patches <- patches(hab_binary, directions = 8)
plot(patches, col=rainbow(20), main="Patch IDs (habitat)")


# 6) Calcolo metriche di frammentazione (landscapemetrics)
#    - patch-level e landscape-level

# landscapemetrics vuole un raster con valori di classe (0/1) o factor
# converti in object raster di classe compatibile
r_lsm <- raster::raster(file.path(out_dir,"hab_binary_for_metrics.tif"))

# calcola metriche di landscape-level (esempi)
lsm_l <- lsm_l_aic(r_lsm) # esempio: attenzione: usa funzioni appropriate
# Più pratico: calcola un set di metriche comunemente usate
l_metrics <- calculate_lsm(r_lsm, level = "landscape",
                           what = c("lsm_l_area_mn","lsm_l_area_sd","lsm_l_lpi","lsm_l_ed"))
# patch-level
p_metrics <- calculate_lsm(r_lsm, level = "patch",
                           what = c("lsm_p_area","lsm_p_perim","lsm_p_core_mn","lsm_p_enn_mn"))
# salva le tabelle
write.csv(l_metrics, file.path(out_dir, "landscape_metrics.csv"), row.names=FALSE)
write.csv(p_metrics, file.path(out_dir, "patch_metrics.csv"), row.names=FALSE)


# 7) Importa punti fototrappole e calcola covariate locali

cams <- read_csv(cams_csv) %>% 
  mutate(lon = as.numeric(longitude), lat = as.numeric(latitude)) # cambiare nomi se diversi
cams_sf <- st_as_sf(cams, coords = c("lon","lat"), crs = st_crs(ndvi)) # usa CRS del raster

# buffers 100, 250, 500 m: estrai proporzione di habitat e NDVI medio
bufs <- c(100,250,500)
results_list <- list()
for(b in bufs){
  bpoly <- st_buffer(cams_sf, dist = b)
  # exactextractr per percentuale habitat
  prop_hab <- exact_extract(hab_raster, bpoly, 'mean')  # mean of binary gives proportion
  mean_ndvi <- exact_extract(ndvi_scaled, bpoly, 'mean')
  results_list[[as.character(b)]] <- tibble(station_id = cams$station_id,
                                            buffer = b,
                                            prop_hab = prop_hab,
                                            mean_ndvi = mean_ndvi)
}
site_covs <- bind_rows(results_list)
write.csv(site_covs, file.path(out_dir,"site_covariates_buffers.csv"), row.names = FALSE)


# 8) Distanza dai corridor / least-cost: preparare resistance surface

# crea resistance raster: assegna valori (esempio)
# valori: forest primary (ndvi_class == 2) -> 1; secondary -> 5; non-habitat -> 50
res_r <- classify(ndvi_class, rbind(
  c(0,0,50),
  c(1,1,5),
  c(2,2,1)
))
writeRaster(res_r, file.path(out_dir,"resistance.tif"), overwrite=TRUE)

# trasformalo in oggetto Transition per gdistance
res_mat <- as.matrix(res_r, wide=TRUE) # alternativa: use raster::as.matrix
# Easier: use gdistance with raster package
r_raster <- raster::raster(file.path(out_dir,"resistance.tif"))
tr <- gdistance::transition(1 / (r_raster[] + 1e-6), transitionFunction = mean, directions = 8)
tr <- gdistance::geoCorrection(tr, type="c")

# Definisci punti sorgente e target (es. centroid di Iracambi e Serra) - user deve inserire coords
# Esempio placeholder:
source_pt <- cbind(-42.5, -21.22) # lon, lat -> modifica
target_pt <- cbind(-42.45, -21.18)
# convert points to SpatialPoints
sr_sp <- sp::SpatialPoints(source_pt, proj4string = crs(r_raster))
tg_sp <- sp::SpatialPoints(target_pt, proj4string = crs(r_raster))

# costDistance
costd <- costDistance(tr, sr_sp, tg_sp)
cat("Least cost distance:", costd, "\n")

# shortest path
path_sp <- shortestPath(tr, sr_sp, tg_sp, output="SpatialLines")
# salva shapefile
rgdal::writeOGR(path_sp, dsn = file.path(out_dir,"least_cost_path.shp"), layer="lcp", driver="ESRI Shapefile")


# 9) Associare a ciascuna camera la distanza al least-cost path (o al flusso circuitscape)

# convert path to sf
path_sf <- st_as_sf(path_sp)
# compute distance
cams_sf$dist_to_lcp <- st_distance(cams_sf, path_sf) %>% as.numeric()
# salva
write.csv(st_drop_geometry(cbind(station_id = cams$station_id, dist_to_lcp = cams_sf$dist_to_lcp)),
          file.path(out_dir,"distance_to_lcp.csv"), row.names=FALSE)


# 10) Esportare risultati per Google Earth (KML/KMZ)

st_write(cams_sf, file.path(out_dir,"cameras.kml"), delete_dsn=TRUE)
st_write(path_sf, file.path(out_dir,"least_cost_path.kml"), delete_dsn=TRUE)
# per raster puoi convertire a kmz usando gdal_translate (fuori R) o salvare come GeoTIFF e caricare in Google Earth Pro


# Fine - note e avvertenze

cat("Analisi base completata. Controlla i file in:", out_dir, "\n")
