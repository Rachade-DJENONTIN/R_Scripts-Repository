###################### Script pour les calculs des paramètres climatiques à savoir l'indice de précipitation standardisé (SPI) et l'indice de Gaussen ######################
###################### Script for calculating climate parameters, namely the Standardized Precipitation Index (SPI) and the Gaussen Index ######################

######## Importer les packages nécessaires (Import the necessary packages) ########
library(tidyr)
library(dplyr)
library(readxl)
library(writexl)
library(ggplot2)


#### Importer les données climatiques (Import climate data) #########

pluie_data <- read_excel("D:/Dossier CIPMA GAGIEE/GitHub/R_Scripts-Repository/Calcul_de_parametres_climatique/Input/Pluie_data.xlsx")
temp_data <- read_excel("D:/Dossier CIPMA GAGIEE/GitHub/R_Scripts-Repository/Calcul_de_parametres_climatique/Input/Temperature_data.xlsx")

######### Créer un vecteur pour les noms des stations climatiques et des mois contenus dans les fichiers ###########
######### Create a vector for the names of the weather stations and the months contained in the files ###########

station_synoptique <- c("BOHICON", "COTONOU AERO", "KANDI", "NATITINGOU")

mois_ordre <- c("January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December")

####### Extraire les années de début et de fin des analyses (Extract the start and end years of the analyses) ##############

annees <- pluie_data$Annee
start_year <- min(annees)
end_year <- max(annees)
################## Fonction pour le calcul du SPI (Function for the calculation of the SPI) ##################

spi_computation <- function(input) {
  list_spi_excel <- list()
  
  for (s in station_synoptique) {
    #### we are arranging the data to make calculating the spi easier ####
    #### nous organisons les données pour faciliter le calcul du SPI ####
    
    df_station <- input %>%
      select(Annee, Mois, all_of(s))
    df_matrice <- df_station %>% 
      pivot_wider(
        names_from = Mois,
        values_from = s
      )
    df_matrice <- df_matrice %>% select(Annee, all_of(mois_ordre))
    df_matrice$ANN <- rowSums(df_matrice[-1], na.rm = T)
    
    #### Now we compute the spi ####
    #### Maintenant, on calcule le spi ####
    
    Pi <- df_matrice$ANN
    Pm <- mean(df_matrice$ANN, na.rm = T)
    sigma <- sd(df_matrice$ANN, na.rm = T)
    df_matrice$SPI <- (Pi -Pm)/sigma
    
    #### We plot the spi charts ####
    #### Nous traçons les graphiques spi ####
    
    df_matrice$Classe <- cut(df_matrice$SPI, breaks = c(-Inf, -0.5, 0.5, Inf),
                            labels = c("Dry Year", "Normal year", "Wet year")) 
    
    p <- ggplot(df_matrice, aes(x = Annee, y = SPI, fill = Classe)) +
      geom_bar(stat = "identity", color = "black") + 
      scale_fill_manual(values = c("Dry Year" = "red", "Normal year" = "grey80", "Wet year" = "white" )) +
      labs(title = paste0("Standardized Precipitation Index (SPI) - ", s),
           subtitle = paste("Pm =", round(Pm, 2), "mm | Sigma =", round(sigma, 2)),
           x = "Year", y = "SPI") +
      scale_x_continuous(breaks = seq(start_year, end_year, 1)) +
      theme(
        axis.text.x = element_text(angle = 90, vjust = 0.5, size = 8),
        
        panel.background = element_rect(fill = "white", color = NA),
        plot.background = element_rect(fill = "white", color = "black"),
        
        panel.grid.major.x = element_blank(), 
        panel.grid.minor.x = element_blank(),
        
        panel.grid.major.y = element_line(color = "grey90"), 
        panel.grid.minor.y = element_blank(),
        
        axis.text = element_text(color = "black"),
        axis.title = element_text(face = "bold")
      )
    #### We export the result ####
    #### Nous exportons le résultat ####
    
    ggsave(paste0(spi_output_path, "SPI_", s, "_from_", start_year, "_to_", end_year, ".png"),
           plot = p,
           width = 10,
           height = 5)
    #### Now we push the current df_matrice in the list for the excel file ####
    #### Maintenant, nous poussons le df_matrice actuel dans la liste pour le fichier Excel ####
    
    list_spi_excel[[s]] <- df_matrice
  }
  #### We export th excel file containing the ordonned data and SPI values ####
  #### Nous exportons le fichier Excel contenant les données ordonnées et les valeurs SPI ####
  write_xlsx (list_spi_excel, paste0("D:/Dossier CIPMA GAGIEE/GitHub/R_Scripts-Repository/Calcul_de_parametres_climatique/Graphics_outputs/SPI_file.xlsx"))

  }
##### Nous définissons spi_output_path (le chemin de stockage des résultats) et nous exécutons la fonction #####
##### We define spi_output_path (the path for storing results) and run the function #####

spi_output_path <- "D:/Dossier CIPMA GAGIEE/GitHub/R_Scripts-Repository/Calcul_de_parametres_climatique/Graphics_outputs/"

spi_1971_2015 <- spi_computation(pluie_data)


################## Script to produce heatmap by using gaussen index (Script pour produire une carte thermique en utilisant l'indice de Gaussen) ################## 

gaussen_computation <- function (pluie, temp) {
  for (s in station_synoptique){
    
    #### We prepare rain and temperature data for gaussen computation ####
    #### Nous préparons les données de pluie et de température pour le calcul de Gaussen ####
    
    rain_file <- pluie %>%
      select(Annee, Mois, P = all_of(s))
    temp_file <- temp %>%
      select(Annee, Mois, s, T = all_of(s))
    
    df_gaussen <- inner_join(rain_file, temp_file, by = c("Annee", "Mois"))%>%
      filter(!is.na(T))
    
    #### We apply the condition according to the gaussen index ####
    #### Nous appliquons la condition selon l'indice de Gaussen ####
    
    df_gaussen <- df_gaussen %>%
      mutate(Statut = ifelse(P < (2*T), "Dry month", "Rainy month"))
    df_gaussen$Mois <- factor(df_gaussen$Mois, levels = mois_ordre)
    
    #### We plot the gaussen heatmap chart ####
    #### Nous traçons les heatmap de l'indice de Gaussen ####
    
    heatmap <- ggplot(df_gaussen, aes(x = Annee, y = Mois, fill = Statut)) +
      geom_tile(color = "white", linewidth = 0.2) +
      scale_fill_manual(values = c("Dry month" = "red", "Rainy month" = "blue")) +
      labs(title = paste0("Evolution of dry and rainy months at ", s, " from ", start_year, " to ", end_year),
           x = "Year",
           y = "Month") +
      scale_x_continuous(breaks = seq(start_year, end_year, 1))+
      scale_y_discrete(limits = rev(mois_ordre)) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 90, vjust = 0.5, size = 8),
        plot.background = element_rect(fill = "white", color = "black"),
        legend.position = "bottom",
        legend.box = "horizontal",
        legend.title = element_text(vjust = 0.8)
      ) + guides(fill = guide_legend(title.position = "left", nrow = 1))
    
    #### We export the result ####
    #### Nous exportons le résultat ####
    
    ggsave(paste0(gaussen_output_path, "Gaussen_index_at_", s, "_from_", start_year, "_to_", end_year, ".png"),
           plot = heatmap,
           width = 10,
           height = 5) 
  }
}

##### Nous définissons gaussen_output_path (le chemin de stockage des résultats) et nous exécutons la fonction #####
##### We define gaussen_output_path (the path for storing results) and run the function #####

gaussen_output_path <- "D:/Dossier CIPMA GAGIEE/GitHub/R_Scripts-Repository/Calcul_de_parametres_climatique/Graphics_outputs/"
gaussen_computed <- gaussen_computation(pluie_data, temp_data)
