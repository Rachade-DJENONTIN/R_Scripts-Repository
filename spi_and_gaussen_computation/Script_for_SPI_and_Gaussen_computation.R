###################### Script pour les calculs des tendances ######################

library(tidyr)
library(dplyr)
library(readxl)
library(writexl)
library(ggplot2)

#### We import the climatic data
pluie_1971_2015 <- read_excel("D:/Dossier_Palmier_a_huile_Master/Articles/Article_1/Params_clims_observe_1971_2015/Pluie_observe_1971_2015.xlsx")
temp_1971_2015 <- read_excel("D:/Dossier_Palmier_a_huile_Master/Articles/Article_1/Params_clims_observe_1971_2015/Tmean_observe_1971_2015.xlsx")
hum_1971_2015 <- read_excel("D:/Dossier_Palmier_a_huile_Master/Articles/Article_1/Params_clims_observe_1971_2015/Hmean_observe_1971_2015.xlsx")
sund_1971_2015 <- read_excel("D:/Dossier_Palmier_a_huile_Master/Articles/Article_1/Params_clims_observe_1971_2015/SunD_observe_1971_2015.xlsx")

station_synoptique <- c("BOHICON", "COTONOU AERO", "KANDI", "NATITINGOU", "PARAKOU", "SAVE")

mois_ordre <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")

################## Script for SPI computation ##################

spi_computation <- function(input) {
  list_spi_excel <- list()
  
  for (s in station_synoptique) {
    #### we are arranging the data to make calculating the spi easier
    df_station <- input %>%
      select(Annee, Mois, all_of(s))
    df_matrice <- df_station %>% 
      pivot_wider(
        names_from = Mois,
        values_from = s
      )
    df_matrice <- df_matrice %>% select(Annee, all_of(mois_ordre))
    df_matrice$ANN <- rowSums(df_matrice[-1], na.rm = T)
    
    #### Now we compute the spi
    Pi <- df_matrice$ANN
    Pm <- mean(df_matrice$ANN, na.rm = T)
    sigma <- sd(df_matrice$ANN, na.rm = T)
    df_matrice$SPI <- (Pi -Pm)/sigma
    
    #### We plot the spi charts
    df_matrice$Classe <- cut(df_matrice$SPI, breaks = c(-Inf, -0.5, 0.5, Inf),
                            labels = c("Dry Year", "Normal year", "Wet year")) 
    
    p <- ggplot(df_matrice, aes(x = Annee, y = SPI, fill = Classe)) +
      geom_bar(stat = "identity", color = "black") + 
      scale_fill_manual(values = c("Dry Year" = "red", "Normal year" = "grey80", "Wet year" = "white" )) +
      labs(title = paste0("Standardized Precipitation Index (SPI) - ", s),
           subtitle = paste("Pm =", round(Pm, 2), "mm | Sigma =", round(sigma, 2)),
           x = "Year", y = "SPI") +
      scale_x_continuous(breaks = seq(1971, 2015, 1)) +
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
    #### We export the result
    ggsave(paste0(spi_path, "SPI ", s, ".png"),
           plot = p,
           width = 10,
           height = 5)
    #### Now we push the current df_matrice in the list for the excel file
    list_spi_excel[[s]] <- df_matrice
  }
  #### We export th excel file containing the ordonned data and SPI values
  write_xlsx (list_spi_excel, paste0("D:/Dossier_Palmier_a_huile_Master/Articles/Article_1/SPI_file.xlsx"))

  }

spi_path <- "D:/Dossier_Palmier_a_huile_Master/Articles/Article_1/Graphiques/SPI/"

spi_1971_2015 <- spi_computation(pluie_1971_2015)

################## Script to produce heatmap by using gaussen index ################## 

gaussen_computation <- function (pluie, temp) {
  for (s in station_synoptique){
    
    #### We prepare rain and temperature data for gaussen computation
    rain_file <- pluie %>%
      select(Annee, Mois, P = all_of(s))
    temp_file <- temp %>%
      select(Annee, Mois, s, T = all_of(s))
    
    df_gaussen <- inner_join(rain_file, temp_file, by = c("Annee", "Mois"))%>%
      filter(!is.na(T))
    
    #### We apply the condition according to the gaussen index
    df_gaussen <- df_gaussen %>%
      mutate(Statut = ifelse(P < (2*T), "Dry month", "Rainy month"))
    df_gaussen$Mois <- factor(df_gaussen$Mois, levels = mois_ordre)
    
    #### We plot the gaussen heatmap chart
    heatmap <- ggplot(df_gaussen, aes(x = Annee, y = Mois, fill = Statut)) +
      geom_tile(color = "white", linewidth = 0.2) +
      scale_fill_manual(values = c("Dry month" = "red", "Rainy month" = "blue")) +
      labs(title = paste0("Evolution of dry and rainy months at ", s, " from 1971 to 2015"),
           x = "Year",
           y = "Month") +
      scale_x_continuous(breaks = seq(1971, 2015, 1))+
      scale_y_discrete(limits = rev(mois_ordre)) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 90, vjust = 0.5, size = 8),
        plot.background = element_rect(fill = "white", color = "black"),
        legend.position = "bottom",
        legend.box = "horizontal",
        legend.title = element_text(vjust = 0.8)
      ) + guides(fill = guide_legend(title.position = "left", nrow = 1))
    
    #### We export the result
    ggsave(paste0(hm_path, "Gaussen_", s, "_1971_2015.png"),
           plot = heatmap,
           width = 10,
           height = 5) 
  }
}

hm_path <- "D:/Dossier_Palmier_a_huile_Master/Articles/Article_1/Graphiques/Gaussen_heatmap/"
gaussen_computed <- gaussen_computation(pluie_1971_2015, temp_1971_2015)
