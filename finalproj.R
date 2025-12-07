library(readr)
library(ggplot2)
library(caret)
library(neuralnet)
library(dplyr)

library(readr)
Pokemon <- read_csv("Pokemon.csv")
View(Pokemon)

#label encodes and deletes old columns of data
Pokemon$type_encoded <- as.numeric(factor(Pokemon$`Type 1`))
Pokemon <- Pokemon %>% select(-`Type 1`)
Pokemon$legendary_encoded <- as.numeric(factor(Pokemon$Legendary))
Pokemon <- Pokemon %>% select(-Legendary)
Pokemon <- Pokemon %>% select(-`Type 2`)
Pokemon <- Pokemon %>% select(-Name)
View(Pokemon)

install.packages("cluster")
library(cluster)

install.packages("cluster")
library(cluster)
#make sure it reproducable, and creates 2 centers,and it reruns 20 times
set.seed(240)
kmeans.re <- kmeans(Pokemon, centers = 2, nstart = 20)
#scatter plot between attack and defense
plot(Pokemon[c("Attack", "Defense")], main="Unlabeled Data")
# reclusters the plots and creates the new plots
y_kmeans <- kmeans.re$cluster 
clusplot(Pokemon[, c("Attack", "Defense")], 
         y_kmeans, 
         lines = 0, 
         shade = TRUE, 
         color = TRUE, 
         labels = 0, 
         plotchar = FALSE, 
         span = TRUE, 
         main = paste("Cluster iris"), 
         xlab = 'Defense', 
         ylab = 'Attack')
#import new libraries
library(ggplot2)
library(ggExtra)

# Counts Chart
theme_set(theme_bw())  # pre-set the bw theme.
g <- ggplot(Pokemon, aes(Attack, Defense))
g + geom_count(col="tomato3", show.legend=F) +
  labs(subtitle="Pokemon: Attack vs Defense", 
       y="Attack", 
       x="Defense", 
       title="Counts Plot")
#are pokemon attack or defense heavy or is the pokemons attack and defense correlated
