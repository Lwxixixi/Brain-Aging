#DTI-ALPS associtions visualization

library("ggplot2")
library("ggtext")
library(openxlsx)
library(tidyverse)
library(RColorBrewer)
library(dplyr)

#=============================================================================
#Associations of influencing factors with DTI-ALPS index
#=============================================================================

######Circular_barplot_ALPS_factors
data<- read.xlsx("ALPS_ML_importance.xlsx", sheet = 1)
data$value_a <- ifelse(data$value>=0.01,0.01,data$value)
data$value <- data$value_a

empty_bar <- 2 
data$group <- as.factor(data$group) 
to_add <- data.frame( matrix(NA, empty_bar*nlevels(data$group), ncol(data)) )
colnames(to_add) <- colnames(data)
to_add$group <- rep(levels(data$group), each=empty_bar)
data <- rbind(data, to_add)
data <- data %>% arrange(group)
data$id <- seq(1, nrow(data))

data = data %>% arrange(group, value)
data$id <- seq(1, nrow(data))
label_data <- data
number_of_bar <- nrow(label_data)
angle <- 90 - 360 * (label_data$id-0.5) /number_of_bar 
label_data$hjust <- ifelse( angle < -90, 1, 0)
label_data$angle <- ifelse(angle < -90, angle+180, angle)

base_data <- data %>% 
  group_by(group) %>% 
  summarize(start=min(id), end=max(id) - empty_bar) %>%
  rowwise() %>% 
  mutate(title=mean(c(start, end)))

grid_data <- base_data
grid_data$end <- grid_data$end[ c( nrow(grid_data), 1:nrow(grid_data)-1)] + 0.7
grid_data$start <- grid_data$start - 0.7
grid_data <- grid_data[-1,]

max_label_length <- max(nchar(as.character(data$id))) 
max_angle <- (max_label_length / nrow(data)) * 2 * pi  

p<-ggplot(data, aes(x=as.factor(id), y=-value, fill=group)) + 
  geom_bar(stat="identity", alpha=0.7,linewidth = 1.5) + 
  
  scale_fill_manual(values =c("#DA80C0", "#8F8AC0","#4CB290","#E48B48","#EBD343" ,"#5271BE","#B40000","#8C8C8C"))+
  coord_polar(theta = "x") + 
  ylim(-0.010,0.005) + 
  coord_polar()+
  geom_segment(data=grid_data, aes(x = end, y = 0, xend = start, yend =0), colour = "black", alpha=1, size=0.8 , inherit.aes = FALSE ) +
  coord_polar()+
  annotate("text", x = rep(-2,3), y = c(-0.01, -0.001, -0.0001), label = c("10-2", "10-3", "10-4") , color="grey", size=2.8 , angle=0, fontface="bold", hjust=0) +
  geom_hline(yintercept = -0.001, linetype="dashed", color = "red", alpha = 0.5)+
  coord_polar(theta = "y") +
  coord_polar() + 
  theme_minimal() +
  theme(
    legend.position = c(1.2, 0.5),  
    legend.title = element_text(size = 15),  
    legend.text = element_text(size = 15),  
    axis.text = element_blank(),  
    axis.title = element_blank(), 
    panel.grid = element_blank(), 
    plot.margin = unit(c(1,4,3,-2), "cm"),  
    text = element_text( size = 15),
  ) +
  scale_fill_manual(values = c("1" = "#DA80C0", "2" ="#8F8AC0", "3" = "#4CB290","4"="#E48B48","5"="#EBD343" ,"6"="#5271BE","7"="#B40000","8"="#8C8C8C"),
                    name = "Categories", 
                    labels = c("Sociodemographics",
                               "Lifestyle",
                               "Pulmonary",
                               "Musculoskeletal",
                               "General health",
                               "Life events",
                               "Cardiovascular",
                               "Psychosocial factors"
                    ))+  
  geom_segment(data=base_data, aes(x = start, y = -0.000001, xend = end, yend = -0.000001), colour = "grey80", alpha=1, size=1 , inherit.aes = FALSE ) +
  geom_segment(data=base_data, aes(x = start, y = -0.0025, xend = end, yend = -0.0025), colour = "grey80",linetype = "solid", alpha=1, size=1 , inherit.aes = FALSE ) +
  geom_segment(data=base_data, aes(x = start, y = -0.005, xend = end, yend = -0.005), colour = "grey80",linetype = "solid", alpha=1, size=1 , inherit.aes = FALSE ) +
  geom_segment(data=base_data , aes(x = start-1, y = 0.0044, xend = end+1, yend =0.0044), colour =c("#E6A8D4", "#CDCBE3","#A7D9C8","#F2C5A4","#F4E796" ,"#B4C1E2","#E4A6A6","#CDCDCD"), alpha=0.8, size=70 , inherit.aes = FALSE )+
  geom_text(data=label_data, aes(x=id, y=0.001, label=Rename, hjust=hjust), 
            color=ifelse(label_data$value > 0.0033, "red", "black"), 
            fontface="bold",
            alpha=1, 
            size=3, 
            angle= label_data$angle,
            family = "sans",
            inherit.aes = FALSE )

p