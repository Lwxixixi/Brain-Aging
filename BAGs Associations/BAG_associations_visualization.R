# BAG_associations_visualization
# This script presents the code for visualizing the main results of BAGs association analyses. 
# For code snippets that are similar or identical, only a single representative example is provided.

library(openxlsx)
library(data.table)
library(tidyverse)
library(dplyr)
library(stringr)
library(ggplot2)
library(ggpubr)
library(ggtext)
library(ggalt)
library(ggridges)
library(ggprism)
library(RColorBrewer)
library(pROC)
library(extrafont)
library(pheatmap)
library(ComplexHeatmap)
library(qqman)

#=============================================================================
#1. Associations of organ age gap on brain and cognition age gap
#=============================================================================
###### Brain and multi-organ age gaps among different age groups
data <- read.csv('Brain_Organ_age_gap.csv')
data$system<-factor(
  data$system,
  levels=c("Brain",
           "Cardiovascular",
           "Cognition",
           "Musculoskeletal",
           "Pulmonary"),
  labels=c("Brain",
           "Cardiovascular",
           "Cognition",
           "Musculoskeletal",
           "Pulmonary"))

phy.cols<-c("#377EBF","#B40000",
            "#8C8C8C","#E48B48",
            "#4CB290")

p1 <- ggplot(
  data = data,
  aes(x = age_group,
      y = age_gap_resid,
      group = system,
      colour = system)) +
  geom_point(size = 3) + 
  labs(x = "Age Group",
       y = "Organ Age Gap") +
  geom_xspline(spline_shape = -0.5) + 
  scale_x_discrete(limits = c("45-50", "50-55", "55-60", "60-65", "65-70", "70-75", "75-80")) +
  scale_colour_manual(values = phy.cols)+
  theme(
    
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(), 
    panel.background = element_blank(), 
    plot.background = element_blank(),
    legend.position = "bottom",
    axis.ticks.x = element_line(color = "black", size = 0.5), 
    axis.ticks.y = element_line(color = "black", size = 0.5),  
    axis.line = element_line(color = "black", size = 0.5), 
    axis.ticks = element_line(color = "black"), 
    axis.text = element_text(color = "black"),
    text = element_text(face = "plain", size = 12, color = "black"),
  )
print(p1)
ggsave(
  "Fig_Brain_Organ_age_gap.pdf",
  plot = p1, 
  width = 6, 
  height = 4, 
  units = "in",
  device = cairo_pdf
)

######Brain and multi-organ age gaps among different age groups stratified by sex
system_list = list('Brain', 'Cardiovascular', 'Cognition', 'Musculoskeletal', 'Pulmonary')
for (system in system_list){
  file_name <- str_c('Sex_group_', system,'.csv')
  data <- read.csv(file_name)
  data$group<-factor(
    data$group,
    levels=c("All",
             "Female",
             "Male"),
    labels=c("All",
             "Female",
             "Male"))
  phy.cols<-c("#FFBC80","#F5867F","#6B98C4")
  
  p1 <- ggplot(
    data = data,
    aes(x = age_group,
        y = age_gap_resid,
        group = group,
        colour = group)) +
    geom_point(size = 3) +  
    labs(x = "Age Group",
         y = "Organ Age Gap") +
    geom_xspline(spline_shape = -0.5) + 
    scale_x_discrete(limits = c("45-50", "50-55", "55-60", "60-65", "65-70", "70-75", "75-80")) +
    scale_colour_manual(values = phy.cols)+
    theme(
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(), 
      panel.background = element_blank(), 
      plot.background = element_blank(), 
      legend.position = "bottom", 
      axis.ticks.x = element_line(color = "black", size = 0.5), 
      axis.ticks.y = element_line(color = "black", size = 0.5), 
      axis.line = element_line(color = "black", size = 0.5),  
      axis.ticks = element_line(color = "black"),  
      axis.text = element_text(color = "black"),
      text = element_text(face = "plain", size = 12, color = "black"),
    )
  
  pdf_path = str_c('Fig_Age_gaps_Sex_', system,'.pdf')
  ggsave(
    pdf_path,
    plot = p1, 
    width = 6, 
    height = 4, 
    units = "in",
    device = cairo_pdf
  )
}

#=============================================================================
#2.BAGs in healthy controls and diseased individuals
#=============================================================================
######BAG comparison in healthy controls and disease individuals
data<-read.csv("All_disease_healthy_group_predictions.csv")
data$Group <- "Healthy"
data0 <- data[, c(5,6)]
data<-read.csv("All_disease_disease_group_predictions.csv")
data$Group <- "Disease"
data1 <- data[, c(5,6)]
dt <- rbind(data0, data1)

colours <- c("#BAC8E1", "#F3B9E2")
p <- ggviolin(dt, 
              x = "Group",  
              y = "age_gap_resid", 
              fill = "Group",  
              color = "Group", 
              palette = colours,
              width = 0.5,  
              add = "boxplot",  
              add.params = list(fill = "white", color = "black", width = 0.15)) +  
  stat_compare_means(method = "t.test", 
                     comparisons = list(c("Healthy", "Disease")),  
                     label = "p.signif", 
                     label.x = 1.5) +  
  labs(x = "",  
       y = "Brain Age Gap (years)", 
       title = "") +  
  theme(
    legend.position = "none", 
    axis.title.y = element_text(size = 22), 
    axis.text.y = element_text(size = 20), 
    axis.text.x = element_text(size = 20) 
  )
print(p)
ggsave("Brain_age_gaps_disease_Violin.pdf", 
       plot = p, 
       width = 3.5, 
       height = 4.4, 
       units = "in",   
       dpi = 300,
       device = "pdf"
)

######BAG comparison in healthy controls and systemic diseases individuals
data<-read.csv("Results_brain_age_gap_disease_system.csv")
data<-as.data.frame(data)
p <- ggplot(data, aes(Cohens_d, forcats::fct_reorder(Condition, Cohens_d))) +
  geom_segment(aes(xend = 0, yend = Condition), linewidth = 1) +
  geom_point(aes(col = logp, size = abs(Cohens_d))) +
  scale_colour_gradientn(colours = c("#5271BE", "#C8669C")) +
  scale_size_continuous(range = c(3, 6)) +
  scale_x_continuous(limits = c(0, 0.8)) +
  theme_classic() +
  xlab("Cohen's d") +
  ylab(NULL) +
  theme(
    axis.text.x = element_text(size = 16, color = "black"),  
    axis.text.y = element_blank(),  
    axis.title.x = element_text(size = 18,  face = "bold", color = "black"),
    axis.title.y = element_blank(), 
    axis.ticks.y = element_blank(), 
    legend.position = c(0.8, 0.4),
    legend.key.size = unit(0.5, "cm"),  
    legend.spacing.y = unit(0.4, "cm"),  
    legend.title = element_text(size = 14,  face = "bold",color = "black"), 
    legend.text = element_text(size = 14,  color = "black") 
  ) +
  geom_text(aes(label = Condition, x = 0, y = Condition), 
            size = 6, 
            color = "black",
            angle = 0,
            hjust = 0, 
            vjust = -0.5)+ 
  labs(colour = "-log(p-value)", size = "Effect Size")
p

ggsave("Brain_age_gap_disease_system_Lollipop.pdf", 
       plot = p, 
       width = 4, 
       height = 6.5, 
       units = "in", 
       dpi = 300,
       device = "pdf"
)

#######BAG comparison in healthy controls and single disease individuals
disease_list <- list('Multiple_sclerosis','Dementia&Parkinsonism','Bipolar_disorder',
                     'Schizophrenia', 'Depression', 'Anxiety_disorders')
d_data <- read.csv('Results_brain_age_gap_disease_single.csv')
d_values <- data.frame(disease = d_data$Condition, Cohens_d = d_data$Cohens_d)

combined_all_data <- data.frame()
for (disease in disease_list) {
  disease_file_name <- str_c('disease_group/', 
                             disease, '_2_disease_group_predictions.csv')
  healthy_file_name <- str_c('healthy_group/', 
                             disease, '_2_healthy_group_predictions.csv')
  disease_df <- read.csv(disease_file_name)
  healthy_df <- read.csv(healthy_file_name)
  disease <- gsub('_',' ',disease)
  
  disease_data <- data.frame(age_gap = disease_df$age_gap_resid, group = "Disease", disease = disease)
  healthy_data <- data.frame(age_gap = healthy_df$age_gap, group = "Healthy", disease = disease)
  combined_data <- rbind(disease_data, healthy_data)
  combined_all_data <- rbind(combined_all_data, combined_data)
}
combined_all_data <- merge(combined_all_data, d_values, by = "disease", all.x = TRUE)

p <- ggplot() +
  geom_density_ridges(data = subset(combined_all_data, group == "Healthy"),
                      aes(x = age_gap, y = disease, fill = fill_group),
                      scale = 0.95, rel_min_height = 0.01, 
                      color = "#999999", size = 1,  
                      fill = "gray", alpha = 0.5) +  
  geom_density_ridges(data = subset(combined_all_data, group == "Disease"),
                      aes(x = age_gap, y = disease, fill = Cohens_d),
                      scale = 0.95, rel_min_height = 0.01,
                      color = "#C72228", size = 1, 
                      alpha = 0.8) +  
  scale_y_discrete(expand = c(0, 0)) +
  scale_x_continuous(expand = c(0, 0), name = "Brain Age Gaps (years)", limits = c(-10, 10)) + 
  geom_vline(xintercept = 0, linetype = "dashed", color = "dimgrey", size = 0.8) +  
  scale_fill_gradient(low = "#F4857E", high = "#C72228", 
                      limits = c(0.0, 1),
                      name = "Cohen's d", na.value = "gray") +  
  coord_cartesian(clip = "off") +
  theme_ridges(center = TRUE) +
  theme(
    axis.title.y = element_blank(),
    axis.text.y = element_blank(),  
    axis.ticks.x = element_line(size = 0.8, color = "dimgrey"),  
    axis.title.x = element_blank(),
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(),  
    panel.background = element_blank()) 
print(p)

ggsave("Brain_age_gap_disease_single_Ridgeline1.pdf", 
       plot = p, 
       width = 8, 
       height = 3, 
       units = "in", 
       dpi = 300,
       device = "pdf"
)

#other two panels are the same as the above

######BAG comparison in healthy controls, MCI, and AD individuals in validation set
##ADNI_UKB
df0<-read.csv("healthy_group/predictions_healthy.csv")
df0$group<-"Healthy" 
df1<-read.csv("disease_group/predictions_ADandMCI.csv")
df1$group<-"MCI_AD" 
df<-rbind(df0,df1) 
t.test(age_gap_resid ~ group, data = df)

df %>%
  group_by(group) %>%
  summarise(
    Mean = round(mean(age_gap_resid, na.rm = TRUE), 3),
    SD = round(sd(age_gap_resid, na.rm = TRUE), 3),
    .groups = 'drop'
  ) %>%
  mutate(across(where(is.numeric), round, 3))

df$group <- factor(df$group, levels = c("Healthy", "MCI_AD"))
unique(df$group)
p <- ggplot(df, aes(factor(group), age_gap_resid, color = group)) + 
  geom_boxplot(fill = NA, alpha = 0.9, width = 0.4, outlier.shape = NA, linewidth = 0.8) +
  theme_classic() +  
  scale_color_manual(values = c("#989494","#4F81BD")) +  
  xlab("Disease Group") +  
  ylab("Brain age gap (years)") + 
  stat_compare_means(method = "t.test", 
                     comparisons = list(c("Healthy", "MCI_AD")), 
                     label = "p.signif",  
                     size = 4,  
                     textsize = 12,
                     label.x = c(1.5),
                     label.y = c(16))+
  theme(
    axis.line = element_line(linewidth = 0.5),  
    axis.text = element_text(size = 12),
    legend.background = element_blank(),
    legend.position = "none",
    axis.text.x = element_text(angle = 0, color = 'black', hjust = 0.5, size = 10, family = "Arial"),
    axis.text.y = element_text(size = 10, color = 'black', family = "Arial"),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size = 11, color = 'black', family = "Arial")
  ) 
p
ggsave("Brain_age_MCI_ADNI_Boxplot.pdf", 
       plot = p2, 
       width = 2, 
       height = 2.5, 
       units = "in", 
       dpi = 300)

##TALENT_UKB: same as the ADNI_UKB

#=============================================================================
#3. Proteomic analysis of BAGs
#=============================================================================

######Associations of proteins with BAG
res <- read.csv("Regression_Brain_age_Proteomics_total.csv",header = T)
res <- subset(res, abs(Standardized)<0.3)
res$status <- 'stable'
res$status[res$Standardized > 0.06 & res$log_pvalue > -log10(0.05 / 2923)] <- 'up'
res$status[res$Standardized < -0.06 & res$log_pvalue > -log10(0.05 / 2923)] <- 'down'
labeldata <- subset(res, abs(log_pvalue) > 10)
id <- order(labeldata$log_pvalue, decreasing = TRUE)
labeldata <- labeldata[id,]

print(res$Variable)
label <- c("BCAN", "ACY1", "CPM", "GDF15", "FGF21", "CES1", "NCAN", "HAVCR1", "GGT1", "CTSD", 
           "ERBB2", "ADM", "PLA2G15", "VWA1", "ADGRD1", "IGF2R", "PRSS8", "PLAT", "HGF", "LEP", 
           "HEG1", "SCLY")

p <- ggplot(res, aes(x = Estimate, y = log_pvalue)) +
  geom_point(aes(color = log_pvalue, size = log_pvalue), alpha = 0.8) +
  geom_vline(xintercept = 0, linetype = "dashed", color = '#737373') +
  geom_hline(yintercept = -log10(0.05/2923), linetype = "dashed", color = '#737373') +
  theme_bw() +
  scale_color_gradientn(colours = rev(brewer.pal(11, 'RdYlBu'))) +
  scale_size_continuous(range = c(0.5, 3), limits = c(0, max(res$log_pvalue, na.rm = TRUE))) +
  geom_text_repel(data = labeldata[1:10, ], 
                  aes(label = Variable, color = log_pvalue),
                  size = 2.5, max.overlaps = 12) +
  theme(legend.background = element_blank(),
        legend.position = c(0.7,0.87),
        legend.direction = "horizontal", 
        legend.text = element_text(size = 7, color = 'black', vjust = 14),
        legend.title = element_text(size = 7, color = 'black', vjust = 1),
        legend.key.size = unit(0.25, "cm"),
        legend.spacing.y = unit(0.3, "cm"),
        axis.text.x = element_text(angle = 0, color = 'black', hjust = 0.5, size = 8),
        axis.text.y = element_text(size = 8, color = 'black'),
        axis.title.x = element_text(size = 9, color = 'black', face = "bold"),
        axis.title.y = element_text(size = 9, color = 'black', face = "bold"),
        panel.grid.major = element_blank(),  
        panel.grid.minor = element_blank(),  
        panel.background = element_blank())+  
  xlab('Beta for BAG') +
  ylab('-Log10(p-value)') +
  guides(size = FALSE, 
         color = guide_colorbar(title = '-Log10(p-value)')) 
print(p)
ggsave("Brain_age_Proteomics_Volcano.pdf", 
       plot = p,
       width = 3,  
       height = 3, 
       units = "in",   
       dpi = 300,
       device = "pdf"
)

######Tissue specificity classification of 45 BAG-related proteins 
file_path <- "sub_heatmap.csv"
df <- read.csv(file_path, header = FALSE)
colnames(df) <- as.character(df[1, ])
df[] <- lapply(df, as.numeric)
expression_data <- df[, 1:14]
expression_data_zscore <- t(scale(t(expression_data)))
df_zscore <- cbind(df[, 1], expression_data_zscore)
df_zscore <-df_zscore[,-1]
df_zscore
df_zscore <- as.matrix(df_zscore) 

row_group <- as.matrix(read.delim('sub_annotation_row.txt', row.names = 1))
col_group <- as.matrix(read.delim('sub_annotation_col.txt', row.names = 1))
row_group
col_group
print(names(df))
Heatmap(df_zscore,
        row_split = row_group, column_split = col_group,  
        left_annotation = HeatmapAnnotation(
          Class = row_group, which = 'row', show_annotation_name = FALSE, 
          col = list(Class= c('skeletal' = '#E48B48', 'heart' = '#B40000', 'lung' = '#4CB290','bone marrow'= '#E6A8D4', "adipose" = '#8F8AC0',"nervous" = '#377EBF'))
        ),
        top_annotation = HeatmapAnnotation(
          Group = col_group, which = 'column', show_annotation_name = FALSE, 
          col = list(Group=c('1' = '#E48B48','2' = '#B40000', '3' = '#4CB290','4'= '#E6A8D4','5' = '#8F8AC0','6' = '#377EBF'))
        ),
        col = colorRampPalette(c("#105CA8", "#C8DDF2","#FAB294","#D71F21"))(100),  
        heatmap_legend_param = list(title = "Z-score", 
                                    title_gp = gpar(fontsize = 14),  
                                    labels_gp = gpar(fontsize = 12),  
                                    legend_height = unit(6, "cm"), 
                                    legend_width = unit(1, "cm")    
        )
)

######BAG-related proteins and dementia risk
df <- read.csv("Results_positive_protein_tissue.csv")
df1 <- df[(1:45), c(2,7)]
colnames(df1) <- c('Protein', 'Tissue')

df2 <- read.csv("Cox_Proteomics_dementia.csv")
data <- merge(df1,df2,by="Protein")
data <- data[,c(1,2,6:9)]
data_p <- subset(data, P.value < 0.05/45)
data_r2 <- data_p %>%
  arrange(HR) %>%         
  mutate(Protein = factor(Protein, levels = unique(Protein)))  

p <- ggplot(data_r2,                  
            aes(x = Protein,       
                y = HR,      
                color = Tissue))+            
  geom_point(size = 2.5) +              
  geom_errorbar(aes(ymin = HR_Lower_95CI,     
                    ymax = HR_Upper_95CI),    
                size = 0.8,
                width = 0.3) +        
  geom_hline(yintercept = 1,         
             linetype = "dashed",    
             color = "black") +       
  scale_color_manual(values = c("skeletal" = "#E48B48",  
                                "heart" = "#B70B0B",     
                                "lung" = "#47A787",
                                "bone marrow" = "#CF51AB",  
                                "adipose" = "#736EB2",     
                                "brain" = "#518FC7")) +
  scale_y_continuous(limits = c(0.7, 1.4),
                     labels = label_number(accuracy = 0.1)) + 
  labs(title = "",        
       x = "Protein",          
       y = "HR (95%CI)") +       
  theme_classic() +                     
  theme(legend.title = element_blank(),  
        legend.position = c(0.2,0.75),
        legend.key.size = unit(0.5, "cm"),
        legend.text = element_text(size = 12, color = 'black', ),
        legend.background = element_rect(color = "grey", size = 0.4, linetype = "dashed"), 
        axis.text.x = element_text(angle = 60, color = 'black', size = 14, hjust = 1, vjust = 1),
        axis.text.y = element_text(size = 14, color = 'black'),
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 16, color = 'black', face= "bold"))
p
ggsave("Proteomics_dementia_Forestplot.pdf", 
       plot = p, 
       width = 4.2, 
       height = 3, 
       units = "in",   
       dpi = 300,
       device = "pdf"
)

######BAG-related proteins and mortality risk: same as the dementia risk

#=============================================================================
#4. Genome-wide analysis of BAGs
#=============================================================================
a1 <- fread("ukb_brain_age_gap.csv.gz")
df1 <- a1[a1$pval <= 0.05,]
df2 <- df1[, -c(4:7,9,10)]
names(df2) <- c("SNP","CHR","BP","P")

pdf("Brain_age_gap_Manhattan.pdf", width = 9, height = 4)
manhattan(df2,
          ylim= c(0, 12),
          cex = 0.5, 
          cex.axis= 0.8,
          col = c("lightblue3","gray"), 
          suggestiveline = F, genomewideline = F, 
          chrlabs = c(paste0("chr",c(1:22)), "P", "Q"),
          yaxt = "n"           
)
axis(2, at = seq(0, 12, by = 2), las = 1, cex.axis = 0.8)
abline(h = -log10(5e-8), lty = 2, col = "red")  
dev.off()

#=============================================================================
#5. Association of modifiable factors with BAGs
#=============================================================================

######The top ten modifiable factors with BAGs 
data <- read.csv("Data_Brain_age_Factor_group_total.csv")
factors <- c("SBP", "DBP", "WHR", "AM", "AFFM", "LFFM", "LFP", "BFFM", "Beer", "Walke")
column_indices <- c(21, 22, 23, 24, 25, 26, 27, 28, 29, 30)
df_list <- list()
for (i in seq_along(factors)) {
  df_temp <- data.frame(data[, c(4, 5, column_indices[i])])
  df_temp$Factor <- factors[i]
  colnames(df_temp) <- c("Gap", "Gap_res", "Group", "Factor")
  df_list[[i]] <- df_temp  
}
df_combined <- do.call(rbind, df_list)
df_all <- na.omit(df_combined)

colours <- c("#5F97C6", "#ED746A")
df_all$Group <- as.factor(df_all$Group)
df_all$Factor <- factor(df_all$Factor, levels = c("SBP", "DBP", "WHR", "AM", "AFFM", "LFFM", "LFP", "BFFM", "Beer", "Walke"))
unique(df_all$Factor)

p <- ggplot(df_all,aes(x = Factor,y = Gap_res,fill = Group)) +
  introdataviz::geom_split_violin(alpha = .5, trim = F,color = NA, width = 0.6) +
  geom_boxplot(aes(fill = Group), width = .2, alpha = .6, show.legend = FALSE) +
  scale_x_discrete(name = "Factor", labels = c("SBP", "DBP", "WHR", "AM", "AFFM", "LFFM", "LFP", "BFFM", "Beer", "Walke"))+
  scale_y_continuous(name = "Brain Age Gap (years)",                     
                     breaks = seq(-10, 10, 5),                      
                     limits = c(-10, 10)) +
  scale_fill_manual(values = colours, name = "Group") +
  theme_bw(base_size = 16) +
  theme(axis.text.x = element_text(angle = 0, color = 'black', hjust = 0.5, size = 14),
        axis.text.y = element_text(size = 13, color = 'black'),
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 14, color = 'black', face = "bold"),
        legend.position = '') +
  # 添加显著性标记
  stat_compare_means(aes(group=Group),
                     symnum.args=list(cutpoints = c(0, 0.001, 0.01, 0.05, 1),
                                      symbols = c("***", "**", "*", "")),label = "p.signif", 
                     method = "t.test",
                     label.y = 8.6,size = 9, color = '#B12222')
p
ggsave("All_Brain_age_prevention_Violin_box.pdf", 
       plot = p, 
       width = 8.5,  
       height = 3, 
       units = "in",   
       dpi = 300,
       device = "pdf"
)

######BAGs in four risk groups 
df <- read.csv("Data_Brain_age_Factor_group_total.csv")
df_all <- dplyr::filter(df, !is.na(Risk_group_T2))
df_all$Risk_group_T2 <- factor(df_all$Risk_group_T2)
df_summary <- df_all %>% 
  group_by(Risk_group_T2) %>% 
  summarise(mean = mean(Brain_age_gap_resid, na.rm = TRUE), 
            se = sd(Brain_age_gap_resid, na.rm = TRUE) / sqrt(n()))

cols=c("#A6CEE3", "#4393C3", "#F5A582", "#B2172A")
p<-ggplot(df_summary, aes(x = Risk_group_T2, y = mean, fill = Risk_group_T2)) + 
  geom_bar(stat = "identity", position = position_dodge(), width = 0.5) + 
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se),  
                position = position_dodge(0.7), width = 0.2) +
  scale_fill_manual(values = cols)+
  scale_y_continuous(limits = c(-0.4, 0.6),
                     labels = label_number(accuracy = 0.1)) + 
  labs(x = "Risk Factor Group", y = "Brain Age Gap (years)") + 
  theme_classic() +
  theme(legend.background = element_blank(),
        legend.position = 'none',
        legend.text = element_blank(),  
        legend.title = element_blank(),  
        legend.key.size = unit(0.5, "cm"),  
        legend.spacing.y = unit(0.5, "cm"), 
        axis.text.x = element_text(angle = 0, color = 'black', hjust = 0.5, size = 18),
        axis.text.y = element_text(size = 18, color = 'black'),
        axis.title.x = element_text(size = 20, color = 'black', face= "bold"),
        axis.title.y = element_text(size = 20, color = 'black', face= "bold"))
p  
ggsave("All_Brain_age_multi_factors_Barplot.pdf", 
       plot = p, 
       width = 3, 
       height = 3, 
       units = "in",   
       dpi = 300,
       device = "pdf"
) 

######Associations of four risk groups with BAGs  
df <- read.csv("Regression_Brain_age_risk_groups_total.csv")
df_all <- subset(df, Group == "Total")
df_all$Varnames <- factor(df_all$Varnames)

p <- ggplot(df_all,                  
            aes(x = Varnames,         
                y = Coefficient,      
                color = Varnames))+     
  geom_point(size = 4) +              
  geom_errorbar(aes(ymin = Lower_CI,    
                    ymax = Upper_CI),    
                width = 0.2) +        
  geom_hline(yintercept = 0,         
             linetype = "dashed",    
             color = "black") +     
  scale_color_manual(values = c("1" = "#4393C3", 
                                "2" = "#F5A582",    
                                "3" = "#B2172A")) +   
  scale_y_continuous(limits = c(-0.1, 1.0),
                     breaks = seq(0, 1.0, 0.2),
                     labels = label_number(accuracy = 0.1)) + 
  labs(title = "",        
       x = "Risk Factors Group",        
       y = "Beta (95CI%)") +      
  theme_classic() +                        
  theme(legend.title = element_blank(), 
        legend.position = 'none',
        axis.text.x = element_text(angle = 0, color = 'black', hjust = 0.5, size = 18),
        axis.text.y = element_text(size = 18, color = 'black'),
        axis.title.x = element_text(size = 20, color = 'black', face= "bold"),
        axis.title.y = element_text(size = 20, color = 'black', face= "bold"))
p
ggsave("All_Brain_age_risk_groups_Forestplot.pdf", 
       plot = p,
       width = 3, 
       height = 3, 
       units = "in", 
       dpi = 300)    
#=============================================================================
#6.Trajectories of modifiable factors with BAG change
#=============================================================================

######SBP trajectory groups with BAGs
df<-read.csv("Regression_Brain_age_SBP_traj_total.csv")
df_SBP <- subset(df, SBP == "Class4" & Model == "model2")
df_SBP$Levels <- factor(df_SBP$Levels)

p <- ggplot(df_SBP,                 
            aes(x = Levels,        
                y = Coefficient,     
                color = Levels))+      
  geom_point(size = 4) +              
  geom_errorbar(aes(ymin = Lower_CI,     
                    ymax = Upper_CI), 
                width = 0.2) +       
  geom_hline(yintercept = 0,          
             linetype = "dashed",    
             color = "black") +      
  scale_color_manual(values = c("2" = "#99C4DD",  
                                "3" = "#DE9591",     
                                "4" = "#C36363")) + 
  scale_y_continuous(limits = c(-0.1, 2.0),
                     labels = label_number(accuracy = 0.1)) + 
  labs(title = "",         
       x = "SBP trajectory group",        
       y = "Beta (95% CI)") +      
  theme_classic() +                       
  theme(legend.title = element_blank(),  
        legend.position = 'none',
        axis.text.x = element_text(angle = 0, color = 'black', hjust = 0.5, size = 18),
        axis.text.y = element_text(size = 18, color = 'black'),
        axis.title.x = element_text(size = 20, color = 'black', face= "bold"),
        axis.title.y = element_text(size = 20, color = 'black', face= "bold"))
p
ggsave("All_Brain_age_SBP_traj_Forestplot.pdf", 
       plot = p, 
       width = 3.5, 
       height = 3, 
       units = "in", 
       dpi = 300)    

######Longitudinal changes in BAG change across two SBP trajectory groups
df <- read.csv("Brain_age_change_SBP_traj.csv")
df$Class2 <- factor(df$Class2, levels = c("1", "2"))
unique(df$Class2)

p <- ggplot(df, aes(Time, Brain_age_change, group = Class2, colour = Class2, shape = Class2), linewidth = 2) +
  scale_color_manual(values = c("#00bfc4","#FF9896")) + 
  scale_shape_manual(values = c(15, 15, 17, 17)) +
  geom_smooth(aes(fill = Class2, color = Class2), 
              size = 0.8, alpha = 0.5, method = "lm") + 
  scale_fill_manual(values = c("#7FDFE1","#FFCBCA")) +
  scale_x_continuous(breaks = c(0,1,2,3,4,5,6,7), 
                     labels = c("0", "1", "2", "3", "4", "5", "6", "7"), 
                     name = "Time (years)\n") +
  scale_y_continuous(labels = label_number(accuracy = 0.1),
                     name = "BAG Change (years)\n") + 
  theme_classic() +
  theme(panel.background = element_blank(), 
        panel.grid = element_blank(), 
        axis.text = element_text(size = 18, colour = "black"),
        axis.title.x = element_text(size = 20, color = 'black', face= "bold", 
                                    margin = margin(t = 1.5)),
        axis.title.y = element_text(size = 20, color = 'black', face= "bold",
                                    margin = margin(r = -16)),
        legend.position = c(0.2, 0.8),
        legend.key.size = unit(0.6, "cm"), 
        legend.spacing.y = unit(0.5, "cm"),  
        legend.text = element_text(size = 16, color = 'black'), 
        legend.title = element_text(size = 16, color = 'black'),
  ) 
p
ggsave("Brain_age_change_SBP_traj_CurvePlot.pdf", 
       plot = p, 
       width = 4.5,
       height = 3, 
       units = "in", 
       dpi = 300)    

###### BAG change rate in two SBP trajectory groups
data<-read.csv("Brain_age_change_SBP_traj.csv")
df$Class2 <- factor(df$Class2)
unique(df$Class2)

p <- ggplot(df, aes(factor(Class2), Brain_age_change_rate, fill = Class2)) +  
  geom_boxplot(alpha = 0.5, width = 0.5, 
               size = 0.6,        
               linetype = "solid", 
               color = "black",     
               outlier.shape = NA) +  
  theme_classic() +  
  scale_fill_manual(values = c("#00bfc4","#FF9896")) +  
  xlab("SBP Trajectory Group") +  
  ylab("BAG Change Rate") +  
  scale_y_continuous(limits = c(-3,4),
                     labels = label_number(accuracy = 0.1)) +  
  stat_compare_means(method = "t.test",  
                     comparisons = list(c("1", "2")), 
                     label = "p.signif",  
                     label.x = c(1.5),
                     label.y = c(2.5),
  ) +  
  theme(
    legend.background = element_blank(),
    legend.position = "",
    axis.text.x = element_text(angle = 0, color = 'black', hjust = 0.5, size = 18),
    axis.text.y = element_text(size = 18, color = 'black'),
    axis.title.x = element_text(size = 20, color = 'black', face= "bold"),
    axis.title.y = element_text(size = 20, color = 'black', face= "bold")
  ) 
p
ggsave("Brain_age_change_Boxplot.tiff", 
       plot = p, 
       width = 3.5, 
       height = 3, 
       units = "in", 
       dpi = 300)
