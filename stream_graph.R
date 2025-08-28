library(ggplot2)
library(ggalluvial)
library(dplyr)
library(tidyr)
library(RColorBrewer)
setwd("G:\\文章撰写\\文章3_食性驱动藏野驴高海拔适应机制（撰写中）\\R语言绘图\\食性流图绘制")
####top20
data <- read.csv("Family_R.csv", header = TRUE)
head(data)
str(data)
data_long <- data %>%
  pivot_longer(cols =- "Season", 
               names_to = "Family", 
               values_to = "Abundance")

data_long$Season <- factor(data_long$Season, 
                           levels = c("Spring", "Summer", "Autumn", "Winter"))
data_agg <- data_long %>%
  group_by(Season, Family) %>%
  summarise(Abundance = mean(Abundance), .groups = "drop")
custom_colors <- c(
  "Polygonaceae" = "#8DD3C7",    # 红色
  "Rosaceae" = "#FFFFB3",        # 青绿色
  "Gramineae" = "#BEBADA",       # 蓝色
  "Compositae" = "#FB8072",      # 橙色
  "Cyperaceae" = "#98FB98",      # 紫色
  "Umbelliferae" = "#FDB462",    # 红色
  "Ranunculaceae" = "#B3DE69",   # 蓝色
  "Leguminosae" = "#FCCDE5",     # 绿色
  "Scrophulariaceae" = "#3498DB",# 橙色
  "Gentianaceae" = "#CCEBC5",    # 紫色
  "Salicaceae" = "#FFED6F",      # 深绿色
  "Elaeagnaceae" = "#D35400",    # 棕色
  "Apiaceae" = "#FF9899",        # 绿色
  "Amaryllidaceae" = "#A6D854",  # 蓝色
  "Iridaceae" = "#D4A6C8",       # 红色
  "Asteraceae" = "#FFD700",      # 黄色
  "Boraginaceae" = "#9B59B6",    # 紫色
  "Brassicaceae" = "#34495E",    # 深灰色
  "Caryophyllaceae" = "#1ABC9C", # 青绿色
  "Tamaricaceae" = "#87CEEB",    # 橙色
  "Primulaceae" = "#80B1D3",     # 灰色
  "Fabaceae" = "#40E0D0",        # 棕色
  "Orobanchaceae" = "#7B68EE",   # 紫色
  "Plantaginaceae" = "#27AE60",  # 绿色
  "Poaceae" = "#FD2072",         # 蓝色
  "Papaveraceae" = "#DA70D6",    # 红色
  "Crassulaceae" = "#1E90FF",    # 橙色
  "Others" = "#BDC3C7"           # 浅灰色
)

p<-ggplot(data_agg, 
       aes(x = Season, 
           y = Abundance, 
           stratum = Family, 
           alluvium = Family,
           fill = Family),order(Cyperaceae,Poaceae,

)) +
  geom_flow(alpha = 0.7,color=NA) +
  geom_alluvium(aes(fill=Family,colour=Family), alpha = 0.5, size=1,color=NA) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, 0.05))
                     ) +
  scale_x_discrete(expand = expansion(mult = 0.05)) + 
  scale_fill_manual(values = custom_colors) +
  labs(title = "Seasonal Variation in Plant Family Abundance",
       x = "Season",
       y = "Relative Abundance",
       fill = "Family") +
  theme(panel.background=element_blank(),
        panel.grid=element_blank(),
        axis.line.x=element_line(size=1, colour="black"),
        axis.line.y=element_line(size=1, colour="black"),
        axis.ticks=element_line(color="black"),
        axis.text=element_text(color="black", size=18),
        legend.position="right",
        legend.key = element_rect(fill = NA, color = NA),
        legend.key.height = unit(12, "pt"),
        legend.key.width = unit(12, "pt"),
        legend.background = element_blank(),
        legend.text= element_text(size=14),
        text=element_text(family="sans", size=19))

p
  
####top10
data <- read.csv("Family_R_top10.csv", header = TRUE)
head(data)
str(data)
data_long <- data %>%
  pivot_longer(cols =- "Season", 
               names_to = "Family", 
               values_to = "Abundance")

data_long$Season <- factor(data_long$Season, 
                           levels = c("Spring", "Summer", "Autumn", "Winter"))
data_agg <- data_long %>%
  group_by(Season, Family) %>%
  summarise(Abundance = mean(Abundance), .groups = "drop")
custom_colors <- c(
  "Polygonaceae" = "#8DD3C7",    # 红色
  "Rosaceae" = "#FFFFB3",        # 青绿色
  "Gramineae" = "#BEBADA",       # 蓝色
  "Compositae" = "#FB8072",      # 橙色
  "Cyperaceae" = "#98FB98",      # 紫色
  "Umbelliferae" = "#FDB462",    # 红色
  "Ranunculaceae" = "#B3DE69",   # 蓝色
  "Leguminosae" = "#FCCDE5",     # 绿色
  "Scrophulariaceae" = "#3498DB",# 橙色
  "Gentianaceae" = "#CCEBC5",    # 紫色
  "Salicaceae" = "#FFED6F",      # 深绿色
  "Elaeagnaceae" = "#D35400",    # 棕色
  "Apiaceae" = "#FF9899",        # 绿色
  "Amaryllidaceae" = "#A6D854",  # 蓝色
  "Iridaceae" = "#D4A6C8",       # 红色
  "Asteraceae" = "#FFD700",      # 黄色
  "Boraginaceae" = "#9B59B6",    # 紫色
  "Brassicaceae" = "#34495E",    # 深灰色
  "Caryophyllaceae" = "#1ABC9C", # 青绿色
  "Tamaricaceae" = "#87CEEB",    # 橙色
  "Primulaceae" = "#80B1D3",     # 灰色
  "Fabaceae" = "#40E0D0",        # 棕色
  "Orobanchaceae" = "#7B68EE",   # 紫色
  "Plantaginaceae" = "#27AE60",  # 绿色
  "Poaceae" = "#FD2072",         # 蓝色
  "Papaveraceae" = "#DA70D6",    # 红色
  "Crassulaceae" = "#1E90FF",    # 橙色
  "Others" = "#BDC3C7"           # 浅灰色
)

p<-ggplot(data_agg, 
          aes(x = Season, 
              y = Abundance, 
              stratum = Family, 
              alluvium = Family,
              fill = Family),order(Cyperaceae,Poaceae,Fabaceae,Asteraceae,Polygonaceae,Ranunculaceae,Rosaceae,Plantaginaceae,Amaryllidaceae,
                                   Tamaricaceae,Others)) +
  geom_flow(alpha = 0.7,color=NA) +
  geom_alluvium(aes(fill=Family,colour=Family), alpha = 0.5, size=1,color=NA) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = 0.1))+
  scale_x_discrete(expand = expansion(mult = 0.1)) + 
  scale_fill_manual(values = custom_colors) +
  labs(title = "Seasonal Variation in Plant Family Abundance",
       x = "Season",
       y = "Relative Abundance",
       fill = "Family") +
  theme(panel.background=element_blank(),
        panel.grid=element_blank(),
        axis.line.x=element_line(size=1, colour="black"),
        axis.line.y=element_line(size=1, colour="black"),
        axis.ticks=element_line(color="black"),
        axis.text=element_text(color="black", size=18),
        legend.position="right",
        legend.key = element_rect(fill = NA, color = NA),
        legend.key.height = unit(12, "pt"),
        legend.key.width = unit(12, "pt"),
        legend.background = element_blank(),
        legend.text= element_text(size=14),
        text=element_text(family="sans", size=19))


p

















