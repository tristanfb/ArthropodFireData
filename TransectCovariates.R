
transect = read.csv("C:/Users/trist/Documents/TransectCovariates.csv")
transect$ForestEdge <- transect$ForestEdge*111000
transect$WaterDist <- transect$WaterDist*111000

transect <- transect %>% filter(BurnTreat != "C")
#shade background with zones
#or just color with zones?
#circle or star the control/interiors?

library("factoextra")
library(ggplot2)
library(tidyverse)
library(multcompView)

transect$BurnTreat2 <- transect$BurnTreat
transect$BurnTreat2[transect$Transect=="T1B"] <- "MB"
transect$BurnTreat2[transect$Transect=="T2"] <- "OB"
transect$BurnTreat2[transect$Transect=="T3B"] <- "OB"

transect$Transect <- factor(transect$Transect,
                            levels = c('T3','T2','T1','T1B','T1U','T1C','T2B','T2U','T2C','T3B','T3U'),ordered = TRUE)


#Elevation Boxplot
anova <- aov(Elevation ~ Transect, data = transect)
tukey <- TukeyHSD(anova)
cld <- multcompLetters4(anova, tukey)

Tk <- group_by(transect, Transect) %>%
  summarise(mean=mean(Elevation), quant = quantile(Elevation, probs = 0.75)) %>%
  arrange(desc(mean))

cld <- as.data.frame.list(cld$Transect)
Tk$cld <- cld$Letters

boxplot_elev <- ggplot(transect, aes(Transect, Elevation)) + 
  geom_boxplot(aes(color=BurnTreat2)) +
  labs(x="Transect", y="Elevation (m)") +
  theme_bw() + 
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  geom_text(data = Tk, aes(x = Transect, y = quant, label = cld), size = 3, vjust=-1, hjust =-1)

#ForestEdge Boxplot
anova <- aov(ForestEdge ~ Transect, data = transect)
tukey <- TukeyHSD(anova)
cld <- multcompLetters4(anova, tukey)

Tk <- group_by(transect, Transect) %>%
  summarise(mean=mean(ForestEdge), quant = quantile(ForestEdge, probs = 0.75)) %>%
  arrange(desc(mean))

cld <- as.data.frame.list(cld$Transect)
Tk$cld <- cld$Letters

boxplot_edge <- ggplot(transect, aes(Transect, ForestEdge)) + 
  geom_boxplot() + 
  geom_boxplot(aes(color=BurnTreat2)) +
  labs( y="Distance to Forest Edge (m)") +
  theme_bw() + 
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  geom_text(data = Tk, aes(x = Transect, y = quant, label = cld), size = 3, vjust=-1, hjust =-1)

#WaterDist Boxplot
anova <- aov(WaterDist ~ Transect, data = transect)
tukey <- TukeyHSD(anova)
cld <- multcompLetters4(anova, tukey)

Tk <- group_by(transect, Transect) %>%
  summarise(mean=mean(WaterDist), quant = quantile(WaterDist, probs = 0.75)) %>%
  arrange(desc(mean))

cld <- as.data.frame.list(cld$Transect)
Tk$cld <- cld$Letters

boxplot_water <- ggplot(transect, aes(Transect, WaterDist)) + 
  geom_boxplot()  + 
  geom_boxplot(aes(color=BurnTreat2))+
  labs(x="Transect", y="Distance to Water (m)") +
  theme_bw() + 
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  geom_text(data = Tk, aes(x = Transect, y = quant, label = cld), size = 3, vjust=-1, hjust =-1)


ggarrange(boxplot_elev, boxplot_edge, boxplot_water, ncol = 1, nrow = 3,  common.legend = TRUE)
# Use a common legend for multiple plots
ggarrange(bxp, dp,  common.legend = TRUE)

#ManualSlope Boxplot
transect_slope <- na.omit(transect)
anova <- aov(ManualSlope ~ Transect, data = transect_slope)
tukey <- TukeyHSD(anova)
cld <- multcompLetters4(anova, tukey)

Tk <- group_by(transect_slope, Transect) %>%
  summarise(mean=mean(ManualSlope), quant = quantile(ManualSlope, probs = 0.75)) %>%
  arrange(desc(mean))

cld <- as.data.frame.list(cld$Transect)
Tk$cld <- cld$Letters

boxplot_slope <- ggplot(transect_slope, aes(Transect, ManualSlope)) + 
  geom_boxplot() +
  labs(x="Transect", y="Slope") +
  theme_bw() + 
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  geom_text(data = Tk, aes(x = Transect, y = quant, label = cld), size = 3, vjust=-1, hjust =-1)

###################33
transect$Transect <- factor(transect$Transect,
                            levels = c('T3','T2','T1','T1B','T1U','T1C','T2B','T2U','T2C','T3B','T3U'),ordered = TRUE)

ggplot(data=transect, aes(x=Transect, y=Elevation, color=Transect)) +geom_boxplot()+ theme_classic()

ggplot(data=transect, aes(x=Transect, y=ForestEdge, color=Transect)) +geom_boxplot()+ theme_classic()

ggplot(data=transect, aes(x=Transect, y=WaterDist, color=Transect)) +geom_boxplot()+ theme_classic()

ggplot(data=transect, aes(x=Transect, y=ManualSlope, color=Transect)) +geom_boxplot()+ theme_classic()


##################################################
#PCA Including slope
transect1 <- transect %>% dplyr::select (OBJECTID,Transect, Elevation, ForestEdge, WaterDist, ManualSlope) 
transect1 <- na.omit(transect1)

transect2 <- transect1 %>% dplyr::select(!Transect)
transect3 <- transect2[,-1]
rownames(transect3) <- transect2[,1]


pca1 <- prcomp(transect3, scale = TRUE)
#scree plot
fviz_eig(pca1)

#biplot
fviz_pca_ind(pca1)

groups <- as.factor(transect1$Transect)
fviz_pca_ind(pca1,
             col.ind = groups, # color by groups
             addEllipses = TRUE, # Concentration ellipses
             label = "none",
             ellipse.type = "confidence",
             legend.title = "Groups",
             repel = TRUE
)



################################################
  ###NO SLOPE
  
  #Including slope
transect$BurnTreat[transect$BurnTreat == "OB/MB"]<-"MB"
transect$BurnTreat[transect$BurnTreat == "MB/OB"]<-"OB"
transect_noS1 <- transect %>% dplyr::select (OBJECTID, Elevation, ForestEdge, WaterDist, BurnTreat) 
transect_noS1 <- na.omit(transect_noS1)

transect_noS2 <- transect_noS1 %>% dplyr::select(!BurnTreat)
transect_noS3 <- transect_noS2[,-1]
rownames(transect_noS3) <- transect_noS2[,1]


pca1 <- prcomp(transect_noS3, scale = TRUE)
#scree plot
fviz_eig(pca1)

#biplot
fviz_pca_ind(pca1)

groups <- as.factor(transect_noS1$BurnTreat)
fviz_pca_ind(pca1,
             col.ind = groups, # color by groups
             addEllipses = TRUE, # Concentration ellipses
             label = "none",
             ellipse.type = "confidence",
             legend.title = "Groups",
             repel = TRUE
)
