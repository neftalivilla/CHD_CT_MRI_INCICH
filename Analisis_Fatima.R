## Adult Congenital Heart Disease Complexity Restratification by Computed Tomography and/or Cardiac Magnetic Resonance
## Data Visualization: Neftali Eduardo Antonio-Villa (neftalivilla@comunidad.unam.mx; eduardo.villa@cardiologia.org.mx) 
## Latest version of Analysis 23-October-2025
## Any question regarding analysis, please contact Neftali Eduardo Antonio-Villa 

#####Library#####

library(dplyr)
library(DeltaMAN)
library(scales)
library(ggalluvial)

#####Analysis: Kappa Coefficient#####

# Create a 3x3 matrix
m = matrix(c(179, 2, 0, 
             9, 521, 0, 
             0, 1, 177), ncol = 3)


# Compute the Kapa coefficient for ordinal data, using linear formula
Kappa(m, r = 1)

#####Analysis: Alluvial Plot#####

base<-haven::read_sav("/Volumes/Extreme SSD/Onedrive - Marzo 2025/PROYECTOS/INCICh/Proyecto Fatima Egas/Version 1/Fatima Egas/Basedatos30oct.sav")
base<-dplyr::mutate(base, ID = row_number())

base1<-base%>%dplyr::select(ID,ECOfin)
names(base1)<-c("id","clasificacion");base1$TEMP<-1

base2<-base%>%dplyr::select(ID,TCeRM)
names(base2)<-c("id","clasificacion");base2$TEMP<-2

base.tab.2<-rbind(base1,base2)
base.tab.2$TEMP<-factor(base.tab.2$TEMP,labels = c("Echocardiography","CT/CMR"))
base.tab.2$clasificacion<-factor(base.tab.2$clasificacion,labels = c("Mild","Moderate","Severe"))

Figure1<-base.tab.2%>%
  ggplot(aes(x = TEMP, 
             stratum = clasificacion, 
             alluvium = id, 
             fill = clasificacion)) +
  scale_x_discrete(expand = c(.15, .15)) +
  geom_flow() +
  geom_stratum(alpha = .75) +
  geom_text(stat = "stratum",
            aes(label = percent(after_stat(prop), accuracy = .1)))+
  labs(title = "CHD Complexity - ESC Classification",
       subtitle = "n=889",
       fill="")+
  theme_classic()+
  scale_fill_manual(values = c("#3b7d22","#116081","#e87130"))+
  ylab("")+
  xlab("")+
  theme(axis.line=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.position="bottom",
        panel.background=element_blank(),
        panel.border=element_blank(),
        panel.grid.major=element_blank(),
        panel.grid.minor=element_blank(),
        plot.background=element_blank())+
  annotate("text", x = 1.5, y =1000, label = "Kappa = 0.979 (IC 95%: 0.967-0.990)")

ggsave(Figure1,
       filename = "Figure1.png", 
       bg = "white",
       width = 15, 
       height = 15,
       units=c("cm"),
       dpi = 450,
       limitsize = FALSE)

