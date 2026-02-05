setwd("C:/Users/FisherKe/OneDrive - State of Connecticut/Publications/Pest Landscape Connectivity")

library(ggplot2)
library(emmeans)
library(lattice)
library(Rmisc)
library(grid)
library(dplyr)
library(lubridate)
library(circular)
library(multcomp)
library(gridExtra)
library(multcompView)

pest<-read.csv("AverageFletcherValues2.csv",header=TRUE)

names(pest)


ggplot(pest, aes(x = reorder(County,perag), y = perag)) +
  geom_bar(stat = "identity", position = position_dodge(), alpha = 0.75,color="black")  +
  #ggplot(gse, aes(x=reorder (Leaf,order), y=Force, width=.8))+
  # geom_bar(stat="identity", color="black",fill="grey",
  #         position=position_dodge())+
  xlab("County") +
  ylab("Percentage of Landcover in Agriculture Production")+
  theme_bw()+
  scale_fill_grey()+
  #scale_fill_brewer(palette="PuBuGn")+
  scale_y_continuous(expand=c(0,0), limits=c(0,101))+
  theme(axis.text.x=element_text(angle=90,hjust=1))+
  #geom_errorbar(aes(ymin=BiomassConsumed2-se2, ymax=BiomassConsumed2+se2), width=.2, 
   #             position=position_dodge(.8))+
  #geom_text(aes(label=sig, y=(BiomassConsumed2+se2+2)),colour="black",vjust=0.3, size=6, position=position_dodge(.8),fontface="plain")+
  #geom_text(aes(label=sigexit, y=(count+2)),colour="deepskyblue3",vjust=-1.5, size=5, position=position_dodge(.8),fontface="italic")+
  #geom_text(aes(label=sigenter, y=(count+2)),colour="darkslategray",vjust=-1.5, size=5, position=position_dodge(.8),fontface="plain")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black"))+
  theme(axis.text.x = element_text(size=12))+
  theme(axis.text.x=element_text(colour="black"))+
  theme(axis.text.y = element_text(size=12))+
  theme(axis.text.y=element_text(colour="black"))+
  #scale_y_discrete(labels=label_wrap_gen(width=10))+
  theme(plot.title=element_text(size=18))+
  theme(axis.title = element_text(size = 14))+
  #theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))+
  #ggtitle("Comparing Top Leaves Only")+
  #theme(aspect.ratio = 4.5/10)
  #theme(legend.position = "bottom")+
  guides(fill=guide_legend(title="Leaf Location"))+
  theme(legend.text = element_text(size = 14))+
  theme(legend.title = element_text(size = 14))+
  theme(legend.box.background=element_rect(colour = "black"),
        legend.background = element_blank())+
  #geom_vline(xintercept=1.5,linetype="dotdash")+
  #annotate("text", x = 1, y = 10, label = "p = < 0.0001")+
  #annotate("text", x = 2, y = 24, label = "p < 0.0001")
  theme(legend.position="bottom")



ag<-read.csv("percentag.csv",header=TRUE)
names(ag)
ag$Description <- factor(ag$Description, levels = c("Urban/Developed","Agriculture", "Grassland", "Forest","Open Water","Wetland","Barren","Shrubland"))


ggplot(ag,aes(fill=Description, y=PercRaster,x=County))+
  geom_bar(position="Stack",stat="identity")+
  scale_fill_manual(values = c("Brown3","khaki1","orange2","green4","lightskyblue2","steelblue3","grey39","wheat3"))+
  scale_y_continuous(expand=c(0,0), limits=c(0,101))+
  xlab("County") +
  ylab("\n\nLand Cover (%)")+
  theme_bw()+
  theme(axis.text.x=element_text(angle=45,hjust=1))+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black"))+
  theme(axis.text.x = element_text(size=14))+
  theme(axis.text.x=element_text(colour="black"))+
  theme(axis.text.y = element_text(size=14))+
  theme(axis.text.y=element_text(colour="black"))+
  #scale_y_discrete(labels=label_wrap_gen(width=10))+
  #theme(plot.title=element_text(size=18))+
  theme(axis.title = element_text(size = 20))+
  theme(legend.position = "none")
  
  guides(fill=guide_legend(title="Land Cover"))+
  theme(legend.text = element_text(size = 14))+
  theme(legend.title = element_text(size = 18))
  theme(legend.box.background=element_rect(colour = "black"),
        legend.background = element_blank())
  
  
  
  ggtitle("b.")+
  theme(plot.title = element_text(size = 35, face = "bold"))+
  annotate("text",
           x = 4, y = 155,
           label = paste0("R^2 ==", "0.71"),
           parse = TRUE,
           hjust = 0,
           size=6)





trap<-read.csv("truetrapcounties.csv",header=TRUE)
names(trap)



g<-glm(Value~CountyTrue,data=trap,family = gaussian(link = "identity"))
summary(g)
emm<-emmeans(g,c("CountyTrue"),type="response")
joint_tests(emm)
pairs(emm)
emm
cld(emm)





gse<-summarySE(trap, measurevar="Value", groupvars=c("CountyTrue"))
gse
gse$sig<-c("bc","c","c","a","bc","bc","c","abc","ab")





ggplot(gse, aes(x = reorder(CountyTrue,-Value), y = Value)) +
  geom_bar(stat = "identity", position = position_dodge(), alpha = 0.75,color="black")  +
  #ggplot(gse, aes(x=reorder (Leaf,order), y=Force, width=.8))+
  # geom_bar(stat="identity", color="black",fill="grey",
  #         position=position_dodge())+
  xlab("County") +
  ylab("Average Trap Capture")+
  theme_bw()+
  scale_fill_grey()+
  #scale_fill_brewer(palette="PuBuGn")+
  scale_y_continuous(expand=c(0,0), limits=c(0,7.1))+
  geom_errorbar(aes(ymin=Value-se, ymax=Value+se), width=.2, 
                position=position_dodge(.8))+
  theme(axis.text.x=element_text(angle=90,hjust=1))+
  #geom_errorbar(aes(ymin=BiomassConsumed2-se2, ymax=BiomassConsumed2+se2), width=.2, 
  #             position=position_dodge(.8))+
  geom_text(aes(label=sig, y=(Value+se+1)),colour="black",vjust=0.3, size=6, position=position_dodge(.8),fontface="plain")+
  #geom_text(aes(label=sigexit, y=(count+2)),colour="deepskyblue3",vjust=-1.5, size=5, position=position_dodge(.8),fontface="italic")+
  #geom_text(aes(label=sigenter, y=(count+2)),colour="darkslategray",vjust=-1.5, size=5, position=position_dodge(.8),fontface="plain")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black"))+
  theme(axis.text.x = element_text(size=12))+
  theme(axis.text.x=element_text(colour="black"))+
  theme(axis.text.y = element_text(size=12))+
  theme(axis.text.y=element_text(colour="black"))+
  #scale_y_discrete(labels=label_wrap_gen(width=10))+
  theme(plot.title=element_text(size=18))+
  theme(axis.title = element_text(size = 14))+
  #theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))+
  #ggtitle("Comparing Top Leaves Only")+
  #theme(aspect.ratio = 4.5/10)
  #theme(legend.position = "bottom")+
  guides(fill=guide_legend(title="Leaf Location"))+
  theme(legend.text = element_text(size = 14))+
  theme(legend.title = element_text(size = 14))+
  theme(legend.box.background=element_rect(colour = "black"),
        legend.background = element_blank())+
  #geom_vline(xintercept=1.5,linetype="dotdash")+
  #annotate("text", x = 1, y = 10, label = "p = < 0.0001")+
  #annotate("text", x = 2, y = 24, label = "p < 0.0001")
  theme(legend.position="bottom")


cor(pest$MeanBCWmap,pest$propag)

a<-ggplot(pest,aes(x=MeanBCWmap,y=propag))+
  geom_point()+
  geom_smooth(method="lm")+
  xlab("Average Trap Capture") +
  ylab("Proportion of Agriculture Landcover")+
  theme_bw()+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black"))+
  theme(axis.text.x = element_text(size=18))+
  theme(axis.text.x=element_text(colour="black"))+
  theme(axis.text.y = element_text(size=18))+
  theme(axis.text.y=element_text(colour="black"))+
  #scale_y_discrete(labels=label_wrap_gen(width=10))+
  #theme(plot.title=element_text(size=28))+
  theme(axis.title = element_text(size = 24))+
  ggtitle("a.")+
  theme(plot.title = element_text(size = 35, face = "bold"))+
  annotate("text",
           x = 4, y = 0.65,
           label = paste0("R^2 ==", "0.53"),
           parse = TRUE,
           hjust = 0,
           size=6)
a

names(pest)




cor(pest$MeanBCWmap,pest$EC)

b<-ggplot(pest,aes(x=MeanBCWmap,y=EC10))+
  geom_point()+
  geom_smooth(method="lm")+
  xlab("Average Trap Capture") +
  ylab("Equivalent Connectivity")+
  theme_bw()+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black"))+
  theme(axis.text.x = element_text(size=18))+
  theme(axis.text.x=element_text(colour="black"))+
  theme(axis.text.y = element_text(size=18))+
  theme(axis.text.y=element_text(colour="black"))+
  #scale_y_discrete(labels=label_wrap_gen(width=10))+
  #theme(plot.title=element_text(size=18))+
  theme(axis.title = element_text(size = 24))+
  ggtitle("b.")+
  theme(plot.title = element_text(size = 35, face = "bold"))+
  annotate("text",
           x = 4, y = 155,
           label = paste0("R^2 ==", "0.71"),
           parse = TRUE,
           hjust = 0,
           size=6)
b


library(cowplot)
plot_grid(a,b, align = "v",ncol = 1)


##multiple linear regression
model<-lm(MeanBCWmap~propag + EC10, data=pest)
summary(model)

model<-lm(MeanBCWmap~EC10, data=pest)
summary(model)

model<-lm(MeanBCWmap~propag, data=pest)
summary(model)


names(pest)

cor(pest$MeanBCWmap,pest$propag)
cor(pest$MeanBCWmap,pest$EC10)
cor(pest$MeanBCWmap,pest$PC10)
cor(pest$MeanBCWmap,pest$IIC10)
cor(pest$MeanBCWmap,pest$msc10)
cor(pest$MeanBCWmap,pest$slc10)
cor(pest$MeanBCWmap,pest$numpoly)
cor(pest$propag,pest$EC)


c<-ggplot(pest,aes(x=propag,y=EC10))+
  geom_point()+
  geom_smooth(method="lm")+
  xlab("Proportion of Agriculture Landcover") +
  ylab("Equivalent Connectivity")+
  theme_bw()+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black"))+
  theme(axis.text.x = element_text(size=12))+
  theme(axis.text.x=element_text(colour="black"))+
  theme(axis.text.y = element_text(size=12))+
  theme(axis.text.y=element_text(colour="black"))+
  #scale_y_discrete(labels=label_wrap_gen(width=10))+
  theme(plot.title=element_text(size=18))+
  theme(axis.title = element_text(size = 14))+
  ggtitle("c.")+
  theme(plot.title = element_text(size = 20, face = "bold"))+
  annotate("text",
           x = 0.53, y = 155,
           label = paste0("R^2 ==", "0.66"),
           parse = TRUE,
           hjust = 0)
c





ggplot(pest,aes(x=MeanBCWmap,y=numpoly))+
  geom_point()+
  geom_smooth(method="lm")+
  xlab("Average BCW per Trap") +
  ylab("Number of Polygons")+
  theme_bw()+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black"))+
  theme(axis.text.x = element_text(size=12))+
  theme(axis.text.x=element_text(colour="black"))+
  theme(axis.text.y = element_text(size=12))+
  theme(axis.text.y=element_text(colour="black"))+
  #scale_y_discrete(labels=label_wrap_gen(width=10))+
  theme(plot.title=element_text(size=18))+
  theme(axis.title = element_text(size = 14))




names(pest)

cor(pest$MeanBCWmap,pest$IIC)
cor(pest$MeanBCWmap,pest$msc)

ggplot(pest,aes(x=MeanBCWmap,y=msc))+
  geom_point()+
  geom_smooth(method="lm")+
  xlab("Average BCW per Trap") +
  ylab("Mean Size of Components")+
  theme_bw()+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black"))+
  theme(axis.text.x = element_text(size=12))+
  theme(axis.text.x=element_text(colour="black"))+
  theme(axis.text.y = element_text(size=12))+
  theme(axis.text.y=element_text(colour="black"))+
  #scale_y_discrete(labels=label_wrap_gen(width=10))+
  theme(plot.title=element_text(size=18))+
  theme(axis.title = element_text(size = 14))



cor(pest$MeanBCWmap,pest$slc)

