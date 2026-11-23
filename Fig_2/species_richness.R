library(ggplot2)
library(ggsignif)
library(ggsci)
library(Hmisc)
diversity<-read.csv("all_species_richness.csv",row.names=1,check.names=FALSE)

comp_list = list(c('Medium','BH52'),
                 c('luxM','BH52'),
                 c('luxS','BH52'),
                 c('cqsA','BH52')) 

##??????
p_richness<-ggplot(diversity, aes(group, richness, color= group)) +
  geom_boxplot(width = 0.7,alpha=0.8,size=1) +
  geom_point(size = 3, alpha = 0.6) +
 geom_signif(comparisons = comp_list,
               test = 'wilcox.test',
             step_increase = 0.1,
            map_signif_level = T,
              vjust = 0.1,
             # y_position = c(7,7.5),
             # tip_length = c(0.1,0.25,0.7,0.1),
             linetype = 'dashed',color = 'black') +
  scale_x_discrete(limit = c('Medium','BH52','luxM','luxS','cqsA')) +
  scale_color_manual(values = c("#88c4e8","#00A08A","#d4b9da","#fb6a4a","#e5ce81"))+
  xlab("group")+ylab("species richness")+
  theme_bw()+
  theme(panel.grid = element_blank(),legend.title = element_blank())
p_richness
ggsave("all_species_richness_new.pdf",p_richness,height=4.68,width=5.97,dpi=600)
p_richness<-ggplot(diversity, aes(group,richness_S, color= group)) +
  geom_boxplot(width = 0.7,alpha=0.8,size=1) +
  geom_point(size = 3, alpha = 0.6) +
  # geom_signif(comparisons = comp_list,
  #             test = 'wilcox.test',
  #             step_increase = 0.1,
  #             map_signif_level = T,
  #             vjust = 0.1,
              # y_position = c(7,7.5),
              # tip_length = c(0.1,0.25,0.7,0.1),
  #            linetype = 'dashed',color = 'black') +
  scale_x_discrete(limit = c('Medium','BH52','vibM','vibS','vibA')) +
  scale_color_manual(values = c("#88c4e8","#00A08A","#d4b9da","#fb6a4a","#e5ce81"))+
  xlab("group")+ylab("species richness")+
  theme_bw()+
  theme(panel.grid = element_blank(),legend.title = element_blank())
p_richness
ggsave("all_species_richness_new.pdf",p_richness,height=4.68,width=5.97,dpi=600)
p_Simpson<-ggplot(diversity, aes(group, Simpson_D, color= group)) +
  geom_boxplot(width = 0.7,alpha=0.8,size=1) +
  geom_point(size = 3, alpha = 0.6) +
  geom_signif(comparisons = comp_list,
              test = 'wilcox.test',
              step_increase = 0.1,
              map_signif_level = T,
              vjust = 0.1,
              # y_position = c(7,7.5),
              # tip_length = c(0.1,0.25,0.7,0.1),
              linetype = 'dashed',color = 'black') +
  scale_x_discrete(limit = c('Medium','BH52','vibM','vibS','vibA')) +
  scale_color_manual(values = c("#88c4e8","#00A08A","#d4b9da","#fb6a4a","#e5ce81"))+
  xlab("group")+ylab("Simpson")+
  theme_bw()+
  theme(panel.grid = element_blank(),legend.title = element_blank())
p_Simpson
p_Chao1<-ggplot(diversity, aes(group, Chao1, color= group)) +
  geom_boxplot(width = 0.7,alpha=0.8,size=1) +
  geom_point(size = 3, alpha = 0.6) +
  geom_signif(comparisons = comp_list,
              test = 'wilcox.test',
              step_increase = 0.1,
              map_signif_level = T,
              vjust = 0.1,
              # y_position = c(7,7.5),
              # tip_length = c(0.1,0.25,0.7,0.1),
              linetype = 'dashed',color = 'black') +
  scale_x_discrete(limit = c('Medium','BH52','vibM','vibS','vibA')) +
  scale_color_manual(values = c("#88c4e8","#00A08A","#d4b9da","#fb6a4a","#e5ce81"))+
  xlab("group")+ylab("Chao1")+
  theme_bw()+
  theme(panel.grid = element_blank(),legend.title = element_blank())
p_Chao1
ggsave("all_species_richness.pdf",p,height=4.68,width=5.97,dpi=600)

####SYMBIO
p1<-ggplot(diversity, aes(group,g__Symbiodinium, color = status)) +
  geom_boxplot(width = 0.7,alpha=0.8,size=1) +
  geom_point(size = 3, alpha = 0.6) +
  geom_signif(comparisons = comp_list,
              test = 'wilcox.test',
              step_increase = 0.1,
              map_signif_level = T,
              vjust = 0.1,
              y_position = c(1.05,0.95,0.85,0.75),
              tip_length = c(c(0.05, 0.05),c(0.05, 0.05),c(0.05, 0.05),c(0.05, 0.05)),
              linetype = 'solid',color = 'black') +
  scale_x_discrete(limit = c('LJ_JK','LJ_BH','JF_JK','JF_BH','MD_JK','MD_BH','KX_JK','KX_BH')) +
  scale_color_manual(values = c("#00A08A", "#FF0000")) +
  xlab("group")+ylab("Symbiodinium")+
  theme_bw()+
  theme(panel.grid = element_blank(),legend.title = element_blank())
p1
ggsave("18s_Symbiodinium.pdf",p,height=4.68,width=5.97,dpi=600)
##û????????
ggplot(diversity, aes(group,shannon, color = group)) +
  geom_boxplot(width = 0.7,alpha=0.8,size=1) +
  geom_point(size = 3, alpha = 0.6) +
  scale_x_discrete(limit = c('LJ_JK','LJ_BH','JF_JK','JF_BH','MD_JK','MD_BH','KX_JK','KX_BH')) +
  scale_color_aaas() +
  xlab("group")+ylab("shannon diversity")+
  theme_bw()+
  theme(legend.position = 'none')
###ָ????ɫ
ggplot(diversity, aes(group,shannon, color = status)) +
  geom_boxplot(width = 0.7,alpha=0.8,size=1) +
  geom_point(size = 3, alpha = 0.6) +
  scale_x_discrete(limit = c('LJ_JK','LJ_BH','JF_JK','JF_BH','MD_JK','MD_BH','KX_JK','KX_BH')) +
  scale_color_manual(values = c("#00A08A", "#FF0000")) +
  xlab("group")+ylab("shannon diversity")+
  theme_bw()+
  theme(panel.grid = element_blank(),
        legend.title = element_blank())

