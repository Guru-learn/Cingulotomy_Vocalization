soc_to_non_soc.day_revised06112025 <- rvn.count%>%
             
           
             dplyr::select (m_subject, treatment, pnd, wks,call, social)%>%
             dplyr::filter(social == "y.social"| social == "n.social",
                           !(wks==7))%>%
                         group_by(m_subject, treatment, pnd,wks, social) %>% 
             dplyr::summarize(soc.count=n())%>%
                         ungroup()%>%
             pivot_wider(names_from = social, values_from = soc.count)%>% 
             dplyr::mutate(soctonon=y.social/n.social, 
                                               )%>%
             group_by(m_subject,treatment, wks)%>%
             dplyr::summarize(mean.soctonon=mean(soctonon, na.rm = TRUE),
                                               )%>%
             dplyr::mutate(m_subject=factor(m_subject),
                           conpre= case_when(treatment =="sham" & wks == 2 ~ "control",
                                             treatment == "cingulotomy" & wks ==2 ~ "control",
                            TRUE ~ as.character(treatment)))%>%
             within(treatment<- relevel(treatment, ref = "sham"))%>%
             dplyr::mutate(wks=factor(wks))%>%
             within(wks<- relevel(wks, ref = "2"))%>%
             as.data.frame()%>%ungroup()%>%na.omit()

#stats

soc_to_non_soc.day_revised06112025.factor<-soc_to_non_soc.day_revised06112025#%>% dplyr::mutate(wks=factor(wks)) 
lmer.soc.null <- lmer(log1p(mean.soctonon) ~ wks + (1|m_subject), data = soc_to_non_soc.day_revised06112025.factor, 
                REML = FALSE,control=lmerControl(optimizer="bobyqa"))
lmer.soc.full <- lmer(log1p(mean.soctonon) ~ treatment*wks + (1|m_subject), data = soc_to_non_soc.day_revised06112025.factor, 
                REML = FALSE,control=lmerControl(optimizer="bobyqa"))
anova(lmer.soc.null,lmer.soc.full)

#plot

  soc.plot<- ggplot(soc_to_non_soc.day_revised06112025, aes(x=factor(wks), 
                                            y=mean.soctonon,
                                            fill=treatment,
                                            group=treatment,
                                            colour = treatment, 
                                            shape = treatment))+
            stat_summary(fun = mean, geom = "point", size = 0.75, position = pd) +
            stat_summary(fun.data = mean_cl_boot, geom = "errorbar",
                         linewidth = 0.25, width = 0.2, position = pd) +
            stat_summary(fun = mean, geom = "line",
                         linewidth= 0.5, position = pd)+
        scale_linetype_manual(values = c("solid", "dashed"))+
        #scale_fill_manual(values=col_trt)+
        scale_colour_manual(values=col_trt)+
        labs(x=" Postnatal Weeks", y= " Ratio of Social to Non-Social",
        title = "Ratio of Social to Non-Social Call ", subtitle = "")+
  theme(plot.title = element_text(hjust = 0.5))+
  #guides(fill=guide_legend(title="Treatment"))+
  annotate("rect", xmin = 1.1, xmax = 1.5, ymin = -Inf, ymax = Inf, alpha = 0.5, fill= "gray") +
    geom_text(x = 5, y = 45, label = "*", color= "black", size= 8)+
  
#  theme(legend.position = c(0.45,0.95))
  theme_classic(base_size = 20)+
  theme(legend.position= "top",legend.margin=margin(0,0,0,0),
        legend.box.margin=margin(-10,-10,-10,-10),
        #plot.title = element_blank(),
        legend.text=element_text(size=rel(1)),
        legend.title = element_blank(),strip.text.x = element_blank())
  soc.plot
  