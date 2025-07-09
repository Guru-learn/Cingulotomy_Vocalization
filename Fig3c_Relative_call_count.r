#weighted Relative change in total number of calls

weighted.rel.change.wk<- rvn.count%>%dplyr::select (m_subject, treatment, wks, prepost, pnd, call.other, syllable)%>%
               
             #1st group by sessions (pnd)
                      dplyr::filter(!(wks==7))%>%  #, call== "phee",
                      group_by(m_subject, wks, pnd) %>%
                      dplyr::summarize(count=n())%>% 
                      ungroup()%>%
             
             #2nd Group by weeks
                      group_by(m_subject, wks) %>%
                      dplyr::summarize(meancount=mean(count))%>% 
             
                      #use lag fun to create a column with previous count.
                      dplyr::mutate(prv.count= dplyr::lag(meancount, order_by= wks))%>% 
                      dplyr::mutate(change= meancount-prv.count)%>%
                      ungroup()%>%
             
            #3rd Group by subjects and normalization (from preprocedure baseline week value)
                      group_by(m_subject)%>%
                      dplyr::mutate(norm.wk=(meancount-prv.count)/first(meancount),
                                    norm.first.mean = (meancount-first(meancount))/first(meancount))%>%
                      ungroup()%>%
                
            #Assign subjects to their respective group
                      dplyr::mutate(treatment=fct_collapse(m_subject, 
                                                           cingulotomy=c("Acc1", "Acc2", "Acc3", "Acc4", "Acc5"),
                                                           control    =c("Con1", "Con2","Con3","Con4","Con5")))%>%
                      ungroup()%>% as.data.frame()%>%
            
             #re-level and convert subjects as factor.         
                      within(treatment<- relevel(treatment, ref = "control"))%>%
                      dplyr::mutate(m_subject= factor(m_subject))



#Plotting - ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

rel.change.wk$treatment<-factor(rel.change.wk$treatment, level = c("control", "cingulotomy"))


#Define color and line types for graphs
 #col_trt<-c("chartreuse4", "#EE3B3B")
 col_trt<-c("chartreuse4", "#EE3B3B")
 line_type<-c("solid", "solid")
 pd <- position_dodge(width = 0.15)
  col_trt<-c("chartreuse4", "#EE3B3B")
  
plot.rel.change<- ggplot(data = rel.change.wk, aes(x=wks, y=norm.first.mean, 
                         group=treatment,
                         colour = treatment, 
                         shape = treatment,))+ #geom_point(aes(color=treatment))+
                    stat_summary(fun = mean, geom = "point", size = 0.75, position = pd) +
                    stat_summary(fun.data = mean_cl_boot, geom = "errorbar",
                                 size = 0.25,  width = 0.2, position = pd) + #for ggsave size reduced to 1/2
                    stat_summary(fun = mean, geom = "line", size= 0.5,       #for ggsave size reduced to 1/2
                                 aes(linetype= treatment), position = pd)+
                    scale_linetype_manual(values=c("solid", "dashed"))+
                    scale_colour_manual(values=col_trt)+
                    labs(x=" Postnatal Weeks", y= " Normalized Value", 
                         title = "Relative Change in Call Counts ", subtitle = "")+ 
  #ylim(-1,3)+
  theme(plot.title = element_text(hjust = 0.5))+
  geom_hline(yintercept = 0.0, linetype= "dashed", color = "black", size=0.5)+
  annotate("rect", xmin = 2.1, xmax = 2.5, ymin = -Inf, 
           ymax = Inf, alpha = 0.5, fill= "gray") +
  theme_classic(base_size = 10)+
  theme(legend.position= "top",legend.margin=margin(0,0,0,0),
        legend.box.margin=margin(-10,-10,-10,-10),
        plot.title = element_blank(),
        legend.text=element_text(size=rel(0.5)),
        legend.title = element_blank(),strip.text.x = element_blank())
  #guides(fill=guide_legend(nrow=2, byrow=TRUE))
plot.rel.change

##Stats - ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Convert subject as factor for analysis
rvn.count.wks <- rvn.count.wks%>% dplyr::mutate(m_subject= as.factor(m_subject))


#statistics: using lm~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

rvn.count.wks.aov<-aov(meancount ~ wks + Error(m_subject), data = rvn.count.wks)

#statistics: using lmer~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

lmer.rvn.count.wks.null <- lmer(meancount  ~ wks + (1|m_subject), data = rvn.count.wks, 
                      REML = FALSE,control=lmerControl(optimizer="bobyqa"))
lmer.rvn.count.wks.full = lmer(meancount  ~ wks*treatment + (1|m_subject), data = rvn.count.wks, 
                REML = FALSE,control=lmerControl(optimizer="bobyqa"))

anova(lmer.rvn.count.wks.null,lmer.rvn.count.wks.full)