#Fig 4b
phee_count<-phee.analysis%>%
                 dplyr::mutate(subject= factor(subject))%>%
                 #dplyr::mutate(wks= factor(wks))%>%
                 dplyr::mutate(timebin= factor(timebin, 
                                               level = c("1min","2min",
                                                        "3min","4min", "5min")))%>%
                 
                 dplyr::filter(call %in% "phee", !(wks %in% "7"), 
                               #!(subject %in% "tc14"),
                               syllable %in% c("1", "2", "3", "4", "5", "6", "7", "8")
                               )%>% 
                 dplyr::mutate(syllable= as.numeric(syllable))%>%
                        group_by(subject, wks, pnd)%>% #rowwise()%>%
                  arrange(time, .by_group=TRUE) %>%
              #test instead of cumsum\
                  dplyr::mutate(n_phee=cumsum(c(0, diff(syllable)) != 1))%>% #this counts the sequence 123, 23, 234
                         #dplyr::mutate(n_phee=cumsum(c(1L, diff(syllable)) != 1L))
                 dplyr::select(subject, wks, pnd, time, syllable,n_phee)%>%
                         ungroup()%>% 
                                          
   
  # groups the sequence syllables within phees
                        group_by(subject, wks, pnd,n_phee)%>% 
                        arrange(time, .by_group=TRUE) %>%
                 dplyr::mutate(max_phee=which.max(syllable))%>%# find max of phees syllable within a phee
                        ungroup()%>%
                 dplyr::select(-syllable, -time)%>%
                        group_by(subject, wks, pnd)%>%
                 distinct(n_phee, .keep_all = TRUE)%>%
  #count number of syllable types   
                 dplyr::summarise(syl_1 = sum(max_phee == '1'),
                                  syl_2 = sum(max_phee == '2'),
                                  syl_3 = sum(max_phee == '3'),
                                  syl_4 = sum(max_phee == '4'),
                                  syl_5 = sum(max_phee == '5'),
                                  syl_6 = sum(max_phee == '6'),
                                  syl_7 = sum(max_phee == '7'),
                                  syl_8 = sum(max_phee == '8'))%>% 
                         ungroup()%>%
                         rowwise()%>%
                dplyr::mutate(total_phee=sum(across(starts_with("syl")), na.rm = T))%>%
                         ungroup()%>%   
    #get the mean of individual syllables 
                         group_by(subject, wks)%>%
                   dplyr::reframe(syl_1 =mean(syl_1),
                                  syl_2 = mean(syl_2),
                                  syl_3 = mean(syl_3),
                                  syl_4 = mean(syl_4),
                                  syl_5 = mean(syl_5),
                                  syl_6 = mean(syl_6),
                                  syl_7 = mean(syl_7),
                                  syl_8 = mean(syl_8))%>%
                pivot_longer(cols = 3:10, names_to = "syl", values_to = "n_syl")%>%
  #Grouping subjects to their particular treatment
              dplyr::mutate(treatment=fct_collapse(subject, 
                                         cingulotomy=c("ta17", "ta26", 
                                                       "ta31", "tb04", "tc20"),
                                         control=c("ta27", "tc14", "tb03", "tc19","tc15")))%>%
                ungroup()%>% as.data.frame()%>%
                within(treatment<- relevel(treatment, ref = "control"))%>%
                dplyr::mutate(subject= factor(subject))

#all phee syllable by each subject
phee.count.mean<-phee_count%>%
#Filtering or reduce probability threshold to 80%.
                  group_by(subject,wks)%>%
                      arrange(subject, wks, desc(n_syl))%>%
                       dplyr::filter(n_syl> quantile(n_syl,0.01))%>%
                  ungroup()%>%
                       dplyr::mutate(phee_syl=str_sub(syl,start=-1))%>%
                       within(treatment<- relevel(treatment, ref = "control"))%>%
                       dplyr::mutate(m_subject= factor(subject),
                                     phee_syl=as.numeric(phee_syl))%>%
                 
                 group_by(treatment,m_subject,wks)%>%
                       dplyr::reframe(mean_phee_syl=mean(phee_syl))%>%
                ungroup()%>%
              within(treatment<- relevel(treatment, ref = "control"))%>%
             dplyr::mutate(m_subject= factor(m_subject))%>%
             as.data.frame()


#80% preferred phee syllable by each subject
phee.count.eighty<-phee_count%>%
#Filtering or reduce probability threshold to 80%.
                  group_by(subject,wks)%>%
                       arrange(subject, wks, desc(n_syl))%>%
                       dplyr::filter(n_syl> quantile(n_syl,0.8))%>%
                  ungroup()%>%
                       dplyr::mutate(phee_syl=str_sub(syl,start=-1))%>%
                       within(treatment<- relevel(treatment, ref = "control"))%>%
                       dplyr::mutate(m_subject= factor(subject),
                                     phee_syl=as.numeric(phee_syl))%>%
                 
                 group_by(treatment,m_subject,wks)%>%
                       dplyr::reframe(mean_phee_syl=mean(phee_syl))%>%
                ungroup()%>%
              within(treatment<- relevel(treatment, ref = "control"))%>%
             dplyr::mutate(m_subject= factor(m_subject))%>%
             as.data.frame()




#jitter plot 

 pd1 =  position_jitterdodge(0.2)
pd2 =  position_jitterdodge(0.)
phee.syl.count.jitter<-#phee.count.eighty%>%  #(choose this dataset if using 80% preference)
                     phee.count.mean%>% 
                      ggplot(., aes(x=factor(wks), 
                                            y=mean_phee_syl,
                                            color =treatment,
                                            fill = treatment, 
                                            #shape = treatment
                                     ))+
                       geom_jitter(aes(group=treatment), 
                                  
                                   position =position_jitterdodge(0.3))+
                       stat_summary(fun.y="mean",geom="crossbar", 
                                    mapping=aes(ymin=..y.., ymax=..y..), width=0.5,
                                    position=position_jitterdodge(0.1),show.legend = FALSE)+
  
                            scale_colour_manual(values=col_trt)+
                            coord_cartesian(ylim = c(0,4.5))+
                            labs(x=" Postnatal weeks", y= "Phee / Multisyllable Phee", 
                                 title = "Phee Syllable Count")+
                                                      
                            theme(plot.title = element_text(hjust = 0.5))+
                            
                            theme(legend.position= "top",legend.margin=margin(0,0,0,0),
                                  legend.box.margin=margin(-10,-10,-10,-10),
                                   #plot.title = element_blank(),
                                  legend.text=element_text(size=rel(0.5)),
                                  legend.title = element_blank(),strip.text.x = element_blank())+
                            theme_classic()

phee.syl.count.jitter


#statistics for phee syllable (80%preference)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~phee syllable treatment effect
phee.syl.count.lmer.null<- lmer(log(mean_phee_syl) ~wks + (1|m_subject), data=phee.count.eighty,REML = FALSE,
                                control=lmerControl(optimizer="bobyqa"))
phee.syl.count.lmer.full<- lmer(log(mean_phee_syl) ~treatment*wks + (1|m_subject), data=phee.count.eighty,REML = FALSE,
                                control=lmerControl(optimizer="bobyqa"))
anova(phee.syl.count.lmer.null, phee.syl.count.lmer.full)
#check_model(phee.syl.count.lmer.full)
plot(fitted(phee.syl.count.lmer.null),residuals(phee.syl.count.lmer.null))


#statics for phee syllable (all phee included)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~
phee.syl.count.lmer.null<- lmer(log(mean_phee_syl) ~wks + (1|m_subject), data=phee.count.mean,REML = FALSE,
                                control=lmerControl(optimizer="bobyqa"))
phee.syl.count.lmer.full<- lmer(log(mean_phee_syl) ~treatment+wks + (1|m_subject), data=phee.count.mean,REML = FALSE,
                                control=lmerControl(optimizer="bobyqa"))
anova(phee.syl.count.lmer.null, phee.syl.count.lmer.full)