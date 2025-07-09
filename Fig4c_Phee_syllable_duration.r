#Manuscript Figure 4c - phee syllabe duration or length plots and stats

phee_duration<- phee.analysis%>%
                 dplyr::mutate(subject= factor(subject))%>%
                 dplyr::rename(duration=`Delta Time (s)`)%>%
                 dplyr::filter(!(syllable %in% c("end", "start", "")))%>%   
                 #dplyr::mutate(wks= factor(wks))%>%
                 dplyr::mutate(timebin= factor(timebin, 
                                               level = c("1min","2min",
                                                        "3min","4min", "5min")))%>%
                 
                 dplyr::filter(call %in% "phee", !(wks %in% "7"), 
                               #!(subject %in% "ta17"), #!(subject %in% "tc14"),
                               timebin %in% c("3min","4min", "5min"),
                               syllable %in% c("1","2","3","4","5")
                               )%>% 
                 dplyr::mutate(syllable= as.numeric(syllable))%>%
                        group_by(subject, pnd)%>% #rowwise()%>%
                              arrange(time, .by_group=TRUE) %>%
              #calculate  phees in a session based on phee syllable in the selections
                  dplyr::mutate(n_phee=cumsum(c(0, diff(syllable)) != 1))%>% #this counts the sequence 123, 23, 234
                   
  
  
  # groups the sequence syllables within phees
                 #dplyr::mutate(n_phee=cumsum(syllable==1))%>%  #it only works when there is a sequence 1234
                                                               # if there is 123234 with missing 1 then its a    
                                                               #miscalculation 
                        ungroup()%>%
                         
  # find max of phees syllable within a phee
                        group_by(subject, pnd,n_phee)%>% 
                        arrange(time, .by_group=TRUE) %>%
                 dplyr::mutate(max_phee_syl=max(syllable))%>%
                        ungroup()%>%
   
  # count the number of phee in a session
                        group_by(subject, pnd)%>%
                 dplyr::mutate(phee_total=max(n_phee))%>%
      
                         ungroup()%>% 
   dplyr::select(subject,wks,pnd, max_phee_syl, syllable,duration)%>%

  
  #groupby to get the mean by pnd
  
  group_by(subject,wks,pnd, max_phee_syl, syllable)%>% #timebin (Remove timebins)
    #get the mean of acoustic parameter of interest 
                   dplyr::reframe(
                                   time_pnd =mean(duration)
                                             )%>%
                             ungroup()%>%
                           
      #now group by weeks
                group_by(subject,wks,max_phee_syl, syllable)%>% #timebin (Remove timebins)
                #change the mean of acoustic parameter of interest 
                 dplyr::summarize(mean_time=mean(time_pnd),
                                              )%>%
                 ungroup()%>%
                 as.data.frame()%>%
                
   #Grouping subjects to their particular treatment
              dplyr::mutate(treatment=fct_collapse(subject, 
                                         cingulotomy=c("ta17", "ta26", 
                                                       "ta31", "tb04", "tc20"),
                                         control=c("ta27", "tc14", "tb03", "tc19","tc15")))%>%
                                         ungroup()%>% as.data.frame()%>%
                      within(treatment<- relevel(treatment, ref = "control"))%>%
               dplyr::mutate(subject= factor(subject), 
                             max_phee_syl=as.character(max_phee_syl),
                             syllable=as.character(syllable))%>%
               dplyr::mutate( wks   = dplyr::recode(wks, 
                                                  '2'= "week2",
                                                  '3'= "week3",
                                                  '4'= "week4",
                                                  '5'= "week5",
                                                  '6'= "week6"),
                                syllable  = dplyr::recode(syllable, 
                                                  '1'= "1st_syllable",
                                                  '2'= "2nd_syllable",
                                                  '3'= "3rd_syllable",
                                                  '4'= "4th_syllable")
                                       
                             ) 
                   




#~~~~~~~~~~~~~~~~~~~~~~~~line plot for the phee duration
plot.phee.duration<- phee_duration%>% 
                      #dplyr::filter(!subject %in% "ta17")%>%
                              ggplot(., 
                              aes(x=wks, y= mean_time,  
                              group=treatment,
                              colour = treatment, label=subject))+ 
  #geom_point(aes(color=treatment))+geom_text(hjust=0, vjust=0)+
  stat_summary(fun = mean, geom = "point", size = 1, position = pd) +
  stat_summary(fun.data = mean_cl_boot, geom = "errorbar",
               linewidth = 0.25,  width = 0.2, position = pd) + #for ggsave size reduced to 1/2
  stat_summary(fun = mean, geom = "line", linewidth= 0.5,       #for ggsave size reduced to 1/2
               aes(linetype= treatment), position = pd)+
  scale_linetype_manual(values=c("solid", "dashed"))+
  #geom_smooth(stat = 'summary', fun.data = mean_cl_boot)+
  scale_colour_manual(values=col_trt)+
  labs(x="Minutes", y= "Time (s)", 
       title = "Phee syllable Duration ", subtitle = "")+ 
  #ylim(-1,3)+
  theme(plot.title = element_text(hjust = 0.5))+
  theme_classic()+
  facet_grid(~syllable,  scale= "free")#acous_parm

plot.phee.duration


#~~~~~~~~~~~~~~~~~~~~~~Statistics for phee syllable duration time

phee.syl.dur.lmer.null<- lmer(mean_time ~wks * syllable + (1 | subject/max_phee_syl),
                                data=phee_duration,REML = FALSE,
                                control=lmerControl(optimizer="bobyqa"))
phee.syl.dur.lmer.full<- lmer(mean_time ~treatment*wks * syllable + (1 | subject/max_phee_syl), 
                              data=phee_duration,REML = FALSE,
                                control=lmerControl(optimizer="bobyqa"))
anova(phee.syl.dur.lmer.null, phee.syl.dur.lmer.full)