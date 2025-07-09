
# Sort data by time
df <-rvn.sel %>% dplyr::select(m_subject, pnd, wks, treatment, time, call.other)%>%
    dplyr::filter(!(wks%in% 7))%>%
    #dplyr::filter(wks==2& treatment %in% "cingulotomy")%>%
    rename(event=call.other,
           week =wks)%>%
     arrange(time)

# Create a new column for the next event
df <- df %>%
  group_by(m_subject, pnd, week, treatment) %>%
  mutate(next_event = lead(event)) %>%
  ungroup()

# Remove rows with missing next events; because of lead funciton above
df <- df %>%
  filter(!is.na(next_event))

# Create a transition matrix
trans_mat <- df %>%
  count(m_subject, pnd, week, treatment,  event, next_event)

# Calculate transition probabilities of each call types in each subject's session
trans_prob_call <- trans_mat %>%
  group_by(m_subject, pnd, week, treatment, event) %>%
  dplyr::mutate(probability = n / sum(n)) %>%
  ungroup()

# Calculate transition probabilities of all call types in each subject's session
trans_prob_all <- trans_mat %>%
  group_by(m_subject, pnd, week, treatment) %>%
  dplyr::mutate(probability = n / sum(n)) %>%
  ungroup()

#write.csv(trans_prob, "transition_prob.csv")
# Average probabilities for days, weeks, and treatment groups
averaged_prob_call <- trans_prob_call %>%
  group_by(m_subject, week, treatment, event, next_event) %>%
  summarise(probability = mean(probability),n=mean(n)) %>%
  ungroup()%>%
  group_by(treatment,week, event, next_event) %>%
  summarise(probability = mean(probability),n=mean(n)) %>%
  ungroup()%>%
  dplyr::mutate(treatment=factor(treatment)) %>%
  dplyr::mutate(treatment=fct_relevel(treatment, c("sham", "cingulotomy")))

#weighted probability of subjects and then group (probability of all calls)
averaged_prob_all <- trans_prob_all %>%                                     
  
                #try: filtering out acc5 as it produced more cries (Note: results changed)
                     #dplyr::filter(!(m_subject %in% "Acc5"))%>%
  
                  group_by(m_subject, treatment,week, event, next_event) %>%
                  dplyr::mutate(sum.weight_sub = sum(n))%>%
                  reframe(weighted.prob_sub= sum(probability*n)/ sum.weight_sub,
                            weight_sub=sum.weight_sub)%>%
                  ungroup()%>%
                  #distinct()%>%
                  group_by(treatment,week, event, next_event) %>%
                  dplyr::mutate(sum.weight_grp = sum(weight_sub))%>%
                  reframe(weighted.prob_grp= sum(weighted.prob_sub*weight_sub)/ sum.weight_grp)%>%
                  ungroup()%>%
                  distinct()%>%
                  dplyr::mutate(treatment=factor(treatment)) %>%
                  dplyr::mutate(treatment=fct_relevel(treatment, c("sham", "cingulotomy")))%>%
                  
                  #Filtering or reduce probability threshold to 20%.
                  group_by(treatment,week)%>%
                  arrange(treatment, week, desc(weighted.prob_grp))%>%
                  dplyr::filter(weighted.prob_grp> quantile(weighted.prob_grp,0.8))%>%
                ungroup()

#weighted probability of subjects and then group (probability of all calls)
averaged_prob_all_without_threshold <- trans_prob_all %>%                                     
  
                #try: filtering out acc5 as it produced more cries (Note: results changed)
                     #dplyr::filter(!(m_subject %in% "Acc5"))%>%
  
                  group_by(m_subject, treatment,week, event, next_event) %>%
                  dplyr::mutate(sum.weight_sub = sum(n))%>%
                  reframe(weighted.prob_sub= sum(probability*n)/ sum.weight_sub,
                            weight_sub=sum.weight_sub)%>%
                  ungroup()%>%
                  #distinct()%>%
                  group_by(treatment,week, event, next_event) %>%
                  dplyr::mutate(sum.weight_grp = sum(weight_sub))%>%
                  reframe(weighted.prob_grp= sum(weighted.prob_sub*weight_sub)/ sum.weight_grp)%>%
                  ungroup()%>%
                  distinct()%>%
                  dplyr::mutate(treatment=factor(treatment)) %>%
                  dplyr::mutate(treatment=fct_relevel(treatment, c("sham", "cingulotomy")))


#Subset
sw2_6<- averaged_prob_all %>% dplyr::filter(week==2 & treatment %in% "sham")%>% dplyr::select(event, next_event, weighted.prob_grp)
sw3_6<- averaged_prob_all %>% dplyr::filter(week==3 & treatment %in% "sham")%>% dplyr::select(event, next_event, weighted.prob_grp)
sw4_6<- averaged_prob_all %>% dplyr::filter(week==4 & treatment %in% "sham")%>% dplyr::select(event, next_event, weighted.prob_grp)
sw5_6<- averaged_prob_all %>% dplyr::filter(week==5 & treatment %in% "sham")%>% dplyr::select(event, next_event, weighted.prob_grp)
sw6_6<- averaged_prob_all %>% dplyr::filter(week==6 & treatment %in% "sham")%>% dplyr::select(event, next_event, weighted.prob_grp)

cw2_6<- averaged_prob_all %>% dplyr::filter(week==2 & treatment %in% "cingulotomy")%>% dplyr::select(event, next_event, weighted.prob_grp)
cw3_6<- averaged_prob_all %>% dplyr::filter(week==3 & treatment %in% "cingulotomy")%>% dplyr::select(event, next_event, weighted.prob_grp)
cw4_6<- averaged_prob_all %>% dplyr::filter(week==4 & treatment %in% "cingulotomy")%>% dplyr::select(event, next_event, weighted.prob_grp)
cw5_6<- averaged_prob_all %>% dplyr::filter(week==5 & treatment %in% "cingulotomy")%>% dplyr::select(event, next_event, weighted.prob_grp)
cw6_6<- averaged_prob_all %>% dplyr::filter(week==6 & treatment %in% "cingulotomy")%>% dplyr::select(event, next_event, weighted.prob_grp)



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~Chord Diagram
## Chord Diagram


chord_order <- c("contact calls", "cry", "other")
sectorNames <- c("contact calls", "cry", "other")
sectorColors <- c("#B2C224", "red",  "orange")
sectorColors1 <- c("#B2C224", "#FFFFFF00",  "orange")
gridCol <- setNames(sectorColors, sectorNames)
gridCol1 <- setNames(sectorColors1, sectorNames)

#make labels to bend
chord_fil_lable_grp<-chord_grp %>% 
                 dplyr::select(event)%>% 
                 distinct_all()%>%
                 dplyr::mutate(event1=event)

#preparing data for chorddiagram using layout

sw2<- chord_grp %>% dplyr::filter(week==2 & treatment %in% "sham")%>% dplyr::select(event, next_event, weighted.prob_grp)
sw3<- chord_grp %>% dplyr::filter(week==3 & treatment %in% "sham")%>% dplyr::select(event, next_event, weighted.prob_grp)
sw4<- chord_grp %>% dplyr::filter(week==4 & treatment %in% "sham")%>% dplyr::select(event, next_event, weighted.prob_grp)
sw5<- chord_grp %>% dplyr::filter(week==5 & treatment %in% "sham")%>% dplyr::select(event, next_event, weighted.prob_grp)
sw6<- chord_grp %>% dplyr::filter(week==6 & treatment %in% "sham")%>% dplyr::select(event, next_event, weighted.prob_grp)%>%dplyr::mutate(weighted.prob_grp= case_when(event == "cry" & 
                                                          next_event=="contact calls"  ~ 0.01,
                                                    event == "cry" & next_event=="cry"  ~ 0.001,                                                      event == "cry" & next_event=="other"  ~ 0.001,                                                         TRUE~ as.numeric(weighted.prob_grp)))
cw2<- chord_grp %>% dplyr::filter(week==2 & treatment %in% "cingulotomy")%>% dplyr::select(event, next_event, weighted.prob_grp)
cw3<- chord_grp %>% dplyr::filter(week==3 & treatment %in% "cingulotomy")%>% dplyr::select(event, next_event, weighted.prob_grp)
cw4<- chord_grp %>% dplyr::filter(week==4 & treatment %in% "cingulotomy")%>% dplyr::select(event, next_event, weighted.prob_grp)
cw5<- chord_grp %>% dplyr::filter(week==5 & treatment %in% "cingulotomy")%>% dplyr::select(event, next_event, weighted.prob_grp)
cw6<- chord_grp %>% dplyr::filter(week==6 & treatment %in% "cingulotomy")%>% dplyr::select(event, next_event, weighted.prob_grp)


#~~~~~~~~~~~~~~~~~~~~Chorddiagrams
set.seed(123)


par(mar = c(35, 25,35 ,25), mfrow = c(2, 5),  oma = c(0.3, 1, 0.3, 0.3), xaxs = "i", yaxs = "i")
circos.par(start.degree = 0)


arr.col = data.frame(c("contact calls", "contact calls", "cry","cry","other","other"),
                     c("cry", "other", "contact calls","other","contact calls", "cry"), 
    c("black", "black", "black","black", "black", "black"))
 link.arr.col = arr.col



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~Chord Diagram
set.seed(123)

par(mar = c(35, 25,35 ,25), mfrow = c(2, 5),  oma = c(0.3, 1, 0.3, 0.3), xaxs = "i", yaxs = "i")
circos.par(start.degree = 0)  #library(circlize)
 
 
# circos.link w2	- Shape of the bottom edge of the link if it is a ribbon. 
 

migest::mig_chord(x=sw2,  order=chord_order,grid.col = gridCol, lab_bend1 =chord_fil_lable_grp%>% 
                    dplyr::select(event,event1)%>% deframe(),
                            preAllocateTracks = list(track.height = 0.10),directional = 1, 
                          direction.type = c("diffHeight+arrows"), #link.arr.col = arr.col,           
                          link.arr.length = 0.08, axis_breaks=0.2,link.lwd =0.5,axis_size	=0.9,
                          label_size = 1.5,self.link=2, gap.degree = 40,label_nudge=0.25,
                          #link.border=1,
                          xmax=2
                          )
title(main = "Sham", line=-1, font=12, adj=0)
title(main="week2", line = -2.5, font=8, adj=0)
circos.clear()
migest::mig_chord(x=sw3,  order=chord_order,grid.col = gridCol, lab_bend1 =chord_fil_lable_grp%>%  
                    dplyr::select(event,event1)%>% deframe(),
                            preAllocateTracks = list(track.height = 0.10),directional = 1, 
                          direction.type = c("diffHeight+arrows"), #link.arr.col = arr.col,           
                          link.arr.length = 0.08, axis_breaks=0.2,link.lwd =0.5,axis_size	=0.9,
                          label_size = 1.5,self.link=2, gap.degree = 40,label_nudge=0.25,
                          #link.border=1,
                          xmax=2
                          )
title(main="week3", line = -2.5, font=8, adj=0)
circos.clear()
migest::mig_chord(x=sw4,  order=chord_order,grid.col = gridCol, lab_bend1 =chord_fil_lable_grp%>%                               
                  dplyr::select(event,event1)%>% deframe(),
                            preAllocateTracks = list(track.height = 0.10),directional = 1, 
                          direction.type = c("diffHeight+arrows"), #link.arr.col = arr.col,           
                          link.arr.length = 0.08, axis_breaks=0.2,link.lwd =0.5,axis_size	=0.9,
                          label_size = 1.5,self.link=2, gap.degree = 40,label_nudge=0.25,
                          #link.border=1,
                          xmax=2
                          )
title(main="week4", line = -2.5, font=8, adj=0)
circos.clear()
migest::mig_chord(x=sw5,  order=chord_order,grid.col = gridCol, lab_bend1 =chord_fil_lable_grp%>%                                 
                  dplyr::select(event,event1)%>% deframe(),
                            preAllocateTracks = list(track.height = 0.10),directional = 1, 
                          direction.type = c("diffHeight+arrows"), #link.arr.col = arr.col,           
                          link.arr.length = 0.08, axis_breaks=0.2,link.lwd =0.5,axis_size	=0.9,
                          label_size = 1.5,self.link=2, gap.degree = 40,label_nudge=0.25,
                          #link.border=1,
                          xmax=2
                          )
title(main="week5", line = -2.5, font=8, adj=0)
circos.clear()
migest::mig_chord(x=sw6,  order=chord_order,grid.col = gridCol1, lab_bend1 =chord_fil_lable_grp%>%                                 
                  dplyr::select(event,event1)%>% deframe(),
                            preAllocateTracks = list(track.height = 0.10),directional = 1, 
                          direction.type = c("diffHeight+arrows"), #link.arr.col = arr.col,           
                          link.arr.length = 0.08, axis_breaks=0.2,link.lwd =0.5,axis_size	=0.9,
                          label_size = 1.5,self.link=2, gap.degree = 40,label_nudge=0.25,
                          #link.border=1,
                          xmax=2
                          )
title(main="week6",line = -2.5, font=8, adj=0)
circos.clear()
migest::mig_chord(x=cw2,  order=chord_order,grid.col = gridCol, lab_bend1 =chord_fil_lable_grp%>%                                 
                  dplyr::select(event,event1)%>% deframe(),
                            preAllocateTracks = list(track.height = 0.10),directional = 1, 
                          direction.type = c("diffHeight+arrows"), #link.arr.col = arr.col,           
                          link.arr.length = 0.08, axis_breaks=0.2,link.lwd =0.5,axis_size	=0.9,
                          label_size = 1.5,self.link=2, gap.degree = 40,label_nudge=0.25,
                          #link.border=1,
                          xmax=2
                          )
title(main = "Cingulotomy", line=-1, font=12, adj=0)
title(main="week2",line = -2.5, font=8, adj=0)
circos.clear()
migest::mig_chord(x=cw3,  order=chord_order,grid.col = gridCol, lab_bend1 =chord_fil_lable_grp%>%                                 
                  dplyr::select(event,event1)%>% deframe(),
                            preAllocateTracks = list(track.height = 0.10),directional = 1, 
                          direction.type = c("diffHeight+arrows"), #link.arr.col = arr.col,           
                          link.arr.length = 0.08, axis_breaks=0.2,link.lwd =0.5,axis_size	=0.9,
                          label_size = 1.5,self.link=2, gap.degree = 40,label_nudge=0.25,
                          #link.border=1,
                          xmax=2
                          )
title(main="week3", line = -2.5, font=8, adj=0)
circos.clear()
migest::mig_chord(x=cw4,  order=chord_order,grid.col = gridCol, lab_bend1 =chord_fil_lable_grp%>%                                 
                  dplyr::select(event,event1)%>% deframe(),
                            preAllocateTracks = list(track.height = 0.10),directional = 1, 
                          direction.type = c("diffHeight+arrows"), #link.arr.col = arr.col,           
                          link.arr.length = 0.08, axis_breaks=0.2,link.lwd =0.5,axis_size	=0.9,
                          label_size = 1.5,self.link=2, gap.degree = 40,label_nudge=0.25,
                          #link.border=1,
                          xmax=2
                          )
title(main="week4", line = -2.5, font=8, adj=0)
circos.clear()
migest::mig_chord(x=cw5,  order=chord_order,grid.col = gridCol, lab_bend1 =chord_fil_lable_grp%>%                                 
                  dplyr::select(event,event1)%>% deframe(),
                            preAllocateTracks = list(track.height = 0.10),directional = 1, 
                          direction.type = c("diffHeight+arrows"), #link.arr.col = arr.col,           
                          link.arr.length = 0.08, axis_breaks=0.2,link.lwd =0.5,axis_size	=0.9,
                          label_size = 1.5,self.link=2, gap.degree = 40,label_nudge=0.25,
                          #link.border=1,
                          xmax=2
                          )
title(main="week5", line = -2.5, font=8, adj=0)
circos.clear()

migest::mig_chord(x=cw6,  order=chord_order,grid.col = gridCol, lab_bend1 =chord_fil_lable_grp%>%                                 
                  dplyr::select(event,event1)%>% deframe(),
                            preAllocateTracks = list(track.height = 0.10),directional = 1, 
                          direction.type = c("diffHeight+arrows"), #link.arr.col = arr.col,           
                          link.arr.length = 0.08, axis_breaks=0.2,link.lwd =0.5,axis_size	=0.9,
                          label_size = 1.5,self.link=2, gap.degree = 40,label_nudge=0.25,
                          #link.border=1,
                          xmax=2
                          )
title(main="week6", line = -2.5, font=8, adj=0)
circos.clear()