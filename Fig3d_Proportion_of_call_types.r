call.prop_c<-rvn.count%>%dplyr::select (m_subject, treatment, wks, pnd, call.other)%>%
                    dplyr::filter(!(wks %in% c(2,7)))%>%
                    
                    group_by(m_subject, treatment, wks, pnd, call.other) %>% 
                    dplyr::summarize(count=n())%>%
                    dplyr::mutate(freq = round(count/sum(count),3))%>%
                    dplyr::mutate(freq1 = round(proportions(count),3))%>%ungroup()
call.prop.wks_c <-  call.prop_c %>% 
                  dplyr::filter(call.other %in% c( "phee", "twitter","complex", "trill","cry", "other"))%>%
                     group_by(m_subject, wks, call.other)%>%
              dplyr::summarise(mean.prop.wk= mean(freq1))%>%
                     ungroup()%>%   
              dplyr::mutate(treatment=fct_collapse(m_subject, 
                                         cingulotomy=c("Acc1", "Acc2", "Acc3", "Acc4", "Acc5"),
                                         control    =c("Con1", "Con2","Con3","Con4","Con5")))%>%
                                         
              within(treatment<- relevel(treatment, ref = "control"))%>%
              dplyr::mutate(m_subject= factor(m_subject))%>%as.data.frame()

call.prop.wks_avg_3to6_c= <- call.prop.wks_c %>%  #as per YC's request
                                     group_by(treatment, wks, call.other)%>%
                                    dplyr::summarise(mean.prop.wk_wo_sub= mean(mean.prop.wk),
                                                      .groups = "drop")%>%
                                    ungroup()
  
   #you don't need the below one for stats however you need it for graph or table
  
                                    #group_by(treatment, call.other)%>%
                                    #dplyr::summarise(mean.prop.wo.wks.wo.sub= mean(mean.prop.wk_wo_sub),
                                  #                    .groups = "drop")%>%
                                   # ungroup()%>%
                                    #as.data.frame()

#~~~~~~~~~~~~~~~~~~~Manuscript Call proportion combined 3to6wks.stat statistics~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#~~~~phee proportion stat
call.prop.phee<-call.prop.wks_avg_3to6_corrected%>% dplyr::filter(call.other %in% "phee")
call.prop.phee.lm<- lm(mean.prop.wk_wo_sub ~treatment, data=call.prop.phee)
summary(call.prop.phee.lm)
#F(1,6)=0.5318, p<0.493) 

#~~~~twitter proportion stat
call.prop.tw<-call.prop.wks_avg_3to6_corrected%>% dplyr::filter(call.other %in% "twitter")
call.prop.tw.lm<- lm(mean.prop.wk_wo_sub ~treatment, data=call.prop.tw)
summary(call.prop.tw.lm)
#F(1,6)=4.174, p<0.087) 

#~~~~cry proportion stat
call.prop.cry<-call.prop.wks_avg_3to6_corrected%>% dplyr::filter(call.other %in% "cry")
call.prop.cry.lm<- lm(mean.prop.wk_wo_sub ~treatment, data=call.prop.cry)
summary(call.prop.cry.lm)
#F(1,5)=4.081, p<0.0993) 

#~~~~trill proportion stat
call.prop.trill<-call.prop.wks_avg_3to6_corrected%>% dplyr::filter(call.other %in% "trill")
call.prop.trill.lm<- lm(mean.prop.wk_wo_sub ~treatment, data=call.prop.trill)
summary(call.prop.trill.lm)
#F(1,5)= 0.543, p< 0.489) 

#~~~~other call type proportion stat
call.prop.other<-call.prop.wks_avg_3to6_corrected%>% dplyr::filter(call.other %in% "other")
call.prop.other.lm<- lm(mean.prop.wk_wo_sub ~treatment, data=call.prop.other)
summary(call.prop.other.lm)
#F(1,6)= 10.38, p<  0.01808)