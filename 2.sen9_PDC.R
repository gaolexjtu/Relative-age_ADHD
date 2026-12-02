library(dplyr)
library(lubridate)
library("survival")
library(readxl)
library(pbapply)
library(tableone)
library(data.table)

#Analysis 1 
# path <- "M:/Cohort Raw Data (do not edit)/DIAMOND/2.convert_update2023/1.mother-child"
# 
# filenames_list <- list.files(path=path, pattern="*.xlsx",full.names=TRUE)
# 
# All <- lapply(filenames_list,function(filename){
#   print(paste("Merging",filename,sep = " "))
#   read_xlsx(filename,sheet = "Data")
# })
# 
# mc_01to23 <- do.call(rbind.data.frame, All)
# colnames(mc_01to23) <- make.names(colnames(mc_01to23)) #708020
# saveRDS(mc_01to23,"M:/Cohort Raw Data (do not edit)/DIAMOND/3.combined_2023/mc_01to23.rds")
mc_01to23 <- readRDS("E:/data_no_share_20200506/17.relative age/mc_01to23.rds")
length(unique(mc_01to23$Baby.s.Reference.Key.))
# path <- "M:/Cohort Raw Data (do not edit)/DIAMOND/2.convert_update2023/3.child/3.death/"
# 
# filenames_list <- list.files(path=path, pattern="*.xlsx",full.names=TRUE)
# 
# All <- lapply(filenames_list,function(filename){
#   print(paste("Merging",filename,sep = " "))
#   read_xlsx(filename,sheet = "Data")
# })
# 
# bb_death <- do.call(rbind.data.frame, All)
# colnames(bb_death) <- make.names(colnames(bb_death)) #708020
# saveRDS(bb_death,"M:/Cohort Raw Data (do not edit)/DIAMOND/3.combined_2023/bb_death.rds")
bb_death1 <- readRDS("E:/data_no_share_20200506/17.relative age/bb_death.rds")
length(unique(bb_death1$Reference.Key.))
bb_death <- bb_death1 %>% 
  arrange(Reference.Key.,Date.of.Registered.Death.) %>% 
  filter(duplicated(Reference.Key.)==F) %>% 
  select(Reference.Key.,Date.of.Birth..yyyy.mm.dd..,Date.of.Registered.Death.,Sex.)
length(unique(bb_death1$Reference.Key.))#653712

bb0117 <- merge(mc_01to23 %>% 
                  mutate(m_age=as.numeric((as.Date(Maternity.Episode..Delivery.Date..yyyy.mm.dd..)-as.Date(Date.of.Birth..yyyy.mm.dd..)+1)/365.25)) %>% 
                  select(-Date.of.Birth..yyyy.mm.dd..,-Date.of.Registered.Death.),
                bb_death %>% distinct(),by.x = "Baby.s.Reference.Key.",by.y = "Reference.Key.",all.x = T) %>%
  mutate(Sex.=ifelse(is.na(Sex.),Baby.s.Info..Sex.,Sex.),
         Date.of.Birth..yyyy.mm.dd..=if_else(is.na(Date.of.Birth..yyyy.mm.dd..),as.Date(Maternity.Episode..Delivery.Date..yyyy.mm.dd..),Date.of.Birth..yyyy.mm.dd..)) %>% 
  mutate(Date.of.Birth..yyyy.mm.dd..=as.Date(Date.of.Birth..yyyy.mm.dd..),
         Date.of.Registered.Death.=as.Date(Date.of.Registered.Death.),
         Baby.s.Info..Birth.Weight..gm..=as.numeric(Baby.s.Info..Birth.Weight..gm..),
         Maternity.Episode..Gestation.weeks.1=ifelse(is.na(Maternity.Episode..Gestation.weeks.),39,Maternity.Episode..Gestation.weeks.),
         preterm=ifelse(Maternity.Episode..Gestation.weeks.1<37,1,0),
         Baby.s.Info..Apgar.Score.at.5.min.=if_else(Baby.s.Info..Apgar.Score.at.5.min.==99,as.numeric(NA),as.numeric(Baby.s.Info..Apgar.Score.at.5.min.))) %>% 
  mutate(md=substring(Date.of.Birth..yyyy.mm.dd..,6,10),
         DOB1 = ifelse(md=="02-29",
                       as.character(paste0(year(Date.of.Birth..yyyy.mm.dd..),"-02-28")),
                       as.character(Date.of.Birth..yyyy.mm.dd..)),
         DOB=as.Date(DOB1),
         age6=as.Date(DOB)+years(6),
         age13=as.Date(DOB)+years(13),
         age18=as.Date(DOB)+years(18),
         parity=Maternity.Episode..OBS.Hx...Cx..Parity.) %>% 
  filter(year(DOB)>=2001,
         year(DOB)<=2010) %>% #276023
  filter(!is.na(Baby.s.Reference.Key.), #230056
         Sex.!="U") %>% #230052
  filter(is.na(Date.of.Registered.Death.)|Date.of.Registered.Death.>age6) #229124
length(unique(bb0117$Baby.s.Reference.Key.))
bb0117$apgar <- "missing"
bb0117$apgar[which(bb0117$Baby.s.Info..Apgar.Score.at.5.min.>=7)] <- "0reassuring"
bb0117$apgar[which(bb0117$Baby.s.Info..Apgar.Score.at.5.min.>=4&bb0117$Baby.s.Info..Apgar.Score.at.5.min.<=6)] <- "moderately abnormal"
bb0117$apgar[which(bb0117$Baby.s.Info..Apgar.Score.at.5.min.<=3)] <- "illness"

bb0117$parity[which(bb0117$parity==">= 5")] <- 5

sga <- bb0117 %>%
  mutate(gestation_week1=ifelse(Maternity.Episode..Gestation.weeks.1<=28,28,Maternity.Episode..Gestation.weeks.1)) %>% 
  group_by(gestation_week1) %>% 
  mutate(gw_mean=mean(as.numeric((Baby.s.Info..Birth.Weight..gm..))),
         gw_sd=sd(as.numeric((Baby.s.Info..Birth.Weight..gm..))),
         sga=gw_mean-2*gw_sd) %>% 
  filter(duplicated(Maternity.Episode..Gestation.weeks.1)==F) %>% 
  ungroup() %>% 
  dplyr::select(Maternity.Episode..Gestation.weeks.1,sga)

bb0117<- merge(bb0117,sga,by="Maternity.Episode..Gestation.weeks.1") %>% 
  mutate(lb=ifelse(as.numeric(Baby.s.Info..Birth.Weight..gm..)<sga,1,0),
         id=1:length(Baby.s.Reference.Key.))


table(bb0117$District.of.Residence.on.Latest.Selected.Encounter..district..)
bb0117$ses <- NA
bb0117$ses[which(bb0117$District.of.Residence.on.Latest.Selected.Encounter..district.. %in% c("CENTRAL & WESTE","WANCHAI","SAI KUNG excl.","TSEUNG KWAN O","EASTERN"))] <- "HIGH"
bb0117$ses[which(bb0117$District.of.Residence.on.Latest.Selected.Encounter..district.. %in% c("SOUTHERN","KOWLOON CITY","MONGKOK","YAU TSIM","TSUEN WAN","TAI PO"))] <- "Midium1" # upper middle
bb0117$ses[which(bb0117$District.of.Residence.on.Latest.Selected.Encounter..district.. %in% c("SHATIN","OTHERS","ISLANDS excl. N","NORTH LANTAU","YUEN LONG","NORTH"))] <- "Midium2"#lower middle
bb0117$ses[which(bb0117$District.of.Residence.on.Latest.Selected.Encounter..district.. %in% c("WONG TAI SIN","TUEN MUN","SHAM SHUI PO","KWAI TSING","KWUN TONG"))] <- " LOW"


table(bb0117$Baby.s.Info..Mode.of.Delivery.)
bb0117$d_mode <- "Other"
bb0117$d_mode[which(bb0117$Baby.s.Info..Mode.of.Delivery. %in% c("Breech"))] <- "Breech"
bb0117$d_mode[which(bb0117$Baby.s.Info..Mode.of.Delivery. %in% c("Classical CS","LSCS"))] <- "CS"
bb0117$d_mode[which(bb0117$Baby.s.Info..Mode.of.Delivery. %in% c("Forceps"))] <- "Forceps"
bb0117$d_mode[which(bb0117$Baby.s.Info..Mode.of.Delivery. %in% c("NSD"))] <- "NSD"
bb0117$d_mode[which(bb0117$Baby.s.Info..Mode.of.Delivery. %in% c("V/E"))] <- "V/E"


#combine mother dx
# path <- "M:/Cohort Raw Data (do not edit)/DIAMOND/2.convert_update2023/2.mother/1.dx/"
# 
# filenames_list <- list.files(path=path, pattern="*.xlsx",full.names=TRUE)
# 
# All <- lapply(filenames_list,function(filename){
#   print(paste("Merging",filename,sep = " "))
#   read_xlsx(filename,sheet = "Data")
# })
# 
# mm_dx_01to23 <- do.call(rbind.data.frame, All)
# colnames(mm_dx_01to23) <- make.names(colnames(mm_dx_01to23)) #708020
# saveRDS(mm_dx_01to23,"F:/data_no_share_20200506/17.relative age/mm_dx_01to23.rds")
mm_dx_01to23 <- readRDS("E:/data_no_share_20200506/17.relative age/mm_dx_01to23.rds")

# psy_dx <- mm_dx_01to23 %>% 
#   filter(grepl('^293.84|^300|^296.[23]|^311|^309.[01]|314|^299|^295|^296.[0145678]|^301',All.Diagnosis.Code..ICD9..)==T) %>% 
#   select(Reference.Key.,Reference.Date.) %>% 
#   unique()


dx_code <- list(c("anxiety","^293.84|^300"),
                c("depression","^296.[23]|^311|^309.[01]"),
                c("scz","^295"),
                c("epilepsy","^345"),
                c("bp","296.[0145678]"),
                c("personality","^301"),
                c("somke_dx","^305.1|^V15.82|^649.0"),
                c("alcohol_dx","^291|^303|^305.0|^357.5|^425.5|^535.3|^571.0|^571.1|^571.2|^571.3|^980|^V11.3"),
                c("adhd_asd","^314|^299")
)

func_dx <- function(z){
  x <- z[1]
  y <- z[2]
  
  #find the dx using icd code
  mm_dx <- mm_dx_01to23 %>% 
    filter(grepl(y,All.Diagnosis.Code..ICD9..)==T) %>% 
    mutate(Reference.Date.==as.Date(Reference.Date.))
  #merge dx data with main database, select mother with x dx before pregnancy date
  mc_01to17_dx <- merge(bb0117,
                        mm_dx %>% select(Reference.Key.,Reference.Date.),by="Reference.Key.",all.x = T) %>% 
    mutate(x2=ifelse((!is.na(Reference.Date.)&Reference.Date.<DOB),1,0)) %>% 
    select(-c(Reference.Date.)) %>% 
    arrange(id,-x2) %>% 
    group_by(id) %>% 
    filter(duplicated(id)==F) %>% ungroup() %>% 
    arrange(id) %>% 
    select(id,x2) %>%
    `colnames<-` (c("id",x))
  
  return(mc_01to17_dx)
}

all_mc_01to17_dx <- bind_cols(lapply(dx_code,func_dx))
all_mc_01to17_dx1 <- all_mc_01to17_dx %>% 
  select(-id...3,-id...5,-id...7,-id...9,-id...11,-id...13,-id...15,-id...17)
bb0117_1 <- merge(bb0117,all_mc_01to17_dx1,by="id",by.y = "id...1",all.x = T)



#combine mother rx
# path <- "M:/Cohort Raw Data (do not edit)/DIAMOND/2.convert_update2023/2.mother/2.rx/"
# 
# filenames_list <- list.files(path=path, pattern="*.xlsx",full.names=TRUE)
# 
# All <- lapply(filenames_list,function(filename){
#   print(paste("Merging",filename,sep = " "))
#   read_xlsx(filename,sheet = "Data")
# })
# All1 <- lapply(All, function(x) x[c('Reference Key\n',"Institution (EIS)\n",
#                                     "Dispensing Specialty (PHS)\n...3","Dispensing Date (yyyy-mm-dd)\n","Dispensing Specialty (PHS)\n...6",                                  
#                                     "Prescription Start Date\n","Prescription End Date\n","Multiple dosage indicator\n",
#                                     "Drug Item Code\n","Drug Name\n" ,"Route\n" , "Drug Strength\n",
#                                     "Dosage\n","Dosage Unit\n","Drug Frequency\n","Dispensing Duration\n","Dispensing Duration Unit\n" ,                                       
#                                     "Quantity (Named Patient)\n","Base Unit\n","Action Status\n","Therapeutic Classification (BNF, Principal)\n",
#                                     "Therapeutic Classification (Principal BNF no. + BNF Description)\n","Therapeutic Classification (BNF)\n",                               
#                                     "Type of Patient (Drug)\n")])
# 
# mm_rx_01to23 <- do.call(rbind.data.frame, All1)
# colnames(mm_rx_01to23) <- make.names(colnames(mm_rx_01to23)) 
# length(unique(mm_rx_01to23$Reference.Key.))#57632
# saveRDS(mm_rx_01to23,"F:/data_no_share_20200506/17.relative age/mm_rx_01to23.rds")
mm_rx_01to23 <- readRDS("E:/data_no_share_20200506/17.relative age/mm_rx_01to23.rds")

# psy_rx <- mm_rx_01to23 %>% 
#   filter(grepl('^4.[12348]',Therapeutic.Classification..BNF..Principal..)==T) %>% 
#   mutate(Reference.Date.=as.Date(Dispensing.Date..yyyy.mm.dd..)) %>% 
#   select(Reference.Key.,Reference.Date.) %>% 
#   unique()


rx_code <- list(c("antipsychotics","^4.2"),
                c("sedatives","^4.1"),
                c("antidepressants","^4.3"),
                c("antiepileptics","^4.8"),
                c("stimulants","^4.4"))

func_rx <- function(z){
  x <- z[1]
  y <- z[2]
  
  #find the medication using BNF code
  mm_drug <- mm_rx_01to23 %>% 
    filter(grepl(y,Therapeutic.Classification..BNF..Principal..)==T) %>% 
    mutate(Dispensing.Date..yyyy.mm.dd..==as.Date(Dispensing.Date..yyyy.mm.dd..))
  #merge rx data with main database, select mother with x rx use before pregnancy date
  mc_01to17_rx <- merge(bb0117_1,mm_drug %>% select(Reference.Key.,Dispensing.Date..yyyy.mm.dd..),by="Reference.Key.",all.x = T) %>% 
    mutate(x1=ifelse((!is.na(Dispensing.Date..yyyy.mm.dd..)&Dispensing.Date..yyyy.mm.dd..<DOB),1,0)) %>% 
    select(-c(Dispensing.Date..yyyy.mm.dd..)) %>% 
    arrange(id,-x1) %>% 
    group_by(id) %>% 
    filter(duplicated(id)==F) %>% ungroup() %>% 
    arrange(id) %>% 
    select(id,x1) %>%
    `colnames<-` (c("id",x))
  
  
  return(mc_01to17_rx)
}
all_mc_01to17_rx <- bind_cols(lapply(rx_code,func_rx))
all_mc_01to17_rx1 <- all_mc_01to17_rx %>% 
  select(-id...3,-id...5,-id...7,-id...9)
bb0117_2 <- merge(bb0117_1,all_mc_01to17_rx1,by.x="id",by.y = "id...1")




# bb0117_3 <- bb0117_2 %>% 
#   mutate(m_psy=if_else(Reference.Date.<DOB,1,0),
#          m_psy=if_else(is.na(m_psy),0,m_psy)) %>% 
#   select(Baby.s.Reference.Key.,m_psy)
#   
# 
# bb0117_2 <- merge(bb0117,bb0117_1 %>% mutate(m_psy=ifelse(is.na(m_psy),0,m_psy)),by="Baby.s.Reference.Key.") 



#smoke and alcohol data
#combine social nursing data
# path <- "M:/Cohort Raw Data (do not edit)/DIAMOND/2.convert_update2023/2.mother/5.social nursing/"
# 
# filenames_list <- list.files(path=path, pattern="*.xlsx",full.names=TRUE)
# 
# All <- lapply(filenames_list,function(filename){
#   print(paste("Merging",filename,sep = " "))
#   read_xlsx(filename,sheet = "Data")
# })
# 
# mm_sn_01to23 <- do.call(rbind.data.frame, All)
# colnames(mm_sn_01to23) <- make.names(colnames(mm_sn_01to23))
# length(unique(mm_sn_01to23$Reference.Key.))#57632
# saveRDS(mm_sn_01to23,"F:/data_no_share_20200506/17.relative age/mm_sn_01to23.rds")

#combine dx and sn together
#find out somkers and ex-smokers from social nursing form
mm_sn_01to23 <- readRDS("E:/data_no_share_20200506/17.relative age/mm_sn_01to23.rds")
mm_social_nursing_s <- mm_sn_01to23 %>% 
  filter(PAS..Smoking.status.=="Ex-smoker"|PAS..Smoking.status.=="Smoker") %>% 
  select(Reference.Key.,PAS..Created.Date..yyyy.mm.dd..)

bb0117_3 <- bb0117_2 %>% 
  mutate(smoke_sn=ifelse(Reference.Key.%in%mm_social_nursing_s$Reference.Key.,1,0)) %>% 
  mutate(smoke=ifelse(smoke_sn+somke_dx==0,0,1)) %>% 
  select(-somke_dx,-smoke_sn)


mm_social_nursing_d <- mm_sn_01to23 %>% 
  filter(PAS..Alcohol.use.status.=="Ex-drinker"|PAS..Alcohol.use.status.=="Drinker") %>% 
  select(Reference.Key.,PAS..Created.Date..yyyy.mm.dd..)

bb0117_4 <- bb0117_3 %>% 
  mutate(drink_sn=ifelse(Reference.Key.%in%mm_social_nursing_d$Reference.Key.,1,0)) %>% 
  mutate(drink=ifelse(drink_sn+alcohol_dx==0,0,1)) %>% 
  select(-drink_sn,-alcohol_dx)


# path <- "M:/Cohort Raw Data (do not edit)/DIAMOND/2.convert_update2023/3.child/1.dx/"
# 
# filenames_list <- list.files(path=path, pattern="*.xlsx",full.names=TRUE)
# 
# All <- lapply(filenames_list,function(filename){
#   print(paste("Merging",filename,sep = " "))
#   read_xlsx(filename,sheet = "Data")
# })
# 
# bb_dx <- do.call(rbind.data.frame, All)
# colnames(bb_dx) <- make.names(colnames(bb_dx)) #708020
# saveRDS(bb_dx,"M:/Cohort Raw Data (do not edit)/DIAMOND/3.combined_2023/bb_dx.rds")

# bb_dx <- readRDS("M:/Cohort Raw Data (do not edit)/DIAMOND/3.combined_2023/bb_dx.rds")
# dx_adhd <- bb_dx %>% 
#   filter(grepl("^314",All.Diagnosis.Code..ICD9..)==T) %>% 
#   mutate(adhd_date=as.Date(Reference.Date.)) %>% 
#   select(Reference.Key.,adhd_date)
# length(unique(dx_adhd$Reference.Key.))

# path <- "M:/Cohort Raw Data (do not edit)/DIAMOND/2.convert_update2023/3.child/2.rx/"
# 
# filenames_list <- list.files(path=path, pattern="*.xlsx",full.names=TRUE)
# 
# All <- pblapply(filenames_list,function(filename){
#   read_xlsx(filename,sheet = "Data")
# })
# 
# All1 <- lapply(All, function(x) x[c('Reference Key\n','Dispensing Date (yyyy-mm-dd)\n','Prescription Start Date\n','Prescription End Date\n','Therapeutic Classification (BNF, Principal)\n','Drug Name\n')])
# bb_rx <- do.call(rbind.data.frame, All1)
# colnames(bb_rx) <- make.names(colnames(bb_rx)) #708020
# saveRDS(bb_rx,"M:/Cohort Raw Data (do not edit)/DIAMOND/3.combined_2023/bb_rx.rds")



bb_rx <- readRDS("E:/data_no_share_20200506/17.relative age/bb_rx.rds")
rx_adhd <- bb_rx %>% 
  mutate(rxst=if_else(is.na(Prescription.Start.Date.),
                      as.Date(Dispensing.Date..yyyy.mm.dd..),
                      as.Date(Prescription.Start.Date.))) %>% 
  filter(grepl("^4.4",Therapeutic.Classification..BNF..Principal..)==T) %>% 
  mutate(adhd_date=rxst) %>% 
  select(Reference.Key.,adhd_date)

dx_rx_adhd <- rbind(rx_adhd) %>% 
  arrange(Reference.Key.,adhd_date) %>% 
  filter(duplicated(Reference.Key.)==F)





#Analysis 3----
final1 <- merge(bb0117_4,dx_rx_adhd,by.x = "Baby.s.Reference.Key.",by.y = "Reference.Key.",all.x = T) %>% 
  filter(adhd_date<=age13,
         adhd_date>=age6,
         !is.na(Sex.)) %>% 
  filter(is.na(Date.of.Registered.Death.)|Date.of.Registered.Death.>age13)#11750

exp_mph_bb <- rx_adhd %>% 
  mutate(Reference.Key.=as.numeric(Reference.Key.)) %>% 
  select(Reference.Key.,adhd_date) %>% 
  distinct(Reference.Key.,adhd_date)

final2 <- merge(final1 %>% select(-adhd_date),
                exp_mph_bb,by.x = "Baby.s.Reference.Key.",by.y = "Reference.Key.",all.x = T)%>% 
  mutate(event=if_else(adhd_date>=age13&adhd_date<=age18,1,0)) %>%
  mutate(event=if_else(is.na(event),0,event)) %>% 
  group_by(Baby.s.Reference.Key.) %>% 
  arrange(Baby.s.Reference.Key.,-event,adhd_date) %>% 
  filter(duplicated(Baby.s.Reference.Key.)==F,
         !is.na(Sex.)) %>% 
  mutate(edate=pmin(age18-1,
                    Date.of.Registered.Death.,
                    ymd('2023-12-31'),
                    na.rm = TRUE)) %>% 
  mutate(fu_days=ifelse(event==1,
                        as.numeric(adhd_date-age13+1),
                        as.numeric(edate-age13+1)),
         birth_mn=month(Date.of.Birth..yyyy.mm.dd..),
         birth_yr=year(Date.of.Birth..yyyy.mm.dd..))
length(unique(final2$Baby.s.Reference.Key.))

dat <- final2 %>% 
  filter(birth_mn==12|birth_mn==11|birth_mn==1|birth_mn==2) %>%
  mutate(exp=ifelse(birth_mn==1|birth_mn==2,0,1))

py <- dat %>% 
  group_by(exp) %>% 
  mutate(indiv_sum=length(Baby.s.Reference.Key.),
         event_sum=sum(event),
         py_sum=sum(fu_days)/365.25) %>% 
  filter(duplicated(exp)==F) %>%
  select(exp,indiv_sum,event_sum,py_sum) %>% 
  mutate(inci=event_sum/indiv_sum*100,
         ir=event_sum/py_sum*1000)
table(dat$exp,dat$event)

table(dat$exp)
summary(coxph(Surv(fu_days, event) ~ exp+Sex.+as.factor(birth_yr)+lb+preterm, data =  dat))
# ggsurvplot(
#   fit = survfit(Surv(fu_days/30, event) ~ exp, data =  dat), 
#   fun = "cumhaz",
#   xlab = "Months since age 6", 
#   ylab = "Cumulative hazard of ADHD",
#   ggtheme = theme_classic2(base_size=20)
# )




#cox regression
#crude
result.cox1 <- coxph(Surv(fu_days, event) ~ exp, 
                     data =dat)
summary(result.cox1)
#adjusted
result.cox1 <- coxph(Surv(fu_days, event) ~ exp+Sex.+as.factor(birth_yr)+lb+preterm+Baby.s.Info..With.Birth.Trauma.mentioned..Y.N..+as.factor(apgar)+as.factor(ses)+as.factor(d_mode)+m_age+as.factor(parity)+adhd_asd+anxiety+bp+depression+epilepsy+personality+scz+stimulants+antidepressants+antiepileptics+antipsychotics+sedatives+smoke+drink, 
                     data =dat)
summary(result.cox1)




### PDC curve since medication initiation by year
library(dplyr)
library(lubridate)
library(ggplot2)
library(scales)
library(pbapply)
library(lme4)
library(lmerTest)   # p-values for lmer fixed effects
library(emmeans)    # slope comparison between groups

K_YEARS <- 23        # number of years since initiation to evaluate

## ---- 1. Cohort (from your analysis) ----
dat_id <- dat %>%
  transmute(id    = as.character(Baby.s.Reference.Key.),
            exp   = factor(exp, levels = c(0, 1),
                           labels = c("Jan-Feb births (ref)", "Nov-Dec births")),
            age6, age13, edate)

cohort_ids <- dat_id$id

## ---- 2. Stimulant (BNF 4.4) dispensing records for the cohort ----
stim_fill <- bb_rx %>%
  filter(grepl("^4.4", Therapeutic.Classification..BNF..Principal..)) %>%
  transmute(id         = as.character(Reference.Key.),
            fill_date  = as.Date(Dispensing.Date..yyyy.mm.dd..),
            rx_start   = as.Date(Prescription.Start.Date.),
            rx_end     = as.Date(Prescription.End.Date.)) %>%
  unique() %>% 
  filter(!is.na(fill_date), id %in% cohort_ids) %>%
  mutate(days_supply = if_else(!is.na(rx_start) & !is.na(rx_end) & rx_end >= rx_start,
                               as.numeric(rx_end - rx_start) + 1, 30),
         days_supply = pmin(days_supply, 365))

## ---- 3. Index date = first stimulant fill in childhood (age 6 to 13) ----
index_df <- stim_fill %>%
  mutate(start_dt = if_else(is.na(rx_start), fill_date, rx_start)) %>%
  inner_join(dat_id, by = "id") %>%
  filter(start_dt >= age6, start_dt <= age13) %>%
  group_by(id) %>%
  summarise(index_date = min(start_dt), .groups = "drop")

## ---- 4. Fills on or after index, with exposure group and follow-up end ----
fills <- stim_fill %>%
  inner_join(index_df, by = "id") %>%
  filter(fill_date >= index_date) %>%
  inner_join(dat_id %>% select(id, exp, edate), by = "id")



# Build non-overlapping covered intervals (carry-over applied)
build_intervals <- function(fill_date, days_supply) {
  o <- order(fill_date)
  s <- as.numeric(fill_date[o])
  d <- days_supply[o]
  e <- numeric(length(s))
  prev_end <- -Inf
  for (i in seq_along(s)) {
    s[i]     <- max(s[i], prev_end + 1)   # start after previous supply ends
    e[i]     <- s[i] + d[i] - 1
    prev_end <- e[i]
  }
  data.frame(start = s, end = e)
}

# PDC for one child, year by year since index date
pdc_one_child <- function(f, K = K_YEARS) {
  idx   <- as.numeric(f$index_date[1])
  edend <- as.numeric(f$edate[1])
  iv    <- build_intervals(f$fill_date, f$days_supply)
  
  out <- lapply(seq_len(K), function(k) {
    ws <- idx + 365 * (k - 1)
    we <- ws + 364
    if (we > edend) return(NULL)                 # require a full year of follow-up
    covered <- sum(pmax(0, pmin(iv$end, we) - pmax(iv$start, ws) + 1))
    data.frame(id = f$id[1], exp = f$exp[1], year = k,
               covered_days = covered, pdc = covered / 365)
  })
  bind_rows(out)
}

pdc_list <- pblapply(split(fills, fills$id), pdc_one_child, K = K_YEARS)
pdc_df   <- bind_rows(pdc_list) %>%
  mutate(year_c = year - 1,        # 0-based year for slope interpretation
         id     = factor(id))

## ---- 5. Summary by group and year ----
pdc_summary <- pdc_df %>%
  group_by(exp, year) %>%
  summarise(n          = n(),
            mean_pdc   = mean(pdc),
            sd_pdc     = sd(pdc),
            median_pdc = median(pdc),
            prop_pdc80 = mean(pdc >= 0.8),
            .groups    = "drop") %>%
  mutate(se      = sd_pdc / sqrt(n),
         ci_low  = pmax(0, mean_pdc - qt(0.975, n - 1) * se),
         ci_high = pmin(1, mean_pdc + qt(0.975, n - 1) * se))

print(pdc_summary, n = Inf)




p_pdc <- ggplot(pdc_summary %>% filter(year<12),
                aes(x = year, y = mean_pdc, colour = exp, fill = exp, group = exp)) +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = 1:K_YEARS, labels = paste("Year", 1:K_YEARS)) +
  scale_y_continuous(limits = c(0, 1), labels = percent) +
  labs(title  = "Annual PDC since childhood stimulant initiation",
       x      = "Years since initiation",
       y      = "Mean PDC (95% CI)",
       colour = "Birth-month group",
       fill   = "Birth-month group") +
  theme_classic(base_size = 13) +
  theme(legend.position = "bottom")

print(p_pdc)
ggsave("PDC_by_year_exp.png", p_pdc, width = 8, height = 5, dpi = 300)





## (a) Primary: linear trend with group x time interaction
m_lin <- lmer(pdc ~ exp * year_c + (1 | id), data = pdc_df)
coef_tab <- summary(m_lin)$coefficients
print(coef_tab)

int_row <- grep(":year_c", rownames(coef_tab), value = TRUE)
p_trend_diff <- coef_tab[int_row, "Pr(>|t|)"]
cat("P value for difference in PDC trends (interaction):",
    format.pval(p_trend_diff, digits = 3), "\n")

# Slope within each group and the difference in slopes
emtrends(m_lin, pairwise ~ exp, var = "year_c")

## (b) Global test: does the trajectory shape differ (no linearity assumed)?
m_red  <- lmer(pdc ~ exp + factor(year) + (1 | id), data = pdc_df, REML = FALSE)
m_full <- lmer(pdc ~ exp * factor(year) + (1 | id), data = pdc_df, REML = FALSE)
lrt <- anova(m_red, m_full)
print(lrt)
cat("LRT P value (different trajectory shape):",
    format.pval(lrt$`Pr(>Chisq)`[2], digits = 3), "\n")

## (c) Year-by-year group comparison (Welch t-test, Holm-adjusted)
yr_tests <- pdc_df %>%
  group_by(year) %>%
  filter(year<12) %>% 
  summarise(mean_diff = diff(tapply(pdc, exp, mean)),   # Nov-Dec minus Jan-Feb
            p_raw     = t.test(pdc ~ exp)$p.value,
            .groups   = "drop") %>%
  mutate(p_holm = p.adjust(p_raw, method = "holm"))
print(yr_tests)





pdc_median_summary <- pdc_df %>%
  group_by(exp, year) %>%
  summarise(n          = n(),
            median_pdc = median(pdc),
            q25        = quantile(pdc, 0.25),
            q75        = quantile(pdc, 0.75),
            .groups    = "drop")

print(pdc_median_summary, n = Inf)



p_pdc_median <- ggplot(pdc_median_summary,
                       aes(x = year, y = median_pdc,
                           colour = exp, fill = exp, group = exp)) +
  geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = 1:K_YEARS, labels = paste("Year", 1:K_YEARS)) +
  scale_y_continuous(limits = c(0, 1), labels = percent) +
  labs(title  = "Annual PDC since childhood stimulant initiation",
       x      = "Years since initiation",
       y      = "Median PDC (IQR)",
       colour = "Birth-month group",
       fill   = "Birth-month group") +
  theme_classic(base_size = 13) +
  theme(legend.position = "bottom")

print(p_pdc_median)
ggsave("PDC_median_IQR_by_year_exp.png", p_pdc_median, width = 8, height = 5, dpi = 300)

