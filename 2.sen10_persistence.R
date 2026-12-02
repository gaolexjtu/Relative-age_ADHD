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



final1 <- merge(bb0117_4,dx_rx_adhd,by.x = "Baby.s.Reference.Key.",by.y = "Reference.Key.",all.x = T) %>% 
  filter(is.na(adhd_date)|adhd_date>=age6) %>% #228028
  mutate(edate=pmin(age18-1,
                    Date.of.Registered.Death.,
                    ymd('2023-12-31'),
                    na.rm = TRUE)) %>% 
  # filter(edate>=age6) %>% 
  mutate(birth_mn=month(Date.of.Birth..yyyy.mm.dd..),
         birth_yr=year(Date.of.Birth..yyyy.mm.dd..))#229341
length(unique(final1$Baby.s.Reference.Key.))
table(final1$birth_mn)




library(dplyr)
library(lubridate)

GAP_DAYS       <- 90   # 停药阈值（天）
DEFAULT_SUPPLY <- 30   # 缺失处方结束日时的默认供药天数

## 1. 队列基础信息：每个孩子一行
base_id <- final1 %>%
  distinct(Baby.s.Reference.Key., .keep_all = TRUE) %>%
  transmute(rk = as.character(Baby.s.Reference.Key.), age6, age13, edate)

## 2. 兴奋剂（BNF 4.4）处方，每条处方一行
rx_stim <- bb_rx %>%
  filter(grepl("^4\\.4", Therapeutic.Classification..BNF..Principal..)) %>%
  transmute(rk       = as.character(Reference.Key.),
            fill_dt  = as.Date(Dispensing.Date..yyyy.mm.dd..),
            rx_start = as.Date(Prescription.Start.Date.),
            rx_end   = as.Date(Prescription.End.Date.)) %>%
  mutate(start_dt = coalesce(rx_start, fill_dt)) %>%
  filter(!is.na(start_dt)) %>%
  mutate(end_dt = if_else(!is.na(rx_end) & rx_end >= start_dt,
                          rx_end,
                          start_dt + DEFAULT_SUPPLY - 1)) %>%
  inner_join(base_id, by = "rk")

## 3. index date：6 至 12 岁之间（不含 13 岁当天）的首次用药
index_df <- rx_stim %>%
  filter(start_dt >= age6, start_dt < age13) %>%
  group_by(rk) %>%
  summarise(index_date = min(start_dt), .groups = "drop") %>%
  inner_join(base_id, by = "rk") %>%
  filter(edate >= age13)

## 4. 13 岁及之后的有效处方，并计算相邻处方间隔
rx_fu <- rx_stim %>%
  semi_join(index_df, by = "rk") %>%
  filter(end_dt >= age13,                       # 结束日不早于 13 岁，即有效处方
         start_dt <= edate) %>%
  arrange(rk, start_dt, end_dt) %>%
  group_by(rk) %>%
  mutate(cum_end      = cummax(as.numeric(end_dt)),          # 截至当前已覆盖的最后一天
         prev_cum_end = coalesce(lag(cum_end),               # 第一条记录：若13岁时无有效处方，
                                 as.numeric(age13) - 1),     # 则从13岁当天起算间隔
         gap_days     = as.numeric(start_dt) - prev_cum_end) %>%
  ungroup()

## 5. 每个孩子第一次超过 90 天的间隔（停药须发生在随访期内）
first_gap <- rx_fu %>%
  filter(gap_days > GAP_DAYS,
         prev_cum_end < as.numeric(edate)) %>%
  group_by(rk) %>%
  slice_min(start_dt, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(rk,
            gap_disc_date = as.Date(pmax(prev_cum_end, as.numeric(age13)),
                                    origin = "1970-01-01"),
            next_rx_date  = start_dt,
            gap_days)

## 6. 合并并生成停药事件与随访时间
disc_fu <- index_df %>%
  mutate(has_rx_fu = rk %in% rx_fu$rk) %>%
  left_join(first_gap, by = "rk") %>%
  mutate(disc_event = case_when(!has_rx_fu            ~ 1L,
                                !is.na(gap_disc_date) ~ 1L,
                                TRUE                  ~ 0L),
         disc_date  = case_when(!has_rx_fu            ~ age13,
                                !is.na(gap_disc_date) ~ gap_disc_date,
                                TRUE                  ~ as.Date(NA)),
         end_date   = if_else(disc_event == 1, disc_date, edate),
         fu_days    = as.numeric(end_date - age13) + 1)

## 7. 检查
table(disc_fu$disc_event, useNA = "ifany")
summary(disc_fu$fu_days)
sum(disc_fu$disc_event == 1 & disc_fu$disc_date == disc_fu$age13)   # 13 岁时即判为停药的人数
summary(disc_fu$gap_days)  


df <- merge(final1,disc_fu,by.x="Baby.s.Reference.Key.",by.y="rk",all.y = T) %>%
  # filter(month(DOB1)!=12|day(DOB1)!=31) %>% 
  mutate(month=month(DOB1),
         year=year(DOB1),
         cutoff=as.Date(paste0(year,"-01-01")),
         d_mode1=ifelse(d_mode=="Caesarean section",1,0),
         cutoff_nex=as.Date(paste0(year+1,"-01-01")),
         event=disc_event) %>% 
  mutate(
    x = case_when(
      month <= 6  ~ 1,
      month >6  ~ 0
    )
  ) %>% 
  # filter(year>=2004) %>% 
  mutate(x_day=ifelse(x==1,as.numeric(DOB-cutoff)+1,as.numeric(DOB-cutoff_nex))) %>% 
  select(x_day,event,Sex.,birth_yr,lb,preterm,Baby.s.Info..With.Birth.Trauma.mentioned..Y.N..,apgar,
         ses,d_mode,m_age,parity,adhd_asd,anxiety,bp,depression,epilepsy,personality,scz,stimulants,antidepressants,
         antiepileptics,antipsychotics,sedatives,smoke,drink) %>% 
  mutate(sex=ifelse(Sex.=="F",0,1),
         trauma=ifelse(Baby.s.Info..With.Birth.Trauma.mentioned..Y.N..=="Yes",1,0))

library(fastDummies)

df1 <- df %>% 
  dummy_cols(select_columns =c("apgar","ses","d_mode","parity"), 
             remove_first_dummy = TRUE)
colnames(df1) <- make.names(colnames(df1))
names(df1)
covs_matrix <- with(df1, cbind(sex,     
                               birth_yr,      
                               lb,   
                               preterm,
                               trauma,
                               m_age,
                               adhd_asd,
                               anxiety,
                               bp,
                               depression,
                               epilepsy,
                               personality,
                               scz,
                               stimulants,
                               antidepressants,
                               antiepileptics,
                               antipsychotics,
                               sedatives,
                               smoke,
                               drink,
                               apgar_moderately.abnormal,
                               apgar_illness,
                               apgar_missing,
                               ses_Midium2,
                               ses_Midium1,
                               ses_HIGH,
                               d_mode_NSD,
                               d_mode_V.E,
                               d_mode_CS,
                               d_mode_Forceps,
                               d_mode_Other,
                               parity_1,
                               parity_2,
                               parity_3,
                               parity_4,
                               parity_5
))

temp_df <- df1[, c("event", "sex", "birth_yr", "lb", "preterm",  
                   "m_age", "adhd_asd", "anxiety", "bp", "depression", 
                   "epilepsy", "personality", "scz", "stimulants", 
                   "antidepressants", "antiepileptics", "antipsychotics", 
                   "sedatives", "smoke", "drink", "apgar_moderately.abnormal", 
                   "apgar_illness", "apgar_missing", "ses_Midium2", 
                   "ses_Midium1", "ses_HIGH", "d_mode_NSD", "d_mode_V.E", 
                   "d_mode_CS", "d_mode_Forceps", "d_mode_Other", 
                   "parity_1", "parity_2", "parity_3", "parity_4", "parity_5")]

temp_df_complete <- na.omit(temp_df)
lm_full <- lm(event ~ ., data = temp_df_complete)

# if (!require(car)) install.packages("car")
# library(car)
# alias(lm_full)
# summary(lm_full)$aliased
# vif_values <- vif(lm_full)
# 
# high_vif <- names(vif_values)[vif_values > 5]
# print(high_vif)

library(rdrobust)
rd_out <- rdrobust(y = df1$event, x = df1$x_day, c = 0,p = 1)
summary(rd_out)

rd_out <- rdrobust(y = df1$event, x = df1$x_day, c = 0,p = 1,covs = covs_matrix)
summary(rd_out)



dat <- merge(final1,disc_fu,by.x="Baby.s.Reference.Key.",by.y="rk",all.y = T) %>% 
  mutate(month=month(DOB1),
         year=year(DOB1),
         cutoff=as.Date(paste0(year,"-01-01")),
         d_mode1=ifelse(d_mode=="Caesarean section",1,0),
         cutoff_nex=as.Date(paste0(year+1,"-01-01")),
         event=disc_event) %>% 
  filter(birth_mn==12|birth_mn==11|birth_mn==1|birth_mn==2) %>%
  mutate(exp=ifelse(birth_mn==1|birth_mn==2,0,1))
table(dat$exp)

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

#cox regression
#crude
result.cox1 <- coxph(Surv(fu_days, event) ~ exp, 
                     data =dat)
summary(result.cox1)
#adjusted
result.cox1 <- coxph(Surv(fu_days, event) ~ exp+Sex.+strata(birth_yr)+lb+preterm+Baby.s.Info..With.Birth.Trauma.mentioned..Y.N..+as.factor(apgar)+as.factor(ses)+as.factor(d_mode)+m_age+as.factor(parity)+adhd_asd+anxiety+bp+depression+epilepsy+personality+scz+stimulants+antidepressants+antiepileptics+antipsychotics+sedatives+smoke+drink,  
                     data =dat)
summary(result.cox1)



