#########################################SATNA SOLAR PANEL ANALYSIS######################################################################
##########################################LANGUAGE: R, SOFTWARE: R Studio###############################################################
install.packages("tidyverse")
install.packages("nasapower")
install.packages("fixest")
install.packages("solaR")
library(tidyverse)
library(nasapower)
library(fixest)
library(Metrics)
library(solaR)
####################################################GLOBAL HORIZONTAL IRRADIANCE EXTRACTION#################################################
GHI_DATA1=get_power(community = "re",
                   temporal_api = "hourly",
                   lonlat =c(80.86,24.56),
                   dates=c("2024-06-01","2026-05-31"),
                   pars = "ALLSKY_SFC_SW_DWN")
####################################################SATNA TEMPERATURE EXTRACTION##############################################################
Satna_Temp_HO=get_power(community = "re",
                           temporal_api = "hourly",
                           lonlat =c(80.86,24.56),
                           dates=c("2024-06-01","2026-05-31"),
                           pars = "T2m")
HOURLY_SATNA=seq(from=as.POSIXct("2024-06-01 00:00:00",tz="UTC"),
                 to=as.POSIXct("2026-05-31 23:00:00",tz="UTC"),
                 by="hour")
meteo_data=zoo(data.frame(G0=GHI_DATA1$ALLSKY_SFC_SW_DWN,Ta=Satna_Temp_HO$T2M),order.by = HOURLY_SATNA)
################################################PLANE OF ARRAY IRRADIANCE TRANSPOSITION###################################################
poa_ho=calcGef(lat=24.56,modeTrk = "fixed",modeRad = "bdI",dataRad = meteo_data,
               sample = "hour",keep.night = TRUE,
               beta = 12,alfa = 0)
hourly_poa=poa_ho@GefI
hourly_df=as.data.frame(hourly_poa)
master_panel=data.frame(Time=HOURLY_SATNA,
                        Ta=Satna_Temp_HO$T2M,
                        Gef=hourly_df$Gef)
master_panel_long=master_panel%>%mutate(Time=as.POSIXct(Time, format="%Y-%m-%d %H"))
master_panel_long=master_panel_long%>%mutate(YY=year(Time),
                                             MM=month(Time),
                                             DD=day(Time),
                                             HH=hour(Time))
################################################################CELL TEMPERATURE ESTIMATION###############################################
master_panel_long=master_panel_long%>%mutate(Tcell=Ta+(Gef/800)*(45-20))
master_panel_long=master_panel_long%>%mutate(Tcell=case_when(Gef==0~NA_real_,
                                                             Gef>0~Tcell)
                                             )
#############################################################NOCT BASED DERATING###########################################################
master_panel_long=master_panel_long%>%mutate(d_factor=1-((Tcell-25)*0.0035))
master_panel_long=master_panel_long%>%mutate(PSH_H=(Gef/1000)*d_factor)
#####################################################SOLAR FACTOR FOR MONTH################################################################
monthlymaster=master_panel_long%>%group_by(YY,MM)%>%summarise(PSH_M=sum(PSH_H,na.rm = TRUE))
monthlymaster$month=seq(from=as.Date("2024-06-01"),to=as.Date("2026-05-01"),by="month")
monthlymaster=monthlymaster%>%mutate(month=format(month,"%d-%m-%Y"))
###################################################EXTRACTION OF SATNA SOLAR PANEL DATASET################################################
SATNASOLAR=read.csv("paste file path here")   #paste file path here
SATNASOLAR=SATNASOLAR%>%filter(!HouseholdID %in% c("HH_97","HH_98","HH_99"))%>%drop_na(Import,Export,Solar_Capacity_kw)
###################################################INTEGRATING POA AND TEMPERATURE WITH SATNA PANEL DATASET###############################
SATNASOLAR=SATNASOLAR%>%left_join(monthlymaster,by="month")
SATNASOLAR=SATNASOLAR%>%mutate(grossgen=(PSH_M*Solar_Capacity_kw)*0.88)     ###grossgen= gross generation
SATNASOLAR=SATNASOLAR%>%mutate(SelfCon=grossgen-Export,
                               SSR=SelfCon/(SelfCon+Import),                 #SSR= SELF-SUFFICIENCY RATIO
                               EDR=Export/(SelfCon+Import),                  #EDR= EXPORT-TO-DEMAND RATIO
                               GDR=Import/(SelfCon+Import))                  #GDR= GRID DEPENDENCT RATIO
################################################COOLING DEGREE DAYS####################################################################
satna_temp_CDD=Satna_Temp_HO%>%group_by(YEAR,MO,DY)%>%summarise(T_BASE=(max(T2M)+min(T2M))/2,
                                                           CDD=pmax(0,T_BASE-24))
satna_temp_CDD1=satna_temp_CDD%>%group_by(YEAR,MO)%>%summarise(CDD_M=sum(CDD))
satna_temp_CDD1$month=seq(from=as.Date("2024-06-01"),to=as.Date("2026-05-01"),by="month")
satna_temp_CDD1=satna_temp_CDD1%>%mutate(month=format(month,"%d-%m-%Y"))
SATNASOLAR=SATNASOLAR%>%left_join(satna_temp_CDD1, by="month")
satna_temp_HDD=Satna_Temp_HO%>%group_by(YEAR,MO,DY)%>%summarise(T_BASE=(max(T2M)+min(T2M))/2,
                                                             HDD=pmax(0,18-T_BASE))
satna_temp_HDD1=satna_temp_HDD%>%group_by(YEAR,MO)%>%summarise(HDD_M=sum(HDD))
satna_temp_HDD1$month=seq(from=as.Date("2024-06-01"),to=as.Date("2026-05-01"),by="month")
satna_temp_HDD1=satna_temp_HDD1%>%mutate(month=format(month,"%d-%m-%Y"))
SATNASOLAR=SATNASOLAR%>%left_join(satna_temp_HDD1, by="month")
SATNASOLAR=SATNASOLAR%>%mutate(CO2save=(SelfCon+Export)*0.675,  
                               CO2emitt=Import*0.675,
                               NCE=(CO2emitt-CO2save),
                               PEDR=EDR*100,
                               PGDR=GDR*100,
                               PSSR=SSR*100)
####################AGGREGATE SELF SUFFICIENCY RATIO############################################################################################
sum(SATNASOLAR$SelfCon)/(sum(SATNASOLAR$SelfCon)+sum(SATNASOLAR$Import))*100
###################################################AGGREGATE EDR############################################################################
sum(SATNASOLAR$Export)/(sum(SATNASOLAR$SelfCon)+sum(SATNASOLAR$Import))*100
####################################################AGGREGATE  GROSS DEPENDENCY RATIO############################################################
sum(SATNASOLAR$Import)/(sum(SATNASOLAR$SelfCon)+sum(SATNASOLAR$Import))*100
###################################################ADJUSTED SUBSIDY COST OF CARBON ABATEMENT#####################################################
ASSC=SATNASOLAR%>%group_by(HouseholdID,Solar_Capacity_kw)%>%summarise(CO2s=mean(CO2save,na.rm=TRUE))%>%mutate(subsidy=case_when(Solar_Capacity_kw>=1 & Solar_Capacity_kw<2~30000,
                                                                                                                                   Solar_Capacity_kw>=2 & Solar_Capacity_kw<3~60000,
                                                                                                                                   Solar_Capacity_kw>=3~78000))

ASSC=ASSC%>%mutate(ASCCA=(subsidy/sum((CO2s*12)*(1-0.006)^(1:20)))*1000)
########################################################OVERALL MEAN OF ADJUSTED SUBSIDY COST OF CARBON ABATEMENT######################################
mASSC=mean(ASSC$ASCCA)
###########################################################ECONOMETRIC INVESTIGATION#########################################################
selfc_CDD=feols(SelfCon~CDD_M|HouseholdID,data = SATNASOLAR,panel.id = ~HouseholdID+month)
imp_CDD=feols(Import~CDD_M|HouseholdID,data = SATNASOLAR,panel.id = ~HouseholdID+month)
nce_modelCDD=feols(NCE~CDD_M|HouseholdID,data = SATNASOLAR,panel.id = ~HouseholdID+month) 
etable(selfc_CDD,imp_CDD,nce_modelCDD,vcov="dk")
SATNA_data3=SATNASOLAR%>%mutate(MONTH1=as.Date(month,format= "%d-%m-%Y"))%>%filter(PGDR>0,PGDR<100)
SATNA_data4=SATNA_data3%>%filter(PEDR>0,PEDR<100)
SATNA_data5=SATNA_data4%>%filter(PSSR>0,PSSR<100)
GDRplot1=SATNA_data5%>%mutate(month1=as.Date(month, format="%Y-%m"))%>%group_by(month)%>%summarise(meanPGDR=mean(PGDR))
GDRplot1=GDRplot1%>%mutate(MONTH1=as.Date(month,format= "%d-%m-%Y"))
EDRplot2=SATNA_data5%>%mutate(month1=as.Date(month, format="%Y-%m"))%>%group_by(month)%>%summarise(meanPEDR=mean(PEDR))
EDRplot2=EDRplot2%>%mutate(MONTH1=as.Date(month,format= "%d-%m-%Y"))
SSRplot3=SATNA_data5%>%mutate(month1=as.Date(month, format="%Y-%m"))%>%group_by(month)%>%summarise(meanPSSR=mean(PSSR))
SSRplot3=SSRplot3%>%mutate(MONTH1=as.Date(month,format= "%d-%m-%Y"))
NCEplot4=SATNA_data5%>%mutate(month1=as.Date(month, format="%Y-%m"))%>%group_by(month)%>%summarise(meanNCE=mean(NCE))
NCEplot4=NCEplot4%>%mutate(MONTH1=as.Date(month,format= "%d-%m-%Y"))
mixplot5=SATNA_data5%>%mutate(month1=as.Date(month, format="%Y-%m"))%>%group_by(month)%>%summarise(meanPSSR=mean(PSSR),meanPEDR=mean(PEDR),meanPGDR=mean(PGDR))
mixplot5=mixplot5%>%mutate(MONTH1=as.Date(month,format= "%d-%m-%Y"))
mixlong_plot=mixplot5%>%pivot_longer(cols = c(meanPSSR,meanPGDR,meanPEDR),
                                      names_to = "RATIO",
                                      values_to = "score")
###############################################################figure 4#####################################################################
mixplot=ggplot(data = mixlong_plot,aes(x=MONTH1,y=score, color= RATIO,linetype = RATIO))+
  geom_point(color="black")+
  geom_line(linewidth = 0.8)+
  scale_colour_brewer(palette = "Dark2",name = "RATIO",
                      labels=c("meanPSSR"="SSR","meanPGDR"="GDR","meanPEDR"="EDR"))+
  scale_linetype_manual(values = c("meanPSSR"="longdash","meanPGDR"="dotted","meanPEDR"="solid"),
                        labels = c("meanPSSR"="SSR","meanPGDR"="GDR","meanPEDR"="EDR"))+
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 months")+
  labs(
    title = "SSR,GDR & EDR",
    x= "months",
    y= "(%) percentage"
  )+
  theme_classic()
##########################################################################fig1 panel (a)######################################################
plotGDR=ggplot(data=GDRplot1, aes(x=MONTH1,y=meanPGDR))+
  geom_point(color="black")+
  geom_line()+
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 months")+
  labs(
    title = "(a) GRID DEPENDENCY RATIO (GDR)",
    x= "months",
    y= "(%) percentage"
  )+
  theme_classic()
########################################################################fig1 panel (b)######################################################
plotEDR=ggplot(data = EDRplot2, aes(x=MONTH1,y=meanPEDR))+
  geom_point(color="black")+
  geom_line()+
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 months")+
  labs(
    title = "(b) EXPORT-TO-DEMAND RATIO (EDR)",
    x= "months",
    y= "(%) percentage")+
  theme_classic()
###############################################################fig1 panel (c)######################################################################
plotSSR=ggplot(data = SSRplot3, aes(x=MONTH1,y=meanPSSR))+
  geom_point(color="black")+
  geom_line()+
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 months")+
  labs(
    title = " (c) SELF SUFFICIENCY RATIO (SSR)",
    x= "months",
    y= "(%) percentage")+
  theme_classic()
########################################################fig3 panel (a)#########################################################################
plotNCE=ggplot(data = NCEplot4, aes(x=MONTH1,y=meanNCE))+
  geom_point(color="black")+
  geom_line()+
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 months")+
  labs(
    title = " (a) Net Carbon emission (NCE)",
    x= "months",
    y= "Carbon Saved (Per KG)"
  )+
  theme_classic()
##########################################################fig2 panel (a)######################################################################
scGDR=ggplot(data = SATNA_data5, aes(x=MONTH1,y=PGDR))+
  geom_jitter(width = 0.5, height=0, alpha=0.2,color="grey30")+
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 months")+
  geom_smooth(aes(group = 1), method = "gam", color="red")+
  labs(
    title = "(a) GRID DEPENDENCY RATIO(GDR)",
    x= "months",
    y= "(%) percentage"
  )+
  theme_classic()
#######################################################fig2 panel (b)############################################################################
scEDR=ggplot(data = SATNA_data5, aes(x=MONTH1,y=PEDR))+
  geom_jitter(width = 0.5, height=0, alpha=0.2,color="grey30")+
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 months")+
  geom_smooth(aes(group = 1), method = "gam", color="red")+
  labs(
    title = "(b) EXPORT-TO-DEMAND RATIO(EDR)",
    x= "months",
    y= "(%) percentage")+
  theme_classic()
###################################################fig2 panel (c)#################################################################################
scSSR=ggplot(data = SATNA_data5, aes(x=MONTH1,y=PSSR))+
  geom_jitter(width = 0.5, height=0, alpha=0.2,color="grey30")+
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 months")+
  geom_smooth(aes(group = 1), method = "gam", color="red")+
  labs(
    title = "(c) SELF SUFFICIENCY RATIO (SSR)",
    x= "months",
    y= "(%) percentage")+
  theme_classic()
#################################################fig3 panel (b)####################################################################################
scNCE=ggplot(data = SATNA_data5, aes(x=MONTH1,y=NCE))+
  geom_jitter(width = 0.5, height=0, alpha=0.2,color="grey30")+
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 months")+
  geom_smooth(aes(group = 1), method = "gam", color="red")+
  labs(
    title = " (b) Net Carbon emission (NCE)",
    x= "months",
    y= "Carbon Saved (Per KG)"
  )+
  theme_classic()

