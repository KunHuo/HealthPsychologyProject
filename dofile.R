library(srreg)
library(dplyr)
library(ggplot2)
library(patchwork)

source("charls-utils.R")


# 加载相关数据
dat <- haven::read_dta("D:\\CHARLS\\H_CHARLS_D_Data.dta")
blood2011 <- haven::read_dta("D:\\CHARLS\\RCHARLS\\Blood2011.dta")
blood2015 <- haven::read_dta("D:\\CHARLS\\RCHARLS\\Blood2015.dta")

death2 <- haven::read_dta("D:\\CHARLS\\RCHARLS\\death2.dta")$ID
death3 <- haven::read_dta("D:\\CHARLS\\RCHARLS\\death3.dta")
death3 <- death3[death3$died == 1, ][["ID"]]
death4 <- haven::read_dta("D:\\CHARLS\\RCHARLS\\death4.dta")
death4 <- death4[death4$died == 1, ][["ID"]]



dat0 <- dat

rm(dat)

dat0[,] <- lapply(dat0[,], \(x){
  if(is.numeric(x)){
    class(x) <- "numeric"
  }else if(is.character(x)){
    class(x) <- "character"
  }else if(is.factor(x)){
    class(x) <- "factor"
  }
  attr(x, "labels") <- NULL
  attr(x, "format.stata") <- NULL
  x
})


dat0$gage <- discrete(dat0$r1agey, breaks = 60, lower = FALSE)
dat0$ragender <-  factor(dat0$ragender, levels = c(1, 2), labels = c("Men", "Women"))
dat0$r1mstat <-  forcats::fct_collapse(factor(dat0$r1mstat), Married = "1", other_level = "Other")
dat0$h1rural <- factor(dat0$h1rural, levels = c(0 ,1), labels = c("Urban", "Rural"))
dat0$raeduc_c <-  forcats::fct_collapse(factor(dat0$raeduc_c), "No formal education" = "1",  "Primary school" = c("2", "3", "4"),  other_level = "Middle or above")


# 吸烟 -------------------------------------------------------------------------
dat0$r2smokev[dat0$r1smoken == 1 | dat0$r1smokev == 1] <- 1
dat0$r3smokev[dat0$r1smoken == 1 | dat0$r1smokev == 1] <- 1
dat0$r4smokev[dat0$r1smoken == 1 | dat0$r1smokev == 1] <- 1
dat0$r1smoking <- factor(ifelse(dat0$r1smoken == 1, "Current", ifelse(dat0$r1smokev == 1, "Former", "Never")), levels = c("Never", "Former", "Current"))
dat0$r2smoking <- factor(ifelse(dat0$r2smoken == 1, "Current", ifelse(dat0$r2smokev == 1, "Former", "Never")), levels = c("Never", "Former", "Current"))
dat0$r3smoking <- factor(ifelse(dat0$r3smoken == 1, "Current", ifelse(dat0$r3smokev == 1, "Former", "Never")), levels = c("Never", "Former", "Current"))
dat0$r4smoking <- factor(ifelse(dat0$r4smoken == 1, "Current", ifelse(dat0$r4smokev == 1, "Former", "Never")), levels = c("Never", "Former", "Current"))


# 饮酒 -------------------------------------------------------------------------
dat0$r2drinkev[dat0$r1drinkl == 1 | dat0$r1drinkev == 1] <- 1
dat0$r3drinkev[dat0$r1drinkl == 1 | dat0$r1drinkev == 1] <- 1
dat0$r4drinkev[dat0$r1drinkl == 1 | dat0$r1drinkev == 1] <- 1
dat0$r1drinking <- factor(ifelse(dat0$r1drinkl == 1, "Current", ifelse(dat0$r1drinkev == 1, "Former", "Never")), levels = c("Never", "Former", "Current"))
dat0$r2drinking <- factor(ifelse(dat0$r2drinkl == 1, "Current", ifelse(dat0$r2drinkev == 1, "Former", "Never")), levels = c("Never", "Former", "Current"))
dat0$r3drinking <- factor(ifelse(dat0$r3drinkl == 1, "Current", ifelse(dat0$r3drinkev == 1, "Former", "Never")), levels = c("Never", "Former", "Current"))
dat0$r4drinking <- factor(ifelse(dat0$r4drinkl == 1, "Current", ifelse(dat0$r4drinkev == 1, "Former", "Never")), levels = c("Never", "Former", "Current"))


# BMI -------------------------------------------------------------------------
dat0$r1mbmi <- round(dat0$r1mbmi, 2)
dat0$r2mbmi <- round(dat0$r2mbmi, 2)
dat0$r3mbmi <- round(dat0$r3mbmi, 2)
dat0$r1mbmig <- discrete(dat0$r1mbmi, breaks = c(18.5, 23.99, 24, 27.99), labels = c("Underweight", "Normal", "Overweight", "Obesity"))
dat0$r2mbmig <- discrete(dat0$r2mbmi, breaks = c(18.5, 23.99, 24, 27.99), labels = c("Underweight", "Normal", "Overweight", "Obesity"))
dat0$r3mbmig <- discrete(dat0$r3mbmi, breaks = c(18.5, 23.99, 24, 27.99), labels = c("Underweight", "Normal", "Overweight", "Obesity"))
dat0$r1mbmig <- fct_recode(dat0$r1mbmig, "Normal weight" = c("Underweight", "Normal"))


# 实验室检查指标-------------------------------------------------------------------------
blood1 <- blood2011 |>
  dplyr::select(ID, qc1_va003, newglu, newcho, newtg, newhdl, newldl, newcrp, newhba1c, newcrea, newua, cystatinc) %>%
  srmisc::set_names(c("ID_w1", "qc1_va003", "FBG", "TC", "TG", "HDL", "LDL", "CRP", "HbA1c", "crea", "UA", "CysC"))

blood2 <- blood2015 |>
  dplyr::select(ID, bl_fasting, bl_glu, bl_cho, bl_tg, bl_hdl, bl_ldl, bl_crp, bl_hbalc, bl_crea, bl_ua, bl_cysc) %>%
  srmisc::set_names(c("ID", "bl_fasting", "FBG2", "TC2", "TG2", "HDL2", "LDL2", "CRP2", "HbA1c2", "crea2", "UA2", "CysC2"))

dat1 <- dat0 |>
  merge_left(blood1, by =  "ID_w1") %>%
  merge_left(blood2, by = "ID") %>%
  dplyr::mutate(eGFR = 186 *  crea  - 1.154 * r1agey - ifelse(ragender == "Male", 0.203, 0.203 * 0.742)) %>%
  dplyr::mutate(eGFR2 = 186 * crea2 - 1.154 * r1agey - ifelse(ragender == "Male", 0.203, 0.203 * 0.742)) %>%
  dplyr::mutate(RC = TC - HDL - LDL) %>%
  dplyr::mutate(RC2 = TC2 - HDL2 - LDL2)


# 心血管疾病-------------------------------------------------------------------------
dat1 <- dat1 |>
  mutate(date1 = sprintf("%s-%s-15", ifelse(is.na(r1iwy), "2011", r1iwy), ifelse(is.na(r1iwm), "12", r1iwm))) %>%
  mutate(date2 = sprintf("%s-%s-15", ifelse(is.na(r2iwy), "2013", r2iwy), ifelse(is.na(r2iwm), "12", r2iwm))) %>%
  mutate(date3 = sprintf("%s-%s-15", ifelse(is.na(r3iwy), "2015", r3iwy), ifelse(is.na(r3iwm), "12", r3iwm))) %>%
  mutate(date4 = sprintf("%s-%s-15", ifelse(is.na(r4iwy), "2018", r4iwy), ifelse(is.na(r4iwm), "12", r4iwm))) %>%
  mutate(time2 = as.numeric(difftime(date2, date1, units = "days")) / 30) %>%
  mutate(time3 = as.numeric(difftime(date3, date1, units = "days")) / 30) %>%
  mutate(time4 = as.numeric(difftime(date4, date1, units = "days")) / 30) %>%
  mutate(time2 = round(time2, 1)) %>%
  mutate(time3 = round(time3, 1)) %>%
  mutate(time4 = round(time4, 1)) %>%

  dplyr::rowwise() %>%
  dplyr::mutate(stroke    = cal(r2stroke, r3stroke, r4stroke)) %>%
  dplyr::mutate(stroke.t  = cal_time(r2stroke, r3stroke, r4stroke, time = c(time2, time3, time4))) %>%

  dplyr::mutate(heart     = cal(r2hearte, r3hearte, r4hearte)) %>%
  dplyr::mutate(heart.t   = cal_time(r2hearte, r3hearte, r4hearte, time = c(time2, time3, time4))) %>%

  mutate(CVD = cal(stroke, heart)) %>%
  mutate(CVD.t = cal_CVD_time(stroke, heart, time = c(stroke.t, heart.t))) %>%

  dplyr::mutate(diabetes1 = cal(r1diabe, r1rxdiab_c, FBG >= 126, HbA1c >= 6.5)) %>%
  dplyr::mutate(diabetes2 = cal(r2diabe, r2rxdiab_c)) %>%
  dplyr::mutate(diabetes3 = cal(r3diabe, r3rxdiab_c, FBG2 >= 126, HbA1c2 >= 6.5)) %>%
  dplyr::mutate(diabetes4 = cal(r4diabe, r4rxdiab_c)) %>%
  dplyr::mutate(diabetes  = cal(diabetes2, diabetes3, diabetes4)) %>%
  dplyr::mutate(diabetes.t  = cal_time(diabetes2, diabetes3, diabetes4, time = c(time2, time3, time4))) %>%

  dplyr::mutate(hyper1 = cal(r1hibpe, r1rxhibp_c, r1systo >= 140, r1diasto >= 90)) %>%
  dplyr::mutate(hyper2 = cal(r2hibpe, r2rxhibp_c, r2systo >= 140, r2diasto >= 90)) %>%
  dplyr::mutate(hyper3 = cal(r3hibpe, r3rxhibp_c, r3systo >= 140, r3diasto >= 90)) %>%
  dplyr::mutate(hyper4 = cal(r4hibpe, r4rxhibp_c)) %>%
  dplyr::mutate(hyper  = cal(hyper2, hyper3, hyper4)) %>%
  dplyr::mutate(hyper.t  = cal_time(hyper2, hyper3, hyper4, time = c(time2, time3, time4))) %>%

  dplyr::mutate(dysl1 = cal(r1dyslipe, r1rxdyslip_c, TC >= 240, TG >= 150, LDL >= 160, HDL < 40)) %>%
  dplyr::mutate(dysl2 = cal(r2dyslipe, r2rxdyslip_c)) %>%
  dplyr::mutate(dysl3 = cal(r3dyslipe, r3rxdyslip_c, TC2 >= 240, TG2 >= 150, LDL2 >= 160, HDL2 < 40)) %>%
  dplyr::mutate(dysl4 = cal(r4dyslipe, r4rxdyslip_c)) %>%
  dplyr::mutate(dysl  = cal(dysl2, dysl3, dysl4)) %>%
  dplyr::mutate(dysl.t = cal_time(dysl2, dysl3, dysl4, time = c(time2, time3, time4))) %>%
  ungroup()

# 死亡 -------------------------------------------------------------------------

dat1$death <- 0
dat1$death.t <- 0
for(i in 1:nrow(dat1)){
  if(dat1$ID[i] %in% death2){
    dat1$death[i] <- 1
    dat1$death.t[i] <- dat1$time2[i]
  }else if(dat1$ID[i] %in% death3){
    dat1$death[i] <- 1
    dat1$death.t[i] <- dat1$time3[i]
  }else if(dat1$ID[i] %in% death4){
    dat1$death[i] <- 1
    dat1$death.t[i] <- dat1$time4[i]
  }else{
    dat1$death.t[i] <- dat1$time4[i]
  }
}

# 痴呆-------------------------------------------------------------------------
dat1$cogn1 <- calculate_total(dat1, r1imrc, r1dlrc, r1ser7)
dat1$cogn2 <- calculate_total(dat1, r2imrc, r2dlrc, r2ser7)
dat1$cogn3 <- calculate_total(dat1, r3imrc, r3dlrc, r3ser7)
dat1$cogn4 <- calculate_total(dat1, r4imrc, r4dlrc, r4ser7)

dat1 <- dat1 %>%
  dplyr::group_by(raeduc_c) %>%
  dplyr::mutate(likely_dementia1 = likely_dementia(cogn1)) %>%
  dplyr::mutate(likely_dementia2 = likely_dementia(cogn2)) %>%
  dplyr::mutate(likely_dementia3 = likely_dementia(cogn3)) %>%
  dplyr::mutate(likely_dementia4 = likely_dementia(cogn4)) %>%
  ungroup()

dat1 <- dat1 %>%
  dplyr::rowwise() %>%
  dplyr::mutate(dementia1 = cal(r1memrye, likely_dementia1)) %>%
  dplyr::mutate(dementia2 = cal(r2memrye, likely_dementia2)) %>%
  dplyr::mutate(dementia3 = cal(r3memrye, likely_dementia3)) %>%
  dplyr::mutate(dementia4 = cal(r4memrye, likely_dementia4)) %>%
  dplyr::mutate(dementia    = cal(dementia2, dementia3, dementia4)) %>%
  dplyr::mutate(dementia.t  = cal_time(dementia2, dementia3, dementia4, time = c(time2, time3, time4))) %>%
  ungroup()


# 抑郁-------------------------------------------------------------------------
dat1 <- dat1 %>%
  dplyr::mutate(cesd1 = ifelse(r1cesd10 >=12, 1, 0 )) %>%
  dplyr::mutate(cesd2 = ifelse(r2cesd10 >=12, 1, 0 )) %>%
  dplyr::mutate(cesd3 = ifelse(r3cesd10 >=12, 1, 0 )) %>%
  dplyr::mutate(cesd4 = ifelse(r4cesd10 >=12, 1, 0 )) %>%
  dplyr::rowwise() %>%
  dplyr::mutate(cesd = cal(cesd2, cesd3, cesd4)) %>%
  dplyr::mutate(cesd.t = cal_time(cesd2, cesd3, cesd4, time = c(time2, time3, time4))) %>%
  ungroup()


# 肝脏疾病-------------------------------------------------------------------------
dat1 <- dat1 %>%
  dplyr::rowwise() %>%
  dplyr::mutate(liver   = cal(r2livere, r3livere, r4livere)) %>%
  dplyr::mutate(liver.t = cal_time(r2livere, r3livere, r4livere, time = c(time2, time3, time4))) %>%
  ungroup()


# ADL -------------------------------------------------------------------------
dat1$ADL1 <- calculate_total(dat1, r1dressa, r1batha, r1eata, r1beda, r1toilta, r1urina)
dat1$ADL2 <- calculate_total(dat1, r2dressa, r2batha, r2eata, r2beda, r2toilta, r2urina)
dat1$ADL3 <- calculate_total(dat1, r3dressa, r3batha, r3eata, r3beda, r3toilta, r3urina)
dat1$ADL4 <- calculate_total(dat1, r4dressa, r4batha, r4eata, r4beda, r4toilta, r4urina)

# IADLs -------------------------------------------------------------------
dat1$IADL1 <- calculate_total(dat1, r1moneya, r1medsa, r1shopa, r1mealsa, r1housewka)
dat1$IADL2 <- calculate_total(dat1, r2moneya, r2medsa, r2shopa, r2mealsa, r2housewka)
dat1$IADL3 <- calculate_total(dat1, r3moneya, r3medsa, r3shopa, r3mealsa, r3housewka)
dat1$IADL4 <- calculate_total(dat1, r4moneya, r4medsa, r4shopa, r4mealsa, r4housewka)


# 虚弱 frailty -----------------------------------------------------------------

# 慢病
dat1$frailty <- calculate_total(dat1, hyper1, diabetes1, r1cancre, r1arthre, r1lunge, r1psyche, r1memrye)

# 视力、听力障碍
HIVI1 <- read_xlsx("D:\\CHARLS\\RCHARLS\\DSI1.xlsx")
names(HIVI1)[1] <- "ID_w1"
dat1 <- merge_left(dat1, HIVI1, by = "ID_w1")
dat1$frailty <- calculate_total(dat1, frailty, HI, VI)

# 自我报告健康
dat1$shlta1 <- ifelse(dat1$r1shlta >=4, 1, 0)
dat1$frailty <- calculate_total(dat1, frailty, shlta1)

# 功能
dat1$frailty <- calculate_total(dat1, frailty,
                                r1dressa, r1batha, r1eata, r1beda, r1toilta,r1urina,
                                r1moneya, r1medsa, r1shopa, r1mealsa, r1housewka,
                                r1walk100a, r1chaira, r1climsa, r1stoopa, r1lifta, r1dimea, r1armsa)

# 抑郁
dat1$frailty.cesd1 <- ifelse(dat1$cesd1 > 10, 1, 0)
dat1$frailty <- calculate_total(dat1, frailty, frailty.cesd1)

# 认知
dat1$frailty.cog1 <- round(dat1$cogn1 / 24, 2)
dat1$frailty <- calculate_total(dat1, frailty, frailty.cog1)


dat1$FI <- round(dat1$frailty / 30, 2)

dat1$frailty <- ifelse(dat1$FI <= 0.1, "Robust",
                       ifelse(dat1$FI > 0.1 & dat1$FI <0.25, "Pre-frail",
                              ifelse(dat1$FI >= 0.25, "Frail", NA)))

dat1$frailty <- fct_reorder(dat1$frailty, "Robust", "Pre-frail")


# 活动-------------------------------------------------------------------------
dat1$PAvgact <- ifelse(dat1$r1vgactx_c >= 3 & dat1$r1vgact_c == 1, 1, 0)
dat1$PAmdact <- ifelse(dat1$r1mdactx_c >= 3 & dat1$r1mdact_c == 1, 1, 0)

dat1$PA <- apply(dat1[c("PAvgact", "PAmdact")], 1, function(x) {
  if (all(is.na(x))) {
    return(NA)
  } else if (any(x == 1, na.rm = TRUE)) {
    return(1)
  } else {
    return(0)
  }
})
dat1$PA <- factor(dat1$PA, levels = c(0, 1), labels = c("Inactive", "Active"))


# 空气污染
AIR <- read_xlsx("D:\\CHARLS\\RCHARLS\\AIR.xlsx")
AIR$communityID <- as.character(AIR$communityID)
AIR$communityID <- str_pad(AIR$communityID, width = 7, pad = "0", adj = "r")
dat1 <- merge(dat1, AIR, by = "communityID", all.x  = TRUE)
