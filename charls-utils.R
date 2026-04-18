charls_ID <- function(wave = 1:4){
  values <- c(
    "inw%d"
  )
  c("ID", sprintf(values, wave))
}


charls_live_rurla <- function(wave = 1){
  values <- c(
    "h%drural"
  )
  sprintf(values, wave)
}


charls_marital_status <- function(wave = 1){
  values <- c(
    "r%dmstat"
  )
  sprintf(values, wave)
}


charls_weight <- function(wave = 1){
  values <- c(
    "r%dmweight"
  )
  sprintf(values, wave)
}

charls_BMI<- function(wave = 1){
  values <- c(
    "r%dmbmi"
  )
  out <- sapply(wave, function(i){ sprintf(values, i) })
  as.vector(t(out))
}


charls_smoke <- function(wave = 1){
  values <- c(
    "r%dsmokev", # smoke ever
    "r%dsmoken"  # smoke now
  )
  out <- sapply(wave, function(i){ sprintf(values, i) })
  as.vector(t(out))
}



charls_drink <- function(wave = 1){
  values <- c(
    "r%ddrinkev", # ever drinks any alcohol before
    "r%ddrinkl"  # ever drinks any alcohol last year
  )
  out <- sapply(wave, function(i){ sprintf(values, i) })
  as.vector(t(out))
}


charls_age <- function(wave = 1){
  values <- c(
    "r%dagey"
  )
  sprintf(values, wave)
}


charls_interview_date <- function(wave = 1){
  values <- c(
    "r%diwy", # year of interview
    "r%diwm" # month of interview
  )
  out <- sapply(wave, function(i){ sprintf(values, i) })
  as.vector(t(out))
}

charls_PA <- function(wave = 1){
  values <- c(
    "r%dvgactx_c", # days/wk vigorous physical activity or exercise at least 10 min
    "r%dmdactx_c", # days/wk moderate physical activity or exercise at least 10 min
    "r%dltactx_c"  # days/wk light physical activity or exercise at least 10 min
  )
  out <- sapply(wave, function(i){ sprintf(values, i) })
  as.vector(t(out))
}

charls_PA_C <- function(wave = 1){
  values <- c(
    "r%dvgact_c",
    "r%dmdact_c",
    "r%dltact_c"
  )
  out <- sapply(wave, function(i){ sprintf(values, i) })
  as.vector(t(out))
}


charls_birth_date <- function(){
  c("rabyear", "rabmonth")
}


charls_death_date <- function(){
  c("radyear", "radmonth")
}


charls_education <- function(){
  "raeduc_c"
}


charls_gender <- function(){
  "ragender"
}



# Whether Receives Treatment or Medication for Disease
charls_treat_meds <- function(wave = 1){
  values <- c(
    "r%drxhibp_c",   # takes any meds for high blood pressur
    "r%drxdiab_c",   # takes any meds for diabetes
    "r%drxdyslip_c" # takes any meds for dyslipidemia
  )
  out <- sapply(wave, function(i){ sprintf(values, i) })
  as.vector(t(out))
}


# Blood Pressure Measurements
charls_blood_pressure <- function(wave = 1) {
  values <- c(
    "r%dsysto",   # average blood pressure measure (systolic) 2 & 3
    "r%ddiasto"  # average blood pressure measure (diastolic) 2 & 3
  )
  out <- sapply(wave, function(i){ sprintf(values, i) })
  as.vector(t(out))
}


charls_cesd <- function(wave = 1) {
  values <- c(
    "r%ddepresl",  # 1  Felt depressed
    "r%deffortl",  # 2  Everything an effort
    "r%dsleeprl",  # 3  Sleep was restless
    "r%dwhappyl",  # 4  Was happy
    "r%dflonel",   # 5  Felt lonely
    "r%dbotherl",  # 6  Bothered by little things
    "r%dgoingl",   # 7  Could not get going
    "r%dmindtsl",  # 8  Had trouble keeping mind on what is doi
    "r%dfhopel",   # 9  Feel hopeful about the future
    "r%dfearll",   # 10 Feel fearful
    "r%dcesd10"    #    Total CESD Score after reverse coding RwFHOPEL and RwWHAPPYL
  )
  out <- sapply(wave, function(i){ sprintf(values, i) })
  as.vector(t(out))
}


charls_disease <- function(wave = 1){
  values <- c(
    "r%dhibpe",    # 1  Ever had high blood pressure
    "r%ddiabe",    # 2  ever had diabetes
    "r%dcancre",   # 3  ever had cancer
    "r%dlunge",    # 4  ever had lung disease
    "r%dhearte",   # 5  ever had heart problem
    "r%dstroke",   # 6  ever had stroke
    "r%dpsyche",   # 7  ever had psych problem
    "r%darthre",   # 8  Arthritis or rheumatism
    "r%ddyslipe",  # 9  ever had dyslipidemia
    "r%dlivere",   # 10 ever had liver disease
    "r%dkidneye",  # 11 ever had kidney disease
    "r%ddigeste",  # 12 ever had stomach/digestive disease
    "r%dasthmae",  # 13 ever had asthma
    "r%dmemrye"    # 14 Memory-related disease
  )
  out <- sapply(wave, function(i){ sprintf(values, i) })
  as.vector(t(out))
}


charls_cognition <- function(wave = 1){
  values <- c(
    "r%dimrc",   # Immediate Word Recall, 10 score
    "r%ddlrc",   # Delayed Word Recall, 10 score
    "r%dser7",   # Serial 7's, 5 score
    "r%dorient", # cognition orient (summary date naming), 4 score
    "r%ddraw"    # cognition able to draw assign picture, 1 score
  )
  out <- sapply(wave, function(i){ sprintf(values, i) })
  as.vector(t(out))
}


cal <- function(...){
  x <- c(...)
  if(all(is.na(x))){
    NA
  }else{
    ifelse(any(na.omit(x) >= 1), 1, 0)
  }
}

cal_time <- function(..., time){
  x <- c(...)
  x[which(is.na(x))] <- 999
  if(x[1] == 1){
    time[1]
  }else if (x[2] == 1){
    time[2]
  }else if(x[3] == 1){
    time[3]
  }else{
    time[3]
  }
}

cal_CVD_time <- function(..., time){
  x <- c(...)
  x[which(is.na(x))] <- 999
  
  if(x[1] == 1 & x[2] == 1){
    min(time)
  }else if(x[1] == 1 & x[2] != 1){
    time[1]
  }else if(x[1] != 1 & x[2] == 1){
    time[2]
  }else{
    max(time)
  }
  
}

sum_rows <- function(data, cols, na.rm = TRUE) {
  apply(data[cols], 1, function(x) {
    if (all(is.na(x))) {
      return(NA)
    } else {
      return(sum(x, na.rm = na.rm))
    }
  })
}

calculate_total <- function(df, ..., na.rm = FALSE) {
  
  cols <- enquos(...)
  
  if (length(cols) == 1 && is.character(cols[[1]])) {
    cols <- as.name(cols[[1]])
  }
  
  apply(df[, sapply(cols, function(col) quo_name(col))], 1, function(x) {
    if (all(is.na(x))) {
      return(NA)
    } else {
      return(sum(x, na.rm = na.rm))
    }
  })

}

likely_dementia <- function(x){
  m <- mean(x, na.rm = TRUE)
  s <- sd(x, na.rm = TRUE)
  threshold <- m - 1.5 * s
  ifelse(x < threshold, 1, 0)
}
