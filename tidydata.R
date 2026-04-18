source("D:\\CHARLS\\RCHARLS\\dofile.R")



CKMdata <- read_xlsx("CKM.xlsx")
CKMdata$ID <- as.character(CKMdata$ID)

dat1 <- dplyr::left_join(dat1, CKMdata, by = "ID")

adata <- dat1 %>%
  filter(inw1 == 1) %>%
  filter(r1agey >= 45) %>%
  filter(!is.na(CKM1)) %>%
  filter(CKM1 != 4) %>%
  filter(!is.na(r1flonel)) %>%
  filter(!is.na(r1mstat)) %>%
  filter(!is.na(h1kcnt)) %>%
  filter(!is.na(r1socwk)) %>%
  filter(r1stroke != 1) %>%
  filter(r1hearte != 1) %>%
  filter(!is.na(CVD)) %>%
  filter(!is.na(stroke)) %>%
  filter(!is.na(heart)) %>%
  mutate(lonen = factor(r1flonel)) %>%
  mutate(lone = ifelse(r1flonel > 2, "Yes", "No")) %>%
  mutate(r1mstat = ifelse(r1mstat == "Other", 1, 0)) %>%
  mutate(h1kcnt = ifelse(h1kcnt == 1, 0, 1)) %>%
  mutate(r1socwk = ifelse(r1socwk == 1, 0, 1)) %>%
  mutate(isolan = r1mstat + h1kcnt + r1socwk) %>%
  mutate(isola = ifelse(isolan == 0, "No", "Yes")) %>%
  mutate(isolan = factor(isolan)) %>%
  reverse_scoring(vars = cc("r1whappyl, r1fhopel")) %>%
  mutate(r1depresl = r1depresl - 1) %>%
  mutate(r1effortl = r1effortl - 1) %>%
  mutate(r1sleeprl = r1sleeprl - 1) %>%
  mutate(r1whappyl = r1whappyl - 1) %>%
  mutate(r1botherl = r1botherl - 1) %>%
  mutate(r1goingl = r1goingl - 1) %>%
  mutate(r1mindtsl = r1mindtsl - 1) %>%
  mutate(r1fhopel = r1fhopel - 1) %>%
  mutate(r1fearll = r1fearll - 1) %>%
  mutate(depr = r1depresl + r1effortl + r1sleeprl + r1whappyl + r1botherl + r1goingl + r1mindtsl + r1fhopel + r1fearll) %>%
  mutate(depr = ifelse(depr >=9, "Yes", "No"))

adata$depr <- factor(adata$depr, levels = c("No", "Yes"))
var_label(adata$depr) <- "Depressive symptoms"


adata$ctrlHbA1c <- ifelse(adata$HbA1c < 7, 1, 0)
adata$ctrlLDL <- ifelse(adata$LDL < 100, 1, 0)
adata$ctrlPres <- ifelse(adata$r1systo < 140 | adata$r1diasto < 90, 1, 0)
adata$ctrlSmoke <- ifelse(adata$r1smoking != "Current", 1, 0)
adata$ctrleGFR <- ifelse(adata$eGFR >= 90, 1, 0)

adata$CKM1 <- as.factor(adata$CKM1)
adata$controls <- adata$ctrlHbA1c + adata$ctrlLDL + adata$ctrlPres + adata$ctrlSmoke + adata$ctrleGFR

adata <- adata %>%
  filter(!is.na(controls))

covars <- c("gage",
            "ragender",
            "h1rural",
            "raeduc_c",

            "r1smoking",
            "r1drinking",
            "r1mbmi",
            "PA",

            "depr",

            "r1systo",
            "r1diasto",
            "LDL",
            "HbA1c",
            "eGFR")



covar1 <- c("gage", "ragender", "h1rural", "raeduc_c", "CKM1")
covar2 <- c(covar1, "r1drinking", "r1mbmi", "PA")
covar3 <- c(covar1, "depr")
covar4 <- c(covar1,  "ctrlHbA1c", "ctrlLDL", "ctrlPres", "ctrlSmoke", "ctrleGFR")
covar5 <- c(covar1, "r1drinking", "r1smoking", "r1mbmi", "PA", "depr", "HbA1c", "r1systo", "r1diasto", "LDL", "eGFR")


idata <- impute_mice(adata, varnames = covars)
codes <- read_xlsx("D:\\CHARLS\\RCHARLS\\codes.xlsx")
idata <- codes2labels(idata, codes = codes)
adata <- codes2labels(adata, codes = codes)
cdata <- adata
cdata$PA <- idata$PA
cdata <- complete_data(cdata, varnames = covars)

global_fontfamily("arial")
global_fontsize(7.5)



