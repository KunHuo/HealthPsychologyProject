
idata %>%
  associatex(outcome = "CVD",
           time = "CVD.t",
           exposure = "lone",
           covariates = list(covar1, covar2, covar3, covar4, covar5), tihang = TRUE)

idata %>%
  associatex(outcome = "stroke",
             time = "stroke.t",
             exposure = "lone",
             covariates = list(covar1, covar2, covar3, covar4, covar5))

idata %>%
  associatex(outcome = "heart",
             time = "heart.t",
             exposure = "lone",
             covariates = list(covar1, covar2, covar3, covar4, covar5))



zph <- idata
zph$CVD <- as.numeric(zph$CVD) - 1

coxph(Surv(CVD.t, CVD) ~lone + isola + gage + ragender + h1rural + raeduc_c + CKM1 +
        r1drinking + r1mbmi + PA + depr + HbA1c + r1systo + r1diasto +
        LDL + eGFR, data = zph)


idata %>%
  associatex(outcome = "CVD",
             time = "CVD.t",
             exposure = "isola",
             covariates = list(covar1, covar2, covar3, covar4, covar5), tihang = TRUE)

idata$CVD3 <- ifelse(idata$death == 1, 3, as.numeric(idata$CVD)) - 1


idata %>%
  associatex(outcome = "CVD3",
             time = "CVD.t",
             exposure = "lone",
             model = "cmprisk",
             covariates = list(covar1, covar2, covar3, covar4, covar5), tihang = TRUE)


cdata %>%
  associatex(outcome = "CVD",
             time = "CVD.t",
             exposure = "lone",
             covariates = list(covar1, covar2, covar3, covar4, covar5), tihang = TRUE)




idata %>%
  filter(r2stroke != 1) |>
  filter(r2hearte != 1) |>
  associatex(outcome = "CVD",
             time = "CVD.t",
             exposure = "lone",
             covariates = list(covar1, covar2, covar3, covar4, covar5), tihang = TRUE) |>
  write_docx("Table S4.docx")


dat2 <- dat1 %>%
  filter(inw1 == 1) %>%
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

dat2$depr <- factor(dat2$depr, levels = c("No", "Yes"))



dat2 |>
  dplyr::mutate(CKM1 = as.factor(CKM1)) |>
  dplyr::select(c("ID", "gage", "ragender", "h1rural", "raeduc_c", "r1smoking",  "r1drinking", "r1mbmi", "PA", "depr", "HbA1c", "r1systo", "r1diasto", "LDL", "eGFR", "CKM1")) |>
  dplyr::mutate(group = ifelse(ID %in% idata$ID, "Include", "Exclude")) |>
  baseline(group = "group", varnames = "depr", statistic = FALSE, missing = TRUE) |>
  add_title("Table S1: Baseline characteristics between participants included and not included") |>
  write_docx("Table S1.docx")
