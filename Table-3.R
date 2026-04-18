
idata$degree <- ifelse(idata$controls<=3, "Low", "High")

idata$degree <- fct_reorder(idata$degree, "Low", "High")

subgroup(idata, outcome = "CVD", time = "CVD.t", exposure = "lone", strata = "degree", covariates = c("gage",
                                                                                                      "ragender",
                                                                                                      "h1rural",
                                                                                                      "raeduc_c",
                                                                                                      "r1drinking",
                                                                                                      "r1mbmi",
                                                                                                      "depr"))

interaction_effect(idata, outcome = "CVD", exposure1 = "lone", exposure2 = "degree", covariates = c("gage",
                                                                                                    "ragender",
                                                                                                    "h1rural",
                                                                                                    "raeduc_c",
                                                                                                    "r1drinking",
                                                                                                    "r1mbmi",
                                                                                                    "depr"))


idata %>%
  mutate(dc = paste( lone, degree)) %>%
  associatex(outcome = "CVD", exposure = "dc", covariates = covar5)


adata$degree <- ifelse(adata$controls<=3, "Low", "High")

adata$degree <- fct_reorder(adata$degree, "Low", "High")

baseline(idata, group = "degree", varnames = c(covars, "CKM1", "controls"), missing = FALSE) %>%
  add_title("Baseline characteristics of participants with CKM stages 0-3 according to loneliness") %>%
  write_docx("Table S5.docx")
