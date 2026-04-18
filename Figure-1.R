
idata$CKM <- fct_recode(idata$CKM1, "0/1" = c("0", "1"), "2" = "2", "3" = "3")


fig1 <- subgroup(data = idata,
         outcome = "CVD",
         time = "CVD.t",
         exposure = "lone",
         strata = c("gage", "ragender", "h1rural", "raeduc_c", "CKM", "r1drinking", "r1smoking","r1mbmig", "PA", "depr"),
         covariates = covar5)

fig1 %>%
  pad_left(col = 2, n.space = 5) %>%
  pad_left(col = 4, n.space = 5) %>%
  forest_jama(estimate = 3, font.size = 7, graph.width = 80) %>%
  gg_save(path = "Figure 1.pdf", width = 17.5, height = 18.5)
