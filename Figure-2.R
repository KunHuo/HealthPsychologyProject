library(clinfun)
library(survival)


fit <- srreg::cox2(data = idata,
                   outcome = "CVD",
                   time = "CVD.t",
                   covariates = c("r1smoking",
                                  "r1mbmi",
                                  "PA",
                                  "depr",
                                  "r1systo",
                                  "LDL",
                                  "HbA1c",
                                  "eGFR",
                                  "lone",
                                  "isola"), x = TRUE)

out <- lapply(1:10, function(i) as.data.frame(as.list(coxphERR(fit, i)))) %>%
  list_rbind()

out$variable <- cc("Smoking, Loneliness, Physical activity, Depression,
                   Systolic blood pressure, LDL-C, HbA1c,  Social isolation, eGFR, Body mass index")

out$ERR <- round(out$ERR, 5)

out <- out %>%
  arrange(desc(ERR))

out$variable <- factor(out$variable, levels = out$variable)
out$variable <- fct_reverse(out$variable)

ggplot(out) +
  geom_segment(aes(x = 0, xend = ERR, y = variable, yend = variable), color = "#0072B533") +
  geom_point(aes(y = variable, x = ERR, size = ERR), color = "#0072B5FF") +
  gg_theme_sci(font.size = 7, panel.grid.major = TRUE)  +
  gg_delete_legend() +
  gg_delete_y_title() +
  gg_xbreaks_continuous(seq(0, 0.04, 0.01)) +
  gg_xlab("Increasing importance (R2)")


gg_save(path = "Figure 2.pdf", width = 10, height = 11)


write_xlsx(out, "out.xlsx")
