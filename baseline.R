baseline(adata, group = "lone", varnames = c(covars, "CKM1", "controls"), missing = FALSE) %>%
  add_title("Baseline characteristics of participants with CKM stages 0-3 according to loneliness") %>%
  write_docx("Table 1.docx")


baseline(adata, group = "isola", varnames = c(covars, "CKM1", "controls"), missing = FALSE) %>%
  add_title("Table S1. Baseline characteristics of participants with CKM stages 0-3 according to loneliness") %>%
  write_docx("Table S1.docx")


