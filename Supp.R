
idata %>%
  associatex(outcome = "stroke",
             time = "stroke.t",
             exposure = "isola",
             covariates = list(covar1, covar2, covar3, covar4, covar5))

idata %>%
  associatex(outcome = "heart",
             time = "heart.t",
             exposure = "isola",
             covariates = list(covar1, covar2, covar3, covar4, covar5))


idata |>
  mutate(r1flonel = factor(r1flonel)) |>
  associatex(outcome = "CVD",
             time = "CVD.t",
             exposure = "r1flonel", p.trend = TRUE,
             covariates = list(covar5)) |>
  write_docx("Table S2.docx")


idata |>
  mutate(isolan = factor(isolan)) |>
  associatex(outcome = "CVD",
             time = "CVD.t",
             exposure = "isolan",
             p.trend = TRUE,
             covariates = list(covar5)) |>
  write_docx("Table S3.docx")
