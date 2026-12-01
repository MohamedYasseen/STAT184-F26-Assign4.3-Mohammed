
# Installing packages
install.packages("esquisse")
install.packages("dplyr")
install.packages("tidyr")
install.packages("knitr")
install.packages("kableExtra")
install.packages('gt')


# Importing data set, Used (built-in) import
view(ArmedForcesRanks_1)

# Having a soldier as a case -> new data frame

individual <- ArmedForcesRanks_1 |>
  tidyr::drop_na(Frequency) |>
  tidyr::uncount(Frequency)

View(individual)

# New data frame having only male soldiers
males <- individual |>
  
  # filtering out females
  dplyr::filter_out(Sex == "Female") |>
  dplyr::select(!Sex) |>
  dplyr::count(Branch, Pay.Grade, Rank) |>
  dplyr::select(!Pay.Grade) |>
  dplyr::arrange(Branch, Rank)
  

View(males)
males |>
  knitr::kable(
    # Column names
    col.names =c('Branch','Rank','Total') ,
    #Title
    caption = 'Male Soldiers Ranks and Frequencies'
  )

  
# New data frame having only female soldiers  
females <- individual |>
  
  # filtering out males
  dplyr::filter_out(Sex == 'Male') |>
  dplyr::select(!Sex) |>
  dplyr::count(Branch,Pay.Grade, Rank) |>
  dplyr::select(!Pay.Grade) |>
  dplyr::arrange(Branch, Rank)


females |>
  knitr::kable(
    # Column names
    col.names =c('Branch','Rank','Total') ,
    #Title
    caption = 'Female Soldiers Ranks and Frequencies'
  )


View(females)

males |>
  gt::gt(groupname_col = "Branch") |>
  gt::tab_header(title = "Male Soldiers Ranks and Frequencies") |>
  gt::cols_label(Rank = "Rank", n = "Total") |>
  gt::fmt_number(columns = n, decimals = 0, use_seps = TRUE)
females |>
  gt::gt(groupname_col = "Branch") |>
  gt::tab_header(title = "Female Soldiers Ranks and Frequencies") |>
  gt::cols_label(Rank = "Rank", n = "Total") |>
  gt::fmt_number(columns = n, decimals = 0, use_seps = TRUE)



