rm(list= ls())

# https://en.wikipedia.org/wiki/Mortgage_calculator
# https://clientebancario.bportugal.pt/credito-habitacao
# https://mitchellt.com/math/2018/08/11/derivation-of-monthly-payment-formula.html

# https://www.bportugal.pt/sites/default/files/anexos/legislacoes//447008488_1.doc.pdf
# https://commission.europa.eu/publications/mortgage-directive-calculation-annual-percentage-rate-charge-aprc_en

ccy <- "eur"
amount <- 182700.0-22700
mat_yr <- 27
#months_gone <- 0
mat_mth <- mat_yr * 12 #- months_gone

index_rate <-  1.389/100 # 1.549/100 # 1.709/100 #1.869/100 # 2.029/100 #(3.4-0.25)*0.65 / 100 #2.728/100 #2.347/100 # (3.65/100) * 0.65 # 2.728/100 # (4.25/100) #2.050/100
spread <- 0.0/100 #1/100#0.0


mortgage_fixed_amount <- function(amount, mat_mth, index_rate, spread, ccy) {

  
  tot_rate <- index_rate + spread
  tane <- index_rate + spread # taxa anual nominal efetiva
  tme_index <- index_rate / 12.0 # taxa mensal efetiva do index
  tme_spread <- spread / 12.0 # taxa mensal efetiva do spread
  tme <- tane / 12.0 # taxa mensal efetiva do spread

  cols <- c("months","months_due","amount_due","amount_mortgage","amount_interest","amount_interest_index","amount_interest_spread","amount_amortized_capital")
  df_loanStruct = data.frame(matrix(nrow = mat_mth, ncol = length(cols)))
  colnames(df_loanStruct) <- cols

  # or something like...
  # df_loanStruct_2 <- data.frame(months=as.numeric(rep(NA,mat_mth))) (...)


  df_loanStruct$months <- seq(1:mat_mth)
  df_loanStruct$months_due <- seq(from=mat_mth, to=1, by =-1)

  # fill first line
  i <- 1L
  df_loanStruct$amount_due[i] <- amount
  df_loanStruct$amount_mortgage[i] <- tme * df_loanStruct$amount_due[i] / (1-(1+tme)^(-df_loanStruct$months_due[1]))
  df_loanStruct$amount_interest[i] <- tme * df_loanStruct$amount_due[i]
  df_loanStruct$amount_interest_index[i] <- tme_index * df_loanStruct$amount_due[i]
  df_loanStruct$amount_interest_spread[i] <- tme_spread * df_loanStruct$amount_due[i]
  df_loanStruct$amount_amortized_capital[i] <- df_loanStruct$amount_mortgage[i] - df_loanStruct$amount_interest[i]

  if(mat_mth == 1) {
    
    tot_interest <- sum(df_loanStruct$amount_interest)
    tot_interest_index <- sum(df_loanStruct$amount_interest_index)
    tot_interest_spread <- sum(df_loanStruct$amount_interest_spread)
    tot_amortized <- sum(df_loanStruct$amount_amortized_capital)
    
    return(list(df_loanStruct=df_loanStruct,
                tot_interest=tot_interest,
                tot_interest_index=tot_interest_index,
                tot_interest_spread=tot_interest_spread,
                tot_amortized=tot_amortized,
                ccy=ccy))
    
  } else {
    
    # fill the rest using a loop
    
    for(i in 2:nrow(df_loanStruct)){
      
      # if(i==150){
      #   df_loanStruct$amount_due[i] <- df_loanStruct$amount_due[i-1] - df_loanStruct$amount_amortized_capital[i-1] - 50000
      # } else {
      #   df_loanStruct$amount_due[i] <- df_loanStruct$amount_due[i-1] - df_loanStruct$amount_amortized_capital[i-1]
      # }
      
      df_loanStruct$amount_due[i] <- df_loanStruct$amount_due[i-1] - df_loanStruct$amount_amortized_capital[i-1] #- 100
      df_loanStruct$amount_mortgage[i] <- tme * df_loanStruct$amount_due[i] / (1-(1+tme)^(-df_loanStruct$months_due[i]))
      df_loanStruct$amount_interest[i] <- tme * df_loanStruct$amount_due[i]
      df_loanStruct$amount_interest_index[i] <- tme_index * df_loanStruct$amount_due[i]
      df_loanStruct$amount_interest_spread[i] <- tme_spread * df_loanStruct$amount_due[i]
      df_loanStruct$amount_amortized_capital[i] <- df_loanStruct$amount_mortgage[i] - df_loanStruct$amount_interest[i]
      
    }
    
    tot_interest <- sum(df_loanStruct$amount_interest)
    tot_interest_index <- sum(df_loanStruct$amount_interest_index)
    tot_interest_spread <- sum(df_loanStruct$amount_interest_spread)
    tot_amortized <- sum(df_loanStruct$amount_amortized_capital)
    
    return(list(df_loanStruct=df_loanStruct,
                tot_interest=tot_interest,
                tot_interest_index=tot_interest_index,
                tot_interest_spread=tot_interest_spread,
                tot_amortized=tot_amortized,
                ccy=ccy))
    
  }
  
  

}

my_mortgage_fixed_amount <- mortgage_fixed_amount(amount=amount, mat_mth=mat_mth, index_rate=index_rate, spread=spread, ccy=ccy)


mortgage_fixed_amortization <- function(amount, mat_mth, index_rate, spread, ccy) {
  
  tot_rate <- index_rate + spread
  tane <- index_rate + spread # taxa anual nominal efetiva
  tme_index <- index_rate / 12.0 # taxa mensal efetiva do index
  tme_spread <- spread / 12.0 # taxa mensal efetiva do spread
  tme <- tane / 12.0 # taxa mensal efetiva do spread
  
  cols <- c("months","months_due","amount_due","amount_mortgage","amount_interest","amount_interest_index","amount_interest_spread","amount_amortized_capital")
  df_loanStruct = data.frame(matrix(nrow = mat_mth, ncol = length(cols)))
  colnames(df_loanStruct) <- cols
  
  # or something like...
  # df_loanStruct_2 <- data.frame(months=as.numeric(rep(NA,mat_mth))) (...)
  
  
  df_loanStruct$months <- seq(1:mat_mth)
  df_loanStruct$months_due <- seq(from=mat_mth, to=1, by =-1)
  
  # fill first line
  i <- 1L
  df_loanStruct$amount_due[i] <- amount
  df_loanStruct$amount_amortized_capital[i] <- df_loanStruct$amount_due[i] / df_loanStruct$months_due[i]
  df_loanStruct$amount_interest_index[i] <- tme_index * df_loanStruct$amount_due[i]
  df_loanStruct$amount_interest_spread[i] <- tme_spread * df_loanStruct$amount_due[i]
  df_loanStruct$amount_interest[i] <- tme * df_loanStruct$amount_due[i]
  df_loanStruct$amount_mortgage[i] <- df_loanStruct$amount_amortized_capital[i] + df_loanStruct$amount_interest[i]
  
  
  if(mat_mth == 1) {
    
    tot_interest <- sum(df_loanStruct$amount_interest)
    tot_interest_index <- sum(df_loanStruct$amount_interest_index)
    tot_interest_spread <- sum(df_loanStruct$amount_interest_spread)
    tot_amortized <- sum(df_loanStruct$amount_amortized_capital)
    
    return(list(df_loanStruct=df_loanStruct,
                tot_interest=tot_interest,
                tot_interest_index=tot_interest_index,
                tot_interest_spread=tot_interest_spread,
                tot_amortized=tot_amortized,
                ccy=ccy))
  
  } else {
    
    # fill the rest using a loop
    
    for(i in 2:nrow(df_loanStruct)){
      
      # if(i==150){
      #   df_loanStruct$amount_due[i] <- df_loanStruct$amount_due[i-1] - df_loanStruct$amount_amortized_capital[i-1] - 50000
      # } else {
      #   df_loanStruct$amount_due[i] <- df_loanStruct$amount_due[i-1] - df_loanStruct$amount_amortized_capital[i-1]
      # }
      
      df_loanStruct$amount_due[i] <- df_loanStruct$amount_due[i-1] - df_loanStruct$amount_amortized_capital[i-1]
      df_loanStruct$amount_amortized_capital[i] <- df_loanStruct$amount_due[i] / df_loanStruct$months_due[i]
      df_loanStruct$amount_interest_index[i] <- tme_index * df_loanStruct$amount_due[i]
      df_loanStruct$amount_interest_spread[i] <- tme_spread * df_loanStruct$amount_due[i]
      df_loanStruct$amount_interest[i] <- tme * df_loanStruct$amount_due[i]
      df_loanStruct$amount_mortgage[i] <- df_loanStruct$amount_amortized_capital[i] + df_loanStruct$amount_interest[i]
      
    }
    
    tot_interest <- sum(df_loanStruct$amount_interest)
    tot_interest_index <- sum(df_loanStruct$amount_interest_index)
    tot_interest_spread <- sum(df_loanStruct$amount_interest_spread)
    tot_amortized <- sum(df_loanStruct$amount_amortized_capital)
    
    return(list(df_loanStruct=df_loanStruct,
                tot_interest=tot_interest,
                tot_interest_index=tot_interest_index,
                tot_interest_spread=tot_interest_spread,
                tot_amortized=tot_amortized,
                ccy=ccy))
    
  }
  
  
}


my_mortgage_fixed_amortization <- mortgage_fixed_amortization(amount=amount, mat_mth=mat_mth, index_rate=index_rate, spread=spread, ccy=ccy)


mortgage_fixed_amount_plus_amortization_fixed_struct <- function(amount, mat_mth, index_rate, spread, ccy) {
  
  
  df_mortgage_fixed_amortization <- mortgage_fixed_amortization(amount=amount, mat_mth=mat_mth, index_rate=index_rate, spread=spread, ccy=ccy)$df_loanStruct
  
  tot_rate <- index_rate + spread
  tane <- index_rate + spread # taxa anual nominal efetiva
  tme_index <- index_rate / 12.0 # taxa mensal efetiva do index
  tme_spread <- spread / 12.0 # taxa mensal efetiva do spread
  tme <- tane / 12.0 # taxa mensal efetiva do spread
  
  cols <- c("months","months_due","amount_due","amount_mortgage","amount_interest","amount_interest_index","amount_interest_spread","amount_amortized_capital","amount_extra_amortization")
  df_loanStruct = data.frame(matrix(nrow = mat_mth, ncol = length(cols)))
  colnames(df_loanStruct) <- cols
  
  # or something like...
  # df_loanStruct_2 <- data.frame(months=as.numeric(rep(NA,mat_mth))) (...)
  
  
  df_loanStruct$months <- seq(1:mat_mth)
  df_loanStruct$months_due <- seq(from=mat_mth, to=1, by =-1)
  
  # fill first line
  i <- 1L
  df_loanStruct$amount_due[i] <- amount
  df_loanStruct$amount_mortgage[i] <- tme * df_loanStruct$amount_due[i] / (1-(1+tme)^(-df_loanStruct$months_due[1]))
  df_loanStruct$amount_interest[i] <- tme * df_loanStruct$amount_due[i]
  df_loanStruct$amount_interest_index[i] <- tme_index * df_loanStruct$amount_due[i]
  df_loanStruct$amount_interest_spread[i] <- tme_spread * df_loanStruct$amount_due[i]
  df_loanStruct$amount_amortized_capital[i] <- df_loanStruct$amount_mortgage[i] - df_loanStruct$amount_interest[i]
  
  # add amortization
  df_loanStruct$amount_extra_amortization[i] <- max(df_mortgage_fixed_amortization$amount_amortized_capital[i] - df_loanStruct$amount_amortized_capital[i],0)
  df_loanStruct$amount_mortgage[i] <- df_loanStruct$amount_mortgage[i] + df_loanStruct$amount_extra_amortization[i]
  df_loanStruct$amount_amortized_capital[i] <- df_loanStruct$amount_mortgage[i] - df_loanStruct$amount_interest[i]
  
  
  if(mat_mth == 1) {
    
    tot_interest <- sum(df_loanStruct$amount_interest)
    tot_interest_index <- sum(df_loanStruct$amount_interest_index)
    tot_interest_spread <- sum(df_loanStruct$amount_interest_spread)
    tot_amortized <- sum(df_loanStruct$amount_amortized_capital)
    
    return(list(df_loanStruct=df_loanStruct,
                tot_interest=tot_interest,
                tot_interest_index=tot_interest_index,
                tot_interest_spread=tot_interest_spread,
                tot_amortized=tot_amortized,
                ccy=ccy))
    
  } else
  
  
  
  # fill the rest using a loop
  
  for(i in 2:nrow(df_loanStruct)){
    
    # if(i==150){
    #   df_loanStruct$amount_due[i] <- df_loanStruct$amount_due[i-1] - df_loanStruct$amount_amortized_capital[i-1] - 50000
    # } else {
    #   df_loanStruct$amount_due[i] <- df_loanStruct$amount_due[i-1] - df_loanStruct$amount_amortized_capital[i-1]
    # }
    
    df_loanStruct$amount_due[i] <- df_loanStruct$amount_due[i-1] - df_loanStruct$amount_amortized_capital[i-1] #- 100
    df_loanStruct$amount_mortgage[i] <- tme * df_loanStruct$amount_due[i] / (1-(1+tme)^(-df_loanStruct$months_due[i]))
    df_loanStruct$amount_interest[i] <- tme * df_loanStruct$amount_due[i]
    df_loanStruct$amount_interest_index[i] <- tme_index * df_loanStruct$amount_due[i]
    df_loanStruct$amount_interest_spread[i] <- tme_spread * df_loanStruct$amount_due[i]
    df_loanStruct$amount_amortized_capital[i] <- df_loanStruct$amount_mortgage[i] - df_loanStruct$amount_interest[i]
    
    # add amortization
    df_loanStruct$amount_extra_amortization[i] <- max(df_mortgage_fixed_amortization$amount_amortized_capital[i] - df_loanStruct$amount_amortized_capital[i],0)
    df_loanStruct$amount_mortgage[i] <- df_loanStruct$amount_mortgage[i] + df_loanStruct$amount_extra_amortization[i]
    df_loanStruct$amount_amortized_capital[i] <- df_loanStruct$amount_mortgage[i] - df_loanStruct$amount_interest[i]
  }
  
  tot_interest <- sum(df_loanStruct$amount_interest)
  tot_interest_index <- sum(df_loanStruct$amount_interest_index)
  tot_interest_spread <- sum(df_loanStruct$amount_interest_spread)
  tot_amortized <- sum(df_loanStruct$amount_amortized_capital)
  
  return(list(df_loanStruct=df_loanStruct,
              tot_interest=tot_interest,
              tot_interest_index=tot_interest_index,
              tot_interest_spread=tot_interest_spread,
              tot_amortized=tot_amortized,
              ccy=ccy))
  
}


my_mortgage_fixed_amount_plus_amortization_fixed_struct <- mortgage_fixed_amount_plus_amortization_fixed_struct(amount=amount, mat_mth=mat_mth, index_rate=index_rate, spread=spread, ccy=ccy)



View(my_mortgage_fixed_amount$df_loanStruct)

cat("fixed amount payments:\n")
cat("total interest is:", my_mortgage_fixed_amount$tot_interest, my_mortgage_fixed_amount$ccy,"\n", sep = " ")
cat("total interest refering to index is:", my_mortgage_fixed_amount$tot_interest_index, my_mortgage_fixed_amount$ccy,"\n",sep = " ")
cat("total interest refering to spread is:", my_mortgage_fixed_amount$tot_interest_spread, my_mortgage_fixed_amount$ccy,"\n", sep = " ")
cat("total amortized capital is:", my_mortgage_fixed_amount$tot_amortized, my_mortgage_fixed_amount$ccy ,"\n", sep = " ")
cat("total amount payed is:", my_mortgage_fixed_amount$tot_interest+my_mortgage_fixed_amount$tot_amortized,"\n", sep = " ")
cat("\n")

plot(x = my_mortgage_fixed_amount$df_loanStruct$months, y = my_mortgage_fixed_amount$df_loanStruct$amount_due)
plot(x = my_mortgage_fixed_amount$df_loanStruct$months, y = my_mortgage_fixed_amount$df_loanStruct$amount_interest)


View(my_mortgage_fixed_amortization$df_loanStruct)

cat("fixed interest payments:\n")
cat("total interest is:", my_mortgage_fixed_amortization$tot_interest, my_mortgage_fixed_amortization$ccy,"\n", sep = " ")
cat("total interest refering to index is:", my_mortgage_fixed_amortization$tot_interest_index, my_mortgage_fixed_amortization$ccy,"\n",sep = " ")
cat("total interest refering to spread is:", my_mortgage_fixed_amortization$tot_interest_spread, my_mortgage_fixed_amortization$ccy,"\n", sep = " ")
cat("total amortized capital is:", my_mortgage_fixed_amortization$tot_amortized, my_mortgage_fixed_amortization$ccy ,"\n", sep = " ")
cat("total amount payed is:", my_mortgage_fixed_amortization$tot_interest+my_mortgage_fixed_amortization$tot_amortized,"\n", sep = " ")
cat("\n")


plot(x = my_mortgage_fixed_amortization$df_loanStruct$months, y = my_mortgage_fixed_amortization$df_loanStruct$amount_due)
plot(x = my_mortgage_fixed_amortization$df_loanStruct$months, y = my_mortgage_fixed_amortization$df_loanStruct$amount_interest)


View(my_mortgage_fixed_amount_plus_amortization_fixed_struct$df_loanStruct)

cat("decreasing amount payments with forced amortization from fixed interest stucture:\n")
cat("total interest is:", my_mortgage_fixed_amount_plus_amortization_fixed_struct$tot_interest, my_mortgage_fixed_amount_plus_amortization_fixed_struct$ccy,"\n", sep = " ")
cat("total interest refering to index is:", my_mortgage_fixed_amount_plus_amortization_fixed_struct$tot_interest_index, my_mortgage_fixed_amount_plus_amortization_fixed_struct$ccy,"\n",sep = " ")
cat("total interest refering to spread is:", my_mortgage_fixed_amount_plus_amortization_fixed_struct$tot_interest_spread, my_mortgage_fixed_amount_plus_amortization_fixed_struct$ccy,"\n", sep = " ")
cat("total amortized capital is:", my_mortgage_fixed_amount_plus_amortization_fixed_struct$tot_amortized, my_mortgage_fixed_amount_plus_amortization_fixed_struct$ccy ,"\n", sep = " ")
cat("total amount payed is:", my_mortgage_fixed_amount_plus_amortization_fixed_struct$tot_interest+my_mortgage_fixed_amount_plus_amortization_fixed_struct$tot_amortized,"\n", sep = " ")
cat("\n")

plot(x = my_mortgage_fixed_amount_plus_amortization_fixed_struct$df_loanStruct$months, y = my_mortgage_fixed_amount_plus_amortization_fixed_struct$df_loanStruct$amount_due)
plot(x = my_mortgage_fixed_amount_plus_amortization_fixed_struct$df_loanStruct$months, y = my_mortgage_fixed_amount_plus_amortization_fixed_struct$df_loanStruct$amount_interest)
# 
# 
# ### interest vs maturity ###
# 
# rm(list= ls())
# 
# # https://en.wikipedia.org/wiki/Mortgage_calculator
# # https://clientebancario.bportugal.pt/credito-habitacao
# # https://mitchellt.com/math/2018/08/11/derivation-of-monthly-payment-formula.html
# 
# ccy <- "eur"
# amount <- 300000 #-20000
# # mat_yr <- 30
# #months_gone <- 0
# # mat_mth <- mat_yr * 12 #- months_gone
# mat_mth <- 30 * 12
# index_rate <- (4.25/100) * 0.65
# spread <- 1/100 #0.0
# 
# 
# mortgage_fixed_amount <- function(amount, mat_mth, index_rate, spread, ccy) {
#   
#   tot_rate <- index_rate + spread
#   tane <- index_rate + spread # taxa anual nominal efetiva
#   tme_index <- index_rate / 12.0 # taxa mensal efetiva do index
#   tme_spread <- spread / 12.0 # taxa mensal efetiva do spread
#   tme <- tane / 12.0 # taxa mensal efetiva do spread
#   
#   cols <- c("months","months_due","amount_due","amount_mortgage","amount_interest","amount_interest_index","amount_interest_spread","amount_amortized_capital")
#   df_loanStruct = data.frame(matrix(nrow = mat_mth, ncol = length(cols)))
#   colnames(df_loanStruct) <- cols
#   
#   # or something like...
#   # df_loanStruct_2 <- data.frame(months=as.numeric(rep(NA,mat_mth))) (...)
#   
#   
#   df_loanStruct$months <- seq(1:mat_mth)
#   df_loanStruct$months_due <- seq(from=mat_mth, to=1, by =-1)
#   
#   # fill first line
#   i <- 1L
#   df_loanStruct$amount_due[i] <- amount
#   df_loanStruct$amount_mortgage[i] <- tme * df_loanStruct$amount_due[i] / (1-(1+tme)^(-df_loanStruct$months_due[1]))
#   df_loanStruct$amount_interest[i] <- tme * df_loanStruct$amount_due[i]
#   df_loanStruct$amount_interest_index[i] <- tme_index * df_loanStruct$amount_due[i]
#   df_loanStruct$amount_interest_spread[i] <- tme_spread * df_loanStruct$amount_due[i]
#   df_loanStruct$amount_amortized_capital[i] <- df_loanStruct$amount_mortgage[i] - df_loanStruct$amount_interest[i]
#   
#   # fill the rest using a loop
#   
#   for(i in 2:nrow(df_loanStruct)){
#     
#     # if(i==150){
#     #   df_loanStruct$amount_due[i] <- df_loanStruct$amount_due[i-1] - df_loanStruct$amount_amortized_capital[i-1] - 50000
#     # } else {
#     #   df_loanStruct$amount_due[i] <- df_loanStruct$amount_due[i-1] - df_loanStruct$amount_amortized_capital[i-1]
#     # }
#     
#     df_loanStruct$amount_due[i] <- df_loanStruct$amount_due[i-1] - df_loanStruct$amount_amortized_capital[i-1] #- 100
#     df_loanStruct$amount_mortgage[i] <- tme * df_loanStruct$amount_due[i] / (1-(1+tme)^(-df_loanStruct$months_due[i]))
#     df_loanStruct$amount_interest[i] <- tme * df_loanStruct$amount_due[i]
#     df_loanStruct$amount_interest_index[i] <- tme_index * df_loanStruct$amount_due[i]
#     df_loanStruct$amount_interest_spread[i] <- tme_spread * df_loanStruct$amount_due[i]
#     df_loanStruct$amount_amortized_capital[i] <- df_loanStruct$amount_mortgage[i] - df_loanStruct$amount_interest[i]
#     
#   }
#   
#   tot_interest <- sum(df_loanStruct$amount_interest)
#   tot_interest_index <- sum(df_loanStruct$amount_interest_index)
#   tot_interest_spread <- sum(df_loanStruct$amount_interest_spread)
#   tot_amortized <- sum(df_loanStruct$amount_amortized_capital)
#   
#   return(list(df_loanStruct=df_loanStruct,
#               tot_interest=tot_interest,
#               tot_interest_index=tot_interest_index,
#               tot_interest_spread=tot_interest_spread,
#               tot_amortized=tot_amortized,
#               ccy=ccy))
#   
# }
# 
# # v_interest <- numeric(length = mat_mth)
# # v_maturity <- integer(length = mat_mth)
# # 
# # for(i in 2:mat_mth) {
# #   
# #   v_my_mortgage_fixed_amount <- mortgage_fixed_amount(amount=amount, mat_mth=i, index_rate=index_rate, spread=spread, ccy=ccy)
# #   
# #   v_interest[i] <- v_my_mortgage_fixed_amount$tot_interest
# #   v_maturity[i] <- i
# #   
# # }
# # plot(x = v_maturity, y = v_interest)
# 
# 
# v_maturity <- c(1:30)*12
# v_interest <- numeric(length(v_maturity))
# 
# 
# for(i in 1:length(v_maturity)) {
#   
#   v_my_mortgage_fixed_amount <- mortgage_fixed_amount(amount=amount, mat_mth=v_maturity[i], index_rate=index_rate, spread=spread, ccy=ccy)
#   
#   v_interest[i] <- v_my_mortgage_fixed_amount$tot_interest
#   
# }
# plot(x = v_maturity, y = v_interest)



