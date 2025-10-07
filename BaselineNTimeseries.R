library(tidyverse)
library(ggplot2)
library(tidyr)
library(readr)
library(viridis) # For the viridis color palette
library(scales)  # For additional color scale options
library(mgcv)
library(tseries)
library(xtable)
library(lmtest)
library(dplyr)
library(zoo)
library(dLagM)
library(sandwich)


####################################################################################
#######################################Baseline Factor Model with Indices###########
####################################################################################

main.path = getwd()
bmw.ret <- read.csv(paste0(main.path, "/BMWReturn.csv"))
bmw.ret$Date <- as.Date(bmw.ret$Date)
index <- read.csv("finalized_combined_interpolated_abbreviated_returns.csv")
index$date <- as.Date(index$date)
bmw.ret.index <- merge(bmw.ret, index, by.x = 'Date', by.y = 'date')
bmw.ret.index[,28:38] <- round(bmw.ret.index[,28:38]*100-bmw.ret.index$RF,2)
bmw.ret.index[,8:11] <- round(bmw.ret.index[,8:11]*100,2)
bmw.ret.index <- bmw.ret.index[,c(1:6,8:11,28:38)]
bmw.ret.index <- bmw.ret.index[,c(1:10,12,13,11,14,21,15,17,16,20,19,18)] 
#Sustainability DividendYieldFocus Extended Leaders MoatFocus Tilt


for(i in 11:21){
  for(j in 7:10){
    formulalm <-  paste0(colnames(bmw.ret.index)[i], " ~ .")
    selset <- c(colnames(bmw.ret.index)[i], "Mkt.RF", "SMB", "HML", "RMW", "CMA", colnames(bmw.ret.index)[j])
    data <- bmw.ret.index %>% dplyr::select(all_of(selset)) %>% `rownames<-`(bmw.ret.index$Date) %>% drop_na() 
    tsdf <- ts.intersect(data.frame(scale(data)))
    modelsus <- lm(formulalm, data = tsdf, dframe = TRUE, na.action = NULL)
    summod <- summary(modelsus)
    tabcoff <- round(t(summod$coefficients[,1]),3)
    tabsig <- round(t(summod$coefficients[,4]),3)<= 0.01
    nday <- length(summod$residuals)
    BP <- as.integer(lmtest::bptest(modelsus)$p.value > 0.01) 
    boolind <- 0
    for(k in 1:20){
      boolind <- boolind + (Box.test(summod$residuals, lag = k, type = 'Ljung-Box')$p.value > 0.01)
    }
    boolind <- as.integer(boolind != 0)
    boolsta <- as.integer((adf.test(summod$residuals)$p.value <= 0.01))
    adj.r.squared <- round(summod$adj.r.squared,3)
    df.iter <- data.frame(index = colnames(bmw.ret.index)[i], tabcoff,  adj.r.squared , nday, boolind, boolsta, BP)
    df.itersig <- data.frame(index = colnames(bmw.ret.index)[i], tabsig,  adj.r.squared , nday, boolind, boolsta, BP) 
    if(i == 11 && j == 7){dfbaseline <- df.iter}else{dfbaseline <- bind_rows(dfbaseline, df.iter)}
    if(i == 11 && j == 7){dfbaselinesig <- df.itersig}else{dfbaselinesig <- bind_rows(dfbaselinesig , df.itersig)}
    if(i == 11 && j == 7){
      dfres <- data.frame(summod$residuals)
    }else{
      dfres <- left_join(rownames_to_column(dfres, var = "rowname"), rownames_to_column(data.frame(summod$residuals), var = "rowname"), by = 'rowname') %>% column_to_rownames('rowname')
    }
  }
}

dfbaselinesig <- dfbaselinesig[,c(1,3:8,14:16,9:13)]
dfbaseline <- dfbaseline[,c(1,3:8,14:16,9:13)]



dfbaseline$index <- gsub("([a-z])([A-Z])", "\\1 \\2", dfbaseline$index)
dfbaseline$index <- gsub("Morningstar ", "", dfbaseline$index)
# Replace duplicates in 'index' with NA, except for the first occurrence
dfbaseline <- dfbaseline %>%
  mutate(index = replace(index, duplicated(index), NA))

# Calculate the number of rows for each unique 'index'
dfbaseline <- dfbaseline %>%
  group_by(index) %>%
  mutate(rows = n()) %>%
  ungroup()

# Prepare the 'index' column for LaTeX \multirow
dfbaseline <- dfbaseline %>%
  mutate(index = if_else(!is.na(index), sprintf("\\multirow{%d}{*}{%s}", rows, index), NA_character_))
# Define the columns to apply the cellcolor condition
columns <- c("Mkt.RF", "SMB", "HML", "RMW", "CMA", "ESGAll", "EAll", "SAll", "GAll")

# Apply the cellcolor condition based on 'dfbaselinesig'
for (col in columns) {
  for (row in 1:nrow(dfbaseline)) {
    if (!is.na(dfbaselinesig[[col]][row]) && dfbaselinesig[[col]][row] == TRUE) {
      dfbaseline[[col]][row] <- paste("\\cellcolor{blue!25}", dfbaseline[[col]][row], sep="")
    }
  }
}

# Replace NA with an empty string or a specific placeholder
dfbaseline[is.na(dfbaseline)] <- ""

# Convert the modified 'dfbaseline' to a LaTeX table
latexTable <- xtable(dfbaseline, include.rownames = FALSE)

# Print the LaTeX table, ensuring LaTeX special characters are correctly handled
print(latexTable, type = "latex", include.rownames = FALSE, sanitize.text.function = function(x) {x})

#Plot Graph

abbv <- c("Market", "Market Ext", "Dividend", "Factor Tilt", "Moat", "Sust", "Sust Ext", "Sust Dividend", "Sust Tilt" ,"Sust Moat","Sust Leaders")
colnames(dfres) <- paste0(rep(abbv, each = 4), rep(c("_ESG","_E","_S","_G"), by = 11)) 

df <- rownames_to_column(dfres[,1:20],'date')
df_long <- pivot_longer(df, cols = -date, names_to = "Variable", values_to = "Value")
df_long <- separate(df_long, col = Variable, into = c("Index", "Sust"), sep = "_")
df_long$Index <- factor(df_long$Index, levels = abbv)
df_long$Sust <- factor(df_long$Sust, levels = c("ESG","E","S","G"))
df_long$date <- as.Date(df_long$date)
ggplot(df_long, aes(x = as.Date(date), y = Value, group = Index)) +
  # geom_rect(aes(xmin = as.Date("2022-03-17"), xmax = as.Date("2023-01-05"), ymin = -3, ymax = 3), 
  #           fill = "gray", alpha = 0.5, inherit.aes = FALSE) +
  geom_line(size = 0.5, color = "#4B9CD3") + # Use viridis color scale
  theme_minimal() + # Modern theme
  labs(x = "Date", y = "Residuals") +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
  facet_grid(Sust ~Index, scales = "free")

ggsave(paste0(main.path, "residualplot1.png"), device = "png", dpi = 600)


df_long <- pivot_longer(rownames_to_column(dfres[,21:44],'date'), cols = -date, names_to = "Variable", values_to = "Value")
df_long <- separate(df_long, col = Variable, into = c("Index", "Sust"), sep = "_")
df_long$Index <- factor(df_long$Index, levels = abbv)
df_long$Sust <- factor(df_long$Sust, levels = c("ESG","E","S","G"))
df_long$date <- as.Date(df_long$date)
ggplot(df_long, aes(x = as.Date(date), y = Value, group = Index)) +
  # geom_rect(aes(xmin = as.Date("2022-03-17"), xmax = as.Date("2023-01-05"), ymin = -3, ymax = 3), 
  #           fill = "gray", alpha = 0.5, inherit.aes = FALSE) +
  geom_line(size = 0.5, color = "#4B9CD3") + # Use viridis color scale
  theme_minimal() + # Modern theme
  labs(x = "Date", y = "Residuals") +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
  facet_grid(Sust ~Index, scales = "free")

ggsave(paste0(main.path, "residualplot2.png"), device = "png", dpi = 600)

#Breush-Pagan test  heteroskedasticity 


#Solve of the Autocorrelation
for(i in 7:10){
  formulalm <-  paste0(colnames(bmw.ret.index)[16], " ~ .")
  selset <- c(colnames(bmw.ret.index)[16], "Mkt.RF", "SMB", "HML", "RMW", "CMA", colnames(bmw.ret.index)[i])
  data <- bmw.ret.index %>% dplyr::select(all_of(selset)) %>% `rownames<-`(bmw.ret.index$Date) %>% drop_na() 
  tsdf <- ts.intersect(data.frame(scale(data)))
  modelsus <- lm(formulalm, data = tsdf, na.action = NULL, )
  summod <- summary(modelsus)
  covmat <- NeweyWest(modelsus)
  coeffs <- summod$coefficients[,1]
  std_errors <- sqrt(diag(covmat))
  test_stats <- coeffs / std_errors
  alpha <- 0.01
  z <- qnorm(1 - alpha/2)
  significant_coeffs <- abs(test_stats) > z
  significant_coeffs_readable <- ifelse(significant_coeffs, "TRUE", "FALSE")
  # Confidence level (95%)
  
  df <- data.frame(
    Estimate = coeffs,
    Std.Error = std_errors,
    t= test_stats,
    Sig = significant_coeffs_readable
  )
  print(df)
}


####################################################################################
#######################################Time Series Factor Model with Indices########
####################################################################################

library(dLagM)


bmw.ret <- read.csv(paste0(main.path, "BMWReturn.csv"))
bmw.ret$Date <- as.Date(bmw.ret$Date)
index <- read.csv("finalized_combined_interpolated_abbreviated_returns.csv")
index$date <- as.Date(index$date)
bmw.ret.index <- merge(bmw.ret, index, by.x = 'Date', by.y = 'date')
bmw.ret.index[,28:38] <- round(bmw.ret.index[,28:38]*100-bmw.ret.index$RF,2)
bmw.ret.index[,8:11] <- round(bmw.ret.index[,8:11]*100,2)
bmw.ret.index <- bmw.ret.index[,c(1:6,8:11,28:38)]
bmw.ret.index <- bmw.ret.index[,c(1:10,12,13,11,14,21,15,17,16,20,19,18)] 
#Sustainability DividendYieldFocus Extended Leaders MoatFocus Tilt
colnames(bmw.ret.index)[7:10] <- c('ESG',"E","S","G") 
abbv <- c("Market", "Market Ext", "Dividend", "Factor Tilt", "Moat", "Sust", "Sust Ext", "Sust Dividend", "Sust Tilt" ,"Sust Moat","Sust Leaders")
colnames(bmw.ret.index)[11:21] <- abbv
# Initialize a list to store CCF results

ccf_results <- list()
lag.max <- 100
for(i in 2:10) {
  for(j in 11:21){
    # Compute CCF and capture output
    ccf_output <- ccf(bmw.ret.index[,j], bmw.ret.index[,i], lag.max = lag.max , plot = FALSE, na.action = na.pass)
    n <- nrow(bmw.ret.index[,c(i,j)] %>% drop_na())
    # Store results in a data frame with identifying information
    ccf_df <- data.frame(
      lag = ccf_output$lag[ccf_output$lag >= 1],
      acf = ccf_output$acf[ccf_output$lag >= 1],
      var1 = names(bmw.ret.index)[i],
      var2 = names(bmw.ret.index)[j],
      LCI = -1/sqrt(n)*2.576,
      UCI =  1/sqrt(n)*2.576
    )
    
    # Add to list
    ccf_results[[paste(names(bmw.ret.index)[i], names(bmw.ret.index)[j], sep = "_vs_")]] <- ccf_df
  }
}

for(j in 11:21){
  # Compute CCF and capture output
  ccf_output <- acf(bmw.ret.index[,j], lag.max = lag.max , plot = FALSE, na.action = na.pass)
  
  # Store results in a data frame with identifying information
  ccf_df <- data.frame(
    lag = ccf_output$lag[ccf_output$lag >= 1],
    acf = ccf_output$acf[ccf_output$lag >= 1],
    var1 = "AR",
    var2 = names(bmw.ret.index)[j],
    LCI = -1/sqrt(sum(!is.na(bmw.ret.index[,j])))*2.576,
    UCI =  1/sqrt(sum(!is.na(bmw.ret.index[,j])))*2.576
  )
  
  # Add to list
  ccf_results[[paste("AR", names(bmw.ret.index)[j], sep = "_vs_")]] <- ccf_df
}


# Combine individual data frames into one
ccf_data <- bind_rows(ccf_results, .id = "pair")
ccf_data$var1 <- factor(ccf_data$var1, levels = c("AR",colnames(bmw.ret.index)[2:10]))
ccf_data$var2 <- factor(ccf_data$var2, levels = colnames(bmw.ret.index)[11:21])


t1 <- subset(ccf_data,var2 %in% colnames(bmw.ret.index)[11:15])
ggplot(t1, aes(x = lag, y = acf)) + 
  geom_hline(aes(yintercept = 0)) +
  #geom_vline(aes(xintercept = 0)) +
  geom_point(size = 0.4) +
  geom_hline(data = t1, aes(yintercept = LCI), linetype = "dashed", color = "red") +
  geom_hline(data = t1, aes(yintercept = UCI), linetype = "dashed", color = "red") +
  geom_segment(mapping = aes(xend = lag, yend = 0), color = "#4B9CD3") +
  facet_grid(var1 ~ var2 , scales = "free") + 
  theme_minimal() + 
  labs(x = "Lag", y = "Cross-Correlation") + 
  theme(axis.text.x = element_text(angle = 90), # Remove major grid lines
        panel.grid.minor = element_blank())

ggsave(paste0(main.path, "ccf1.png"), device = "png", dpi = 600, width = 10, height = 8)

t2 <- subset(ccf_data,var2 %in% colnames(bmw.ret.index)[16:21])
ggplot(t2, aes(x = lag, y = acf)) + 
  geom_hline(aes(yintercept = 0)) + 
  geom_hline(data = t2, aes(yintercept = LCI), linetype = "dashed", color = "red") +
  geom_hline(data = t2, aes(yintercept = UCI), linetype = "dashed", color = "red") +
  geom_segment(mapping = aes(xend = lag, yend = 0), color = "#4B9CD3") +
  geom_point(size = 0.4) +
  facet_grid(var1~ var2, scales = "free") + 
  theme_minimal() + 
  labs(x = "Lag", y = "Cross-Correlation") + 
  theme(axis.text.x = element_text(angle = 90),
        panel.grid.minor = element_blank())
ggsave(paste0(main.path, "ccf2.png"), device = "png", dpi = 600, width = 10, height = 8)



ggplot(subset(ccf_data,var2 %in% colnames(bmw.ret.index)[c(11,13,16,18)]), aes(x = lag, y = acf)) + 
  geom_hline(aes(yintercept = 0)) + 
  #geom_vline(aes(xintercept = 0)) + 
  geom_segment(mapping = aes(xend = lag, yend = 0), color = "#4B9CD3") +
  geom_point(size = 0.4) +
  facet_grid(var1~ var2, scales = "free") + 
  theme_minimal() + 
  labs(x = "Lag", y = "Cross-Correlation") + 
  theme(axis.text.x = element_text(angle = 90),
        panel.grid.minor = element_blank())
ggsave(paste0(main.path, "ccfselect.png"), device = "png", dpi = 600, width = 10, height = 8)



#############################################################################################


lagmat <- matrix(0,10,11)
dimnames(lagmat) <- list(c(colnames(bmw.ret.index[2:10]), "AR"), abbv)
lagmatp <- lagmat
lagmax <- 120
for(i in 2:10){
  for(j in 11:21){
    df <- bmw.ret.index[,c(i,j)] %>% drop_na()
    cc <- ccf(df[,2], df[,1], lag.max = lagmax, plot = F)
    cp <- cc$acf[(lagmax+1):length(cc$acf)]
    lagmat[i-1,j-10] <- which.max(cp)
    lagmatp[i-1,j-10] <- as.integer(1/sqrt(nrow(df))*2.576 <= abs(cp[which.max(cp)]))
  }
}
for(j in 11:21){
  df <- bmw.ret.index[,j,drop = F] %>% drop_na()
  cc <- ccf(df,df, lag.max = lagmax, na.action = na.pass, plot = F)
  cp <- cc$acf[(lagmax+1):length(cc$acf)]
  lagmat[nrow(lagmat), j-10] <- which.max(cp)
  lagmatp[nrow(lagmat), j-10] <- as.integer(1/sqrt(nrow(df))*2.576 <= abs(cp[which.max(cp)]))
}

lagmat <- lagmat[c(nrow(lagmat),1:(nrow(lagmat)-1)),]
lagmatp <- lagmatp[c(nrow(lagmatp),1:(nrow(lagmatp)-1)),]
# Convert the modified 'dfbaseline' to a LaTeX table
latexTable <- xtable(lagmat - 1, include.rownames = T, digits = 0)

# Print the LaTeX table, ensuring LaTeX special characters are correctly handled
print(latexTable, type = "latex", include.rownames = T, sanitize.text.function = function(x) {x})


lagmatsecond <- matrix(0,10,11)
dimnames(lagmatsecond) <- list(c(colnames(bmw.ret.index[2:10]), "AR"), abbv)
lagmatps <- lagmatsecond
lagmax <- 120
for(i in 2:10){
  for(j in 11:21){
    df <- bmw.ret.index[,c(i,j)] %>% drop_na()
    cc <- ccf(df[,2], df[,1], lag.max = lagmax, na.action = na.pass, plot = F)
    cp <- cc$acf[(lagmax+1):length(cc$acf)]
    second_largest_index <- order(cp, decreasing = TRUE)[2]
    lagmatsecond[i-1,j-10] <- second_largest_index
    lagmatps[i-1,j-10] <- as.integer(1/sqrt(nrow(df))*2.576 <= abs(cp[which.max(order(cp, decreasing = TRUE)[2])]))
  }
}
for(j in 11:21){
  df <- bmw.ret.index[,j, drop = F] %>% drop_na()
  cc <- ccf(df, df, lag.max = lagmax, na.action = na.pass, plot = F)
  cp <- cc$acf[(lagmax+1):length(cc$acf)]
  second_largest_index <- order(cp, decreasing = TRUE)[2]
  lagmatsecond[nrow(lagmatsecond),j-10] <- second_largest_index
  lagmatps[nrow(lagmatsecond),j-10] <- as.integer(1/sqrt(nrow(df))*2.576 <= abs(cp[order(cp, decreasing = TRUE)[2]]))
}

lagmatsecond <- lagmatsecond[c(nrow(lagmatsecond),1:(nrow(lagmatsecond)-1)),]
lagmatps <- lagmatps [c(nrow(lagmatps ),1:(nrow(lagmatps)-1)),]

# Convert the modified 'dfbaseline' to a LaTeX table
latexTable <- xtable(lagmatsecond - 1, include.rownames = T, digits = 0)

# Print the LaTeX table, ensuring LaTeX special characters are correctly handled
print(latexTable, type = "latex", include.rownames = T, sanitize.text.function = function(x) {x})


########################################################################################################

colnames(bmw.ret.index)[7:10] <- c('ESG',"E","S","G") 
colnames(bmw.ret.index) <- gsub(" ", "",colnames(bmw.ret.index))
varfac <- colnames(bmw.ret.index)
esttab1 <- c()
ptab1 <- c()
esttab2 <- c()
ptab2 <- c()

for(i in 11:21){
  for(j in 7:10){
    regf <- as.formula(paste0(varfac[i], "~ Mkt.RF + SMB + HML + RMW + CMA + ", varfac[j]))
    sellag <- data.frame(FL = lagmat[,i-10], SL = lagmatsecond[,i-10]) - 1
    sellag_list <- split(sellag, row.names(sellag))
    removea <- lapply(sellag_list, function(x) setdiff(0:120, x))
    remove <- list(p = removea[-1] , q = removea[[1]])
    df <- data.frame(bmw.ret.index[,c(2:10,i)]) %>% drop_na() %>% scale() %>% data.frame()
    model.ardlDlm  <- ardlDlm(regf, data = df, p = 120 , q = 120, remove = remove)
    tabs <- summary(model.ardlDlm)
    coff <- data.frame(tabs$coefficients) %>% rownames_to_column('Factor')
    bools <- (sellag$FL > sellag$SL)[-1]
    names(bools) <- rownames(sellag)[-1]
    boolsn <- c(bools[1:5], bools[varfac[j]])
    for(k in 1:(length(boolsn))) {
      if(boolsn[k]) { # Check to ensure 'k+1' does not exceed number of rows
        temp <- coff[2*k, ]
        coff[2*k, ] <- coff[2*k+1, ]
        coff[2*k+1, ] <- temp
      }
    }
    cofft <- coff[c(nrow(coff),2:(nrow(coff)-1)),c(2,5)] %>% t() %>% round(3)
    cofft1 <-  data.frame(Index = varfac[i], cofft[,seq(2,ncol(cofft ),2)])
    cofft2 <-  data.frame(Index = varfac[i], cofft[,c(1,seq(3,ncol(cofft ),2))])
    colnames(cofft1) <- c("Index", "Mkt.RF", "SMB", "HML", "RMW", "CMA",  varfac[j])
    colnames(cofft2) <- c("Index","AR","Mkt.RF", "SMB", "HML", "RMW", "CMA",  varfac[j])
    cofft1$adj.r.squared <- round(tabs$adj.r.squared,3)
    cofft1$BP <- as.integer(lmtest::bptest(tabs)$p.value > 0.01)
    boolind <- 0
    for(l in 1:20){
      boolind <- boolind + (Box.test(tabs$residuals, lag = l, type = 'Ljung-Box')$p.value > 0.01)
    }
    cofft1$boolind <- as.integer(boolind != 0)
    cofft1$boolsta <- as.integer((adf.test(tabs$residuals)$p.value <= 0.01))
    esttab1 <- bind_rows(esttab1, cofft1[1,])
    ptab1 <- bind_rows(ptab1, cofft1[2,])
    esttab2 <- bind_rows(esttab2, cofft2[1,])
    ptab2 <- bind_rows(ptab2, cofft2[2,])
  }
}



esttab1 <- esttab1[,c(1:7,12:14,8,10,11,9)]
esttab2
ptab1 <- ptab1[,c(1:7,12:14,8,10,11,9)]
ptab2 


esttab1$Index <- gsub("([a-z])([A-Z])", "\\1 \\2", esttab1$Index)
# Replace duplicates in 'index' with NA, except for the first occurrence
esttab1 <- esttab1 %>%
  mutate(Index = replace(Index, duplicated(Index), NA))

# Calculate the number of rows for each unique 'index'
esttab1 <- esttab1 %>%
  group_by(Index) %>%
  mutate(rows = n()) %>%
  ungroup()

# Prepare the 'index' column for LaTeX \multirow
esttab1 <- esttab1 %>%
  mutate(Index = if_else(!is.na(Index), sprintf("\\multirow{%d}{*}{%s}", rows, Index), NA_character_))
# Define the columns to apply the cellcolor condition
columns <- c("Mkt.RF", "SMB", "HML", "RMW", "CMA", "ESG", "E", "S", "G")

# Apply the cellcolor condition based on 'dfbaselinesig'
for (col in columns) {
  for (row in 1:nrow(esttab1)) {
    if (!is.na(ptab1[[col]][row]) && ptab1[[col]][row] <= 0.01) {
      esttab1[[col]][row] <- paste("\\cellcolor{blue!25}", esttab1[[col]][row], sep="")
    }
  }
}
esttab1 <- data.frame(esttab1)
# Replace NA with an empty string or a specific placeholder

esttab1[is.na(esttab1)] <- ""

# Convert the modified 'dfbaseline' to a LaTeX table
latexTable <- xtable(esttab1, include.rownames = FALSE)

# Print the LaTeX table, ensuring LaTeX special characters are correctly handled
print(latexTable, type = "latex", include.rownames = FALSE, sanitize.text.function = function(x) {x})


##################################


esttab2$Index <- gsub("([a-z])([A-Z])", "\\1 \\2", esttab2$Index)
# Replace duplicates in 'index' with NA, except for the first occurrence
esttab2 <- esttab2 %>%
  mutate(Index = replace(Index, duplicated(Index), NA))

# Calculate the number of rows for each unique 'index'
esttab2 <- esttab2 %>%
  group_by(Index) %>%
  mutate(rows = n()) %>%
  ungroup()

# Prepare the 'index' column for LaTeX \multirow
esttab2 <- esttab2 %>%
  mutate(Index = if_else(!is.na(Index), sprintf("\\multirow{%d}{*}{%s}", rows, Index), NA_character_))
# Define the columns to apply the cellcolor condition
columns <- c("AR","Mkt.RF", "SMB", "HML", "RMW", "CMA", "ESG", "E", "S", "G")

# Apply the cellcolor condition based on 'dfbaselinesig'
for (col in columns) {
  for (row in 1:nrow(esttab2)) {
    if (!is.na(ptab2[[col]][row]) && ptab2[[col]][row] <= 0.01) {
      esttab2[[col]][row] <- paste("\\cellcolor{blue!25}", esttab2[[col]][row], sep="")
    }
  }
}
esttab2 <- data.frame(esttab2)
# Replace NA with an empty string or a specific placeholder

esttab2[is.na(esttab2)] <- ""

# Convert the modified 'dfbaseline' to a LaTeX table
latexTable <- xtable(esttab2, include.rownames = FALSE)

# Print the LaTeX table, ensuring LaTeX special characters are correctly handled
print(latexTable, type = "latex", include.rownames = FALSE, sanitize.text.function = function(x) {x})

