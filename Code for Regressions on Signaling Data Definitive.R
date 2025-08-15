
sink("IndustrialofEconomics_analysis.txt")

##########################################################################################################################
#INDUSTRIAL OF ECONOMICS
#Semiconductor market analysis
#Jorge Alfonso Ceballos Nuñez
##########################################################################################################################

# Load necessary libraries
library(readr)
library(dplyr)
library(tidyr)
library(broom)

# Load the data
data <- read_csv("C:/Users/Celra/OneDrive/Escritorio/HALLE DATA SCIENCE/4. Fourth Semester/Industrial of Economics/Signaling_Dataset.csv")

# Convert the Date column to Date format
data$Date <- as.Date(data$Date, format="%d/%m/%Y")

# Reshape the data to long format for stock prices and signals
stock_cols <- grep("_USD$|_WON$|_EUR$|_TWD$|_JPY$", names(data), value=TRUE)
signal_cols <- grep("^S_", names(data), value=TRUE)


# Regressions of OLS, how variables interact between them
  

  #TSMC Simple OLS
      TSMC<-lm(TSMC_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
           S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)

      summary(TSMC)

  
  #INTEL Simple OLS____________________________________________________________________________________________________________________
      INTEL<- lm(INTEL_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
               S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)

      summary(INTEL)

  #Samsung Simple OLS____________________________________________________________________________________________________________________
      SAMSUNG<-lm(Samsung_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)
  
      summary(SAMSUNG)

  #QUALCOMM OLS____________________________________________________________________________________________________________________
      QUALCOMM<-lm(QUALCOMM_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)
  
      summary(QUALCOMM)
  
  
  #Broadcomm_USD OLS____________________________________________________________________________________________________________________
      Broadcomm<-lm(Broadcomm_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                 S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)
  
      summary(Broadcomm)
  
  #NVIDIA_USD OLS____________________________________________________________________________________________________________________
      NVIDIA<-lm(NVIDIA_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                  S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)
  
      summary(NVIDIA)
  
  #SKHYNIX_WON OLS____________________________________________________________________________________________________________________
      SKHYNIX<-lm(SKHYNIX_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
               S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)
  
      summary(SKHYNIX)
  
  #AMD_USD OLS____________________________________________________________________________________________________________________
      AMD<-lm(AMD_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                    S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)
      
      summary(AMD)
      
  #APPLE_USD OLS____________________________________________________________________________________________________________________
      APPLE<-lm(APPLE_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)
      
      summary(APPLE)  
      
  #STMICRO_USD OLS____________________________________________________________________________________________________________________
      STMICRO<-lm(STMICRO_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                  S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)
      
      summary(STMICRO)  

  #INFINEON_EUR OLS____________________________________________________________________________________________________________________
      INFINEON<-lm(INFINEON_EUR ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                    S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)
      
      summary(INFINEON)  
      
  #MICRON_USD OLS____________________________________________________________________________________________________________________
      MICRON<-lm(MICRON_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                     S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)
      
      summary(MICRON)     
    
    
  #MediaTek_USD OLS____________________________________________________________________________________________________________________
      MediaTek<-lm(MediaTek_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                     S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)
      
      summary(MediaTek)            
   
  #nxp_USD OLS____________________________________________________________________________________________________________________
      nxp<-lm(nxp_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                     S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)
      
      summary(nxp)       
      
  #Analog_USD OLS____________________________________________________________________________________________________________________
      Analog<-lm(Analog_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)
      
      summary(Analog)       
      
      
  #Renesas_USD OLS____________________________________________________________________________________________________________________
      Renesas<-lm(Renesas_USD ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                   S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+NASDAQ+SP_500+Others+Regulators,data=data)
      
      summary(Renesas)
      

      
  #NASDAQ____________________________________________________________________________________________________________
      NASDAQ<-lm(NASDAQ ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                    S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+Others+Regulators,data=data)
      
      summary(NASDAQ)
      
  #SP500____________________________________________________________________________________________________________
      SP_500<-lm(SP_500 ~ S_TSMC+S_INTEL+S_Samsung+S_QUALCOMM+S_Broadcomm+S_NVIDIA+S_SKHYNIX+S_AMD+S_APPLE+S_STMICRO+S_INFINEON+
                   S_MICRON+S_MediaTek+S_nxp+S_Analog+S_Renesas+Others+Regulators,data=data)
      
      summary(SP_500)    
      

#To compare the NASDAQ value before and after the AI signaling event (indicated by the Post_AI column), 
# I include an interaction term between Post_AI and the other regressors. 
      #to see how the impact of each variable changes after the AI event.
      
      # Adding an additional model to compare NASDAQ value before and after AI signaling
      #______________________________________________________________________________________________________________________________
      NASDAQ_POST_model <- lm(NASDAQ ~ Post_AI + TSMC_USD + INTEL_USD + Samsung_USD + QUALCOMM_USD + Broadcomm_USD + NVIDIA_USD +
                                      SKHYNIX_USD + AMD_USD + APPLE_USD + STMICRO_USD + INFINEON_EUR + MICRON_USD + MediaTek_USD +
                                      nxp_USD + Analog_USD + Renesas_USD + Others + Regulators, data = data)
      
      # Summary of the comparison model
      summary(NASDAQ_POST_model)

      
      # Adding an additional model to compare S&P value before and after AI signaling  
      #______________________________________________________________________________________________________________________________
     
       # Adding an additional model to compare NASDAQ value before and after AI signaling
      SP_POST_model <- lm(SP_500 ~ Post_AI + TSMC_USD + INTEL_USD + Samsung_USD + QUALCOMM_USD + Broadcomm_USD + NVIDIA_USD +
                                SKHYNIX_USD + AMD_USD + APPLE_USD + STMICRO_USD + INFINEON_EUR + MICRON_USD + MediaTek_USD +
                                nxp_USD + Analog_USD + Renesas_USD + Others + Regulators, data = data)
      
      # Summary of the comparison model
      summary(SP_POST_model)
      
#Post interaction
      
      # Adding an additional model to compare NASDAQ value before and after AI signaling
      #______________________________________________________________________________________________________________________________
      NASDAQPOST <- lm(NASDAQ ~ + TSMC_USD*Post_AI + INTEL_USD*Post_AI + Samsung_USD*Post_AI + QUALCOMM_USD*Post_AI + Broadcomm_USD*Post_AI
                       + NVIDIA_USD*Post_AI + SKHYNIX_USD*Post_AI + AMD_USD*Post_AI + APPLE_USD*Post_AI + STMICRO_USD*Post_AI 
                       + INFINEON_EUR*Post_AI + MICRON_USD*Post_AI + MediaTek_USD*Post_AI +
                                nxp_USD*Post_AI + Analog_USD*Post_AI + Renesas_USD*Post_AI + Others + Regulators, data = data)
      
      # Summary of the comparison model
      summary(NASDAQPOST)
      
      
      # Adding an additional model to compare S&P value before and after AI signaling  
      #______________________________________________________________________________________________________________________________
      
      # Adding an additional model to compare NASDAQ value before and after AI signaling
      SPPOST <- lm(SP_500 ~ TSMC_USD*Post_AI + INTEL_USD*Post_AI + Samsung_USD*Post_AI + QUALCOMM_USD*Post_AI 
                   + Broadcomm_USD*Post_AI + NVIDIA_USD*Post_AI + SKHYNIX_USD*Post_AI + AMD_USD*Post_AI
                   + APPLE_USD*Post_AI + STMICRO_USD*Post_AI + INFINEON_EUR*Post_AI + MICRON_USD*Post_AI + MediaTek_USD*Post_AI +
                            nxp_USD*Post_AI + Analog_USD*Post_AI + Renesas_USD*Post_AI + Others + Regulators, data = data)
      
      # Summary of the comparison model
      summary(SPPOST)     
  
      
#FIXED EFFECTS MODEL
      
      library(plm)
      
      # Load the dataset
      panel_data <- read.csv("Panel_Data_Signaling.csv")
      panel_data <- pdata.frame(panel_data, index = c("Firm", "Day"))
      
      # Convert the Date column to Date format
      panel_data$Day <- as.Date(panel_data$Day, format="%d/%m/%Y")
      
      # Display the structure of the data
      str(data)
      
      #I. ____________________________________________________________________________________________________________________________
      #Market Deterrance: Does the signaling of these top firms in the market cause market deterrence?
      #To test if signaling causes market deterrence, I regress the effect of signaling on market share
      
      # Model for Market Share
      market_deterrence_model <- plm(Market_Share ~ Signal + Post_AI + Revenue + NASDAQ + SP_500 + Others + Regulators + Geo_events, 
                                     data = panel_data, index = c("Firm", "Day"), model = "within")
      
      summary(market_deterrence_model)
      
      
      #II. ___________________________________________________________________________________________________________________________ 
      #Are the companies trying to appear stronger than they are to diminish the entry?
      #To test if companies are trying to appear stronger, I look at the effect of signaling on stock value.
      
      # Model for Stock Value
      strength_appearance_model <- plm(Stock_value ~ Signal + Post_AI + Revenue + NASDAQ + SP_500 + Others + Regulators + Geo_events, 
                                       data = panel_data, index = c("Firm", "Day"), model = "within")
      
      summary(strength_appearance_model)
      
      #III. __________________________________________________________________________________________________________________________
      #Are these companies creating obstacles for market entry? 
      #To test if companies are creating obstacles for market entry, I use the interaction term between signaling and market share.
      
      # Model for Market Entry Obstacles
      market_entry_model <- plm(Stock_value ~ Signal * Market_Share + Post_AI + Revenue + NASDAQ + SP_500 + Others + Regulators + Geo_events, 
                                data = panel_data, index = c("Firm", "Day"), model = "within")
      
      summary(market_entry_model)
      
      #IV. ___________________________________________________________________________________________________________________________
      #Can signaling change actual market share?
      #To see if signaling changes market share, we can directly model market share as a function of signaling.
      
      # Model for Change in Market Share
      change_market_share_model <- plm(Market_Share ~ Signal + Post_AI + Revenue + NASDAQ + SP_500 + Others + Regulators + Geo_events, 
                                       data = panel_data, index = c("Firm", "Day"), model = "within")
      
      summary(change_market_share_model)
      

  #CHANGES IN INDEXES BEFORE AND AFTER AI
      
      #Calculate the mean NASDAQ and S&P 500 values before and after AI signaling:
      means <- panel_data %>%
        group_by(Post_AI) %>%
        summarise(mean_NASDAQ = mean(NASDAQ, na.rm = TRUE),
                  mean_SP500 = mean(SP_500, na.rm = TRUE))
      
      print(means)
      
      #Perform a t-test to compare the means before and after AI signaling:
      # T-test for NASDAQ
      nasdaq_before <- panel_data %>% filter(Post_AI == 0) %>% pull(NASDAQ)
      nasdaq_after <- panel_data %>% filter(Post_AI == 1) %>% pull(NASDAQ)
      t_test_nasdaq <- t.test(nasdaq_before, nasdaq_after)
      print(t_test_nasdaq)
      
      # T-test for S&P 500
      sp500_before <- panel_data %>% filter(Post_AI == 0) %>% pull(SP_500)
      sp500_after <- panel_data %>% filter(Post_AI == 1) %>% pull(SP_500)
      t_test_sp500 <- t.test(sp500_before, sp500_after)
      print(t_test_sp500)
      

sink()      
      