###############################################################                                                                             
# Name                                ID                      #   
# MAHMOUD MOHAMED                      214064                 #
#     Project for statistical computing course (STA309)       #
# Supervised by:[DR/ Rowaida Ali & TA/ Amer Ibrahim ]         #
###############################################################

#                                           Fields include:


# Name - The games name

# Platform - Platform of the games release (i.e. PC,PS4, etc.)

# Year - Year of the game's release

# Genre - Genre of the game

# Publisher - Publisher of the game

# NA_Sales - Sales in North America (in millions)

# EU_Sales - Sales in Europe (in millions)

# JP_Sales - Sales in Japan (in millions)

# Other_Sales - Sales in the rest of the world (in millions)

# Global_Sales - Total worldwide sales. 








#                                                    title: VIDEO GAME SALES 🎮 


#First step(cleaning the dataset)

# Read the CSV file
  videogamesales <- read.csv("F:\\college work\\Third Year\\R\\Project\\vgsales.csv")

# Remove rows with Year values "N/A", "2017", and "2020"
  videogamesales <- videogamesales[!(videogamesales$Year %in% c("N/A", "2017", "2020")),]

# Reshape the Data Using gather Function:
  videogamesales <- videogamesales %>% gather(Region, Revenue, 7:10) 
  videogamesales$Region <- factor(videogamesales$Region)





  # ___________________________________________ packages Visualizations and data m______________________________
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  # #install.packages("DT")
  library(DT)
  # #install.packages("wesanderson")
  library(wesanderson)
  #install.packages("cowplot")
  library(cowplot)
  #install.packages("webshot")
  # #webshot::install_phantomjs()
  #install.packages("plotly")
  library(plotly)
  #install.packages("corrplot")
  library(corrplot)
  #install.packages("linewidth")
  library(linewidth)
  #install.packages("sqldf")
  library(sqldf)
  
  
  #______________________________________________________________________________________________________________
  


#___________________________________________________Questions__________________________________________________________


  
  
mycolors <- c("blue", "black", "green", "gray", "yellow", "orange","red","white","purple","maroon" )
mycolors


View(vgsales)





# Heat Maps of Total Revenue by Year and Genre. (data visualization)
      year_genre <- videogamesales %>% 
        group_by(Year, Genre) %>% 
        summarise(TotalRevenue = sum(Revenue)) 
      
      ggplot(year_genre, aes(Genre, Year, fill = TotalRevenue)) +  
        geom_tile(color = "orange") +  
        ggtitle("Total Revenue by Year and Genre")
      
      
      

      
     
      
#________________________________________________________________________________________________________________________
      
#                                                       [Descriptive]                                                         

# Univariate analysis: single variables and does not deal with causes or relationships 
      # such as (central tendency,mean, mode, max, variance, std. frequency dist, charts..)
# Bivariate analysis: two variables and  deals with causes or relationship 
      # such as (corr , relationships , tables , dep and indep variables)
 

      
summary(videogamesales)  

#summary shwos: mean, mode,median, max, min, 1st Qu, median, 3rd Qu...

# 1.For each year, what was the highest-earning genre of video games?(Descriptive)


  top_1 <- videogamesales %>% 
        group_by(Year, Genre) %>% 
        summarize(Revenue = sum(Global_Sales)) %>%
        top_n(1)
      
      # Display the top_1 data frame using datatable
      datatable(top_1)
      
      # Create a bar plot  
      ggplot(top_1, aes(Year, Revenue, fill = Genre)) + 
        geom_bar(stat = "identity") +
        ggtitle("Top Genre by Revenue each Year") +
        
        theme(legend.position = "top") +
        scale_fill_manual(values = mycolors)
      wrap <- videogamesales %>%
        filter (Year >=1997) %>%
        filter (Year < 2017) %>%
        
# 2.What were the best-selling video games in terms of revenue, year after year?(Descriptive)
     
      
      top_Games <- videogamesales %>%
        group_by(Year, Name) %>%
        summarize(Revenue = sum(Global_Sales)) %>%
         # use the DESC() Fn
        arrange(desc(Revenue)) %>%
        top_n(1)
    
    # Display the top_Games data frame using datatable
    datatable(top_Games)
    
    # Create a bar plot
    ggplot(top_Games, aes(Year, Revenue, fill = Name)) + 
      geom_bar(stat = "identity") +
    # Apply a custom theme (assuming it is defined)
      theme(legend.position = "top")
      ggtitle("Total Games by Revenue each year") +
      theme(legend.position = "top")
     
    #>>>>>>> 2006 Wii Sports 

      
# 3.Which platforms generated the most revenue from video games each year?(Descriptive)
      
      top_platforms <- videogamesales %>%
        group_by(Year, Platform) %>%
        summarize(Revenue = sum(Global_Sales)) %>%
        arrange(desc(Revenue)) %>%
        top_n(1)
      
      datatable(top_platforms)
      
      
      # Create a bar plot
       ggplot(top_platforms, aes(Year, Revenue, fill = Platform)) +  
        geom_bar(stat = "identity") +  
        ggtitle("Top Platform by Revenue each year") +  
        theme(legend.position = "top") +  
        scale_fill_manual(values = mycolors)
      
       
       # [Playstation] platform is the most famous in the market for nearly 20 years.
       # when a platform clicks in the market, it goes on to rule for few years.




# 4. Which 10 games generated the highest revenue?(Descriptive)
       
       top_Games <- videogamesales %>%
         group_by(Name) %>%
         summarize(Revenue = sum(Global_Sales), Percentage = Revenue/sum(videogamesales$Global_Sales) * 100) %>%
         arrange(desc(Revenue)) %>%
         head(10)
       
       datatable(top_Games)
       
       # Create a bar plot
         ggplot(top_Games, aes(reorder(Name, Revenue), Revenue, fill = Name)) +  
         geom_bar(stat = "identity") +  
         ggtitle("Top 10 Games by Revenue") +  
         ylab("Revenue in Millions") +  
         xlab("Games") +  
         theme(legend.position = "none") +  
         coord_flip()
       
       
       
       # Wii Sports game has 1% of the total revenue with 82.74 million
       # Grand Theft Auto V (GTA5) coming second with 55.92 million
    
         
         
         
# 5.How much revenue do different regions generate in video game sales?(Descriptive)
         
         by_regions <- videogamesales %>% 
           group_by(Region) %>%
           summarize(TotalRevenue = sum(Revenue), Percentage = TotalRevenue/sum(videogamesales$Revenue) * 100) %>%
           arrange(desc(TotalRevenue))
         
         datatable(by_regions)
         
         ggplot(by_regions, aes(Region, TotalRevenue, fill = Region)) +  
           geom_bar(stat = "identity") +  
           theme_minimal() +  
           ggtitle("Total Revenue by Region") +  
           theme(legend.position = "top")
         
          #North America market contributes 49% of the revenue.
          #Europe contributes 27% of the revenue.
         

        
# 6. What is the Distribution of the Sales Revenue by Year?(Descriptive)
         
         
         ggplot(videogamesales, aes(Year, Revenue)) +
           
           # BOX PLOT
            geom_boxplot(fill = "maroon") +
           scale_y_log10() +
           theme_minimal() +
           ggtitle("Distribution of Sales Revenue - Year") +
           theme(legend.position = "top") +
           coord_flip()
         
         # so many outliers
         # Other_Sales region sales are completely right skewed.
         # While others are also but not as much as Other_Sales    

         
# 7. What is the Distribution of the Sales Revenue by regions?(Descriptive)
         ggplot(videogamesales, aes(Region, Revenue, fill = Region)) +
           geom_boxplot() +
           scale_y_log10() +
           ggtitle("Distribution of Sales Revenue") +
           theme(legend.position = "top") +
           coord_flip()
         
#_____________________________________________________________________________________________________________                  

#                                                    [Exploratory]   

#the structure and components of your dataset, (Preparing Data for Analysis)
#the distributions of individual variables, (Univariate EDA)
#the relationships between two (Bivariate EDA) or more (Multivariate EDA)variables

# 1. How many publishers are in the market and who are the top publishers by number of releases? (Exploratory)
         
         length(unique(videogamesales$Publisher))
         
         by_publishers <- videogamesales %>% group_by(Publisher) %>% summarize(Total = n()) %>% arrange(desc(Total)) %>% head(10)
         by_publishers$Percentage <- by_publishers$Total/dim(videogamesales)[1] * 100
         by_publishers$Publisher <- factor(by_publishers$Publisher)
         
         datatable(by_publishers, filter = "none")
         
         ggplot(by_publishers, aes(reorder(Publisher, Total), Total, fill = Publisher)) +
           geom_bar(stat = "identity") +
           ggtitle("Top 10 Publishers by Number of Releases") +
           theme_minimal() +
           theme(legend.position = "none") +
           xlab("Publisher") +
           
           coord_flip()
         
         
         
         # 577 publishers & Top 10 publishers have published nearly 35% of all the games.
         
         # EA is Top publisher 
         
         
  

               
# 2.How has video game sales revenue changed over time in different regions?(Exploratory)
         
         by_region_year <- videogamesales %>% 
           group_by(Year, Region) %>%
           summarize(TotalRevenue = sum(Revenue)) %>%
           arrange(desc(TotalRevenue))
         by_region_year$Region <- factor(by_region_year$Region)
         by_region_year$Year <- factor(by_region_year$Year)
         
         datatable(by_region_year)
         
         ggplot(by_region_year, aes(Year, TotalRevenue, color = Region)) +
           geom_point(size = 3) +
           ggtitle("Total Revenue by Region and Year") +
           theme(legend.position = "top")
         
         
         
# 3.Which 5 games are the top sellers in each region?(Exploratory)
           
         top_games_region <- videogamesales %>%
           group_by(Region, Name) %>%
           summarize(Revenue = sum(Revenue)) %>%
           arrange(desc(Revenue)) %>%
           top_n(5)
         
         datatable(top_games_region)
         
         ggplot(top_games_region, aes(Region, Revenue, fill = Name)) +
           geom_bar(position = "dodge", stat = "identity") +
           ggtitle("Top 5 Games by Revenue in each Region") +
           ylab("Revenue in Millions") +
           xlab("Region") +
           theme(legend.position = "top")
         


       


#__________________________________________________________________________________________________________
         
#____________________________________________________predictive__________________________________________
         
         
         
         
# 1.How does the platform of release impact sales distribution across different regions,and how might this trend evolve for future releases?"
 # note: predictive or can be used as explanatory        
         
         selected_platform <- "PS4"  
         
         platform_data <- videogamesales %>%
           filter(Platform == selected_platform)
         
         X <- platform_data[, c("NA_Sales", "EU_Sales", "JP_Sales", "Other_Sales")]
         y <- platform_data$Global_Sales
         
         model <- lm(y ~ ., data = X)
         
         coefficients <- coef(model)
         print(coefficients)
         
         new_data <- data.frame(
           NA_Sales = mean(platform_data$NA_Sales),
           EU_Sales = mean(platform_data$EU_Sales),
           JP_Sales = mean(platform_data$JP_Sales),
           Other_Sales = mean(platform_data$Other_Sales)
         )
         
         predicted_sales <- predict(model, newdata = new_data)
         print(predicted_sales)
       

         
#  2.Can we predict the global sales?
         
         #Mean Squared Error,Root Mean Squared Error,R-squared, rsquared#
         set.seed(123)
         
         model <- lm(Global_Sales ~ Platform_Encoded + Genre_Encoded + Publisher_Encoded, data = video_games_data)
         
         predictions <- predict(model, newdata = video_games_data)
         
         mse <- mean((video_games_data$Global_Sales - predictions)^2)
         rmse <- sqrt(mse)
         rsquared <- summary(model)$r.squared
         
         print(paste("Mean Squared Error:", mse))
         print(paste("Root Mean Squared Error:", rmse))
         print(paste("R-squared:", rsquared))
         
         ## sales of video games per year and this code make a table
      
         
         years <- c("2006", "2007", "2008", "2009", "2010", "2011", "2012")
         
         sales_NA <- sapply(years, function(year) sum(video_games_data[video_games_data$Year == as.numeric(year), "NA_Sales"]))
         sales_EU <- sapply(years, function(year) sum(video_games_data[video_games_data$Year == as.numeric(year), "EU_Sales"]))
         sales_JP <- sapply(years, function(year) sum(video_games_data[video_games_data$Year == as.numeric(year), "JP_Sales"]))
         
         sales_data <- data.frame(
           Year = as.factor(years),
           Sales_NA = sales_NA,
           Sales_EU = sales_EU,
           Sales_JP = sales_JP
         )
         
         plot <- plot_ly(data = sales_data, x = ~Year)
         plot <- add_trace(plot, y = ~Sales_NA, name = "North America", type = "scatter", mode = "lines+markers")
         plot <- add_trace(plot, y = ~Sales_EU, name = "Europe", type = "scatter", mode = "lines+markers")
         plot <- add_trace(plot, y = ~Sales_JP, name = "Japan", type = "scatter", mode = "lines+markers")
         
         plot <- layout(
           plot,
           title = "Sales Of Video Games Per Year and Region",
           xaxis = list(title = "Year"),
           yaxis = list(title = "Sales")
         )
         
         plot  
         
         
         table_data <- list(
           c("Sales<br>Year", "NorthAmerica", "Europe", "Japan"),
           c("2006", sum(video_games_data[video_games_data$Year == 2006, "NA_Sales"]),
             sum(video_games_data[video_games_data$Year == 2006, "EU_Sales"]),
             sum(video_games_data[video_games_data$Year == 2006, "JP_Sales"])),
           c("2007", sum(video_games_data[video_games_data$Year == 2007, "NA_Sales"]),
             sum(video_games_data[video_games_data$Year == 2007, "EU_Sales"]),
             sum(video_games_data[video_games_data$Year == 2007, "JP_Sales"])),
           c("2008", sum(video_games_data[video_games_data$Year == 2008, "NA_Sales"]),
             sum(video_games_data[video_games_data$Year == 2008, "EU_Sales"]),
             sum(video_games_data[video_games_data$Year == 2008, "JP_Sales"])),
           c("2009", sum(video_games_data[video_games_data$Year == 2009, "NA_Sales"]),
             sum(video_games_data[video_games_data$Year == 2009, "EU_Sales"]),
             sum(video_games_data[video_games_data$Year == 2009, "JP_Sales"])),
           c("2010", sum(video_games_data[video_games_data$Year == 2010, "NA_Sales"]),
             sum(video_games_data[video_games_data$Year == 2010, "EU_Sales"]),
             sum(video_games_data[video_games_data$Year == 2010, "JP_Sales"])),
           c("2011", sum(video_games_data[video_games_data$Year == 2011, "NA_Sales"]),
             sum(video_games_data[video_games_data$Year == 2011, "EU_Sales"]),
             sum(video_games_data[video_games_data$Year == 2011, "JP_Sales"])),
           c("2012", sum(video_games_data[video_games_data$Year == 2012, "NA_Sales"]),
             sum(video_games_data[video_games_data$Year == 2012, "EU_Sales"]),
             sum(video_games_data[video_games_data$Year == 2012, "JP_Sales"])),
           c("Total", sum(video_games_data$NA_Sales),
             sum(video_games_data$EU_Sales),
             sum(video_games_data$JP_Sales))
         )
         
         fig <- plot_ly(
           type = "table",
           header = list(
             values = ~table_data[[1]],
             align = "center",
             line = list(width = 1),
             fill = list(color = "grey")
           ),
           cells = list(
             values = table_data[-1],
             align = "center",
             line = list(width = 1)
           )
         )
         
         teams <- c("2006", "2007", "2008", "2009", "2010", "2011", "2012")
         GFPG <- c(
           sum(video_games_data[video_games_data$Year == 2006, "SalesOfNA&EU&Jp"]),
           sum(video_games_data[video_games_data$Year == 2007, "SalesOfNA&EU&Jp"]),
           sum(video_games_data[video_games_data$Year == 2008, "SalesOfNA&EU&Jp"]),
           sum(video_games_data[video_games_data$Year == 2009, "SalesOfNA&EU&Jp"]),
           sum(video_games_data[video_games_data$Year == 2010, "SalesOfNA&EU&Jp"]),
           sum(video_games_data[video_games_data$Year == 2011, "SalesOfNA&EU&Jp"]),
           sum(video_games_data[video_games_data$Year == 2012, "SalesOfNA&EU&Jp"])
         )
         
         trace1 <- list(
           x = teams,
           y = GFPG,
           type = "scatter",
           mode = "lines+markers",
           name = "Total Sales Per Year"
         )
         
         fig <- fig %>%
           add_trace(data = trace1) %>%
           layout(
             xaxis2 = list(domain = c(0.6, 1)),
             yaxis2 = list(anchor = "x2", title = "Sales"),
             title = "Sales Of Video Games Per Years"
           )
         
         fig
  
         
         
 # sales of video games per year and this code make a graph
         

         table_data <- list(
           c("Sales<br>Year", "NorthAmerica", "Europe", "Japan"),
           c("2006", sum(video_games_data[video_games_data$Year == 2006, "NA_Sales"]),
             sum(video_games_data[video_games_data$Year == 2006, "EU_Sales"]),
             sum(video_games_data[video_games_data$Year == 2006, "JP_Sales"])),
           c("2007", sum(video_games_data[video_games_data$Year == 2007, "NA_Sales"]),
             sum(video_games_data[video_games_data$Year == 2007, "EU_Sales"]),
             sum(video_games_data[video_games_data$Year == 2007, "JP_Sales"])),
           c("Total", sum(video_games_data[video_games_data$Year %in% c(2007:2012), "NA_Sales"]),
             sum(video_games_data[video_games_data$Year %in% c(2007:2012), "EU_Sales"]),
             sum(video_games_data[video_games_data$Year %in% c(2007:2012), "JP_Sales"]))
         )
         
         fig <- plot_ly(z = table_data, type = "table")
         
         teams <- c('2006', '2007', '2008', '2009', '2010', '2011', '2012')
         
         GFPG <- sapply(teams, function(year) sum(video_games_data[video_games_data$Year == as.numeric(year), 'SalesOfNA&EU&Jp']))
         GAPG <- sapply(teams, function(year) sum(video_games_data[video_games_data$Year == as.numeric(year), 'NA_Sales']))
         GAPG2 <- sapply(teams, function(year) sum(video_games_data[video_games_data$Year == as.numeric(year), 'EU_Sales']))
         GAPG3 <- sapply(teams, function(year) sum(video_games_data[video_games_data$Year == as.numeric(year), 'JP_Sales']))
         
         plot <- plot_ly()
         plot <- add_trace(plot, x = ~teams, y = ~GFPG, name = "Total Sales<br>Per Year", type = "scatter", mode = "lines+markers")
         plot <- add_trace(plot, x = ~teams, y = ~GAPG, name = "Sales<br>North America<br>Per Year", type = "scatter", mode = "lines+markers")
         plot <- add_trace(plot, x = ~teams, y = ~GAPG2, name = "Sales Europe<br>Per Year", type = "scatter", mode = "lines+markers")
         plot <- add_trace(plot, x = ~teams, y = ~GAPG3, name = "Sales<br>in Japan<br>Per Year", type = "scatter", mode = "lines+markers")
         
         plot <- subplot(plot, fig, nrows = 2)
         
         plot <- layout(plot, title = "Sales Of Video Games Per Years", xaxis2 = list(domain = c(0.6, 1)), yaxis2 = list(title = "Sales"))
         
         plot
         
         
         
         
         
#_________________________________________________________________________________________________________________________________________________
         
         
         
#____________________________________________________[inferential]_________________________________________________________________________________
     
         
# 1.Is there a significant correlation between the rank of a video game and the global sales?
         cor(vgsales$Rank,vgsales$Global_Sales)
         
     # -0.43 weak and negative relationship 
         

         
# 2.Does the choice of gaming platform have a statistically significant impact on North American  sales?
         platform_effect_in_NA <- lm(NA_Sales ~ Platform, data = vgsales)
         summary(platform_effect_in_NA)
         
         
         
         
      
         # 1.	Does the Platform (PC, PS4, etc.) significantly impact the Global Sales of video games?
         
         videogamesales %>%
           group_by(Platform) %>%
           summarise(mean = mean(Global_Sales),
                     sd = sd(Global_Sales),
                     N = n()
           )
         
         videogamesales_model <- lm(Global_Sales ~ Platform ,data = videogamesales)
         
         summary(videogamesales_model)
         # Since,R-squared=0.03629 
         # Therefor there is Weak  relationship
         
         
         anova(videogamesales_model)
         
         # H0: μ1 = μ2 = ... = μ31 
         # vs.
         # H1 : Not all means are equal (at least one mean is different from the others)
         
         # At significance level(0.05)
         
         # since, P-value(<2.2e-16) is much smaller than the level of significance (0.05)
         # Therefor, we reject H0 (That population means of all 10 group are equal) and accept H1 (Not all means are equal) 
         
         
         
         # 2.	Does the Genre significantly impact the Revenue of video games?
         
         videogamesales %>%
           group_by(Genre) %>%
           summarise(mean = mean(Revenue),
                     sd = sd(Revenue),
                     N = n()
           )
         
         videogamesales_model2 <- lm(Revenue ~ Genre ,data = videogamesales)
         
         summary(videogamesales_model2)
         # Since,R-squared=0.006804 
         # Therefor there is Weak relationship
         
         anova(videogamesales_model2)
         
         
         # H0: μ1 = μ2 = ... = μ12 
         # vs.
         # H1 : Not all means are equal (at least one mean is different from the others)
         
         # At significance level(0.05)
         
         # since, P-value(<2.2e-16) is much smaller than the level of significance (0.05)
         # Therefor, we reject H0 (That population means of all 12 group are equal) and accept H1 (Not all means are equal) 
         
         
         
         
         # 3.	Do video games revenue differ significantly across regions?
         
         videogamesales %>%
           group_by(Region) %>%
           summarise(mean = mean(Revenue),
                     sd = sd(Revenue),
                     N = n()
           )
         videogamesales_model3 <- lm(Revenue ~ Region ,data = videogamesales)
         
         summary(videogamesales_model3)
         # Since,R-squared=0.02544
         # Therefor there is Weak relationship
         
         
         anova(videogamesales_model3)
         
         # H0: μ1 = μ2 = μ3 = μ4
         # vs.
         # H1 : Not all means are equal (at least one mean is different from the others)
         
         # At significance level(0.05)
         
         # since, P-value(<2.2e-16) is much smaller than the level of significance (0.05)
         # Therefor, we reject H0 (That population means of all 4 group are equal) and accept H1 (Not all means are equal) 
         
         
         # 4. What is the 95% confidence interval for the mean revenue of video games?
         
            t.test(videogamesales$Revenue , conf.level = 0.95)
            # lower interval :  0.1310035  , upper interval : 0.1390302
            
            # Ho :  μ = o 
            # H1 :  μ not equal 0
            # since, P-value(<2.2e-16) is much smaller than the level of significance (0.025)
            # Therefor, we reject H0 (μ = o) and accept H1 (μ not equal 0) 
             
               
         
         # 5. What is the 90% confidence interval for the mean global sales of video games ?
         
            t.test(videogamesales$Global_Sales , conf.level = 0.90)
            # lower interval : 0.5302631  , upper interval : 0.5504230
            
            # Ho :  μ = o 
            # H1 :  μ not equal 0
            # since, P-value(<2.2e-16) is much smaller than the level of significance (0.05)
            # Therefor, we reject H0 (μ = o) and accept H1 (μ not equal 0) 
            
      