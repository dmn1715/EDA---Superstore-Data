# HW 2 Superstore Analysis 


#get data and library
library('tidyverse')
library('tidygeocoder')
library('lubridate')
data = read_csv('superstore_sales.csv')

#trouble shooting tips -- have you tried pivoting longer/shorter? Have you tried switching your x and y axis?

#notes for easy reference
#dplyr verbs & operator
#mutate: adds columns, returns same number of rows
#filter: chooses rows based on criteria (takes boolean )
#select: choose columns based on their name
#summarize: aggregates, returns fewer rows
#group_by: modifies behavior of all other verbs
# operator is pip %>% "and then do"
#pivot_longer (names_to = COLNAME,
  #values_to = whichDataFrame 
#pivot_wider
# %in% --how to check multiple options for filter
#left joins when joining multiple datasets
# comment out multiple lines ctrl + shift+ c
# head(data) 
# colnames(data) 
# View(data)


#fixed order date
data = data %>%
  mutate(fixedorder_date = as.Date(order_date, format = "%m/%d/%y"))



#find amnnt of days between order data and ship date

#isolate order_date, ship_date, ship_mode and region

ship_data = data %>%
  select(order_date, ship_date,ship_mode,region)

#ship_data

sapply(ship_data, mode)  


######################################################################################################
# 1) looking at shipping data. Takeaways: Shipping data looks good. Mean & Median for 1st class goes out in ~ 2 days, 
# same day is working, etc. 


# formate date type for ship_date and order_date
ship_data = ship_data %>%
  mutate(ship_date = as.Date(ship_date, format = "%m/%d/%Y")) %>% #uppercase Y for YYYY(2025) vs y for YY (25)
  mutate(order_date = as.Date(order_date, format = "%m/%d/%Y" )) 


#create new column to find no days btw order date and ship date

ship_data = ship_data %>%
  mutate(days_between = as.numeric(ship_date - order_date))


#region by region, look at different time in shiping btw diff't ship modes
#pick one region, show mean med mode for ship dates for each ship mode 

unique(ship_data$ship_mode)
# 
# ship_data %>%
#   group_by(region) %>%
#   group_by(ship_mode) %>%
#   summarise(modeShip = mode(days_between))
#  
# ship_data
#   


viz1 = ship_data %>%
  group_by(ship_mode) %>%
  summarise(
    medToShip = median(days_between),
    avgShip = mean(days_between)) %>% 
  pivot_longer(medToShip:avgShip)




ggplot(data = viz1, 
       aes(x = ship_mode, 
           y = value,
           color = name)) +
geom_point() +
  labs(title = "Shipping Speed Statistics", 
       subtitle = "Average and Median Shipping Speeds within Range")
 # ggtitle("Shipping Speed Statistics") +
  theme_light()




#######################################################################################################################
# 2) Look at profits by category. Takeaways, we're loosing a lot of money on tables, we loose some money on book cases
# and office supplies. We take in the most profit with copies by a LOT. 


colnames(data)
  
sales_data = data %>%
  select(c(region,category, subcategory, profit)) %>%
 group_by(category, subcategory) %>%
  summarise(avgSales = mean(profit)) %>%
  pivot_longer(avgSales)

#View(sales_data)

ggplot(data = sales_data, 
       aes(y = subcategory,
           x = value,
          fill = value > 0)) +
  geom_col() + 
  labs(title = "Profits by Category", subtitle = "Profits are negative for Tables, Bookcases and Supplies", x = "$ USD") +
  theme_light() +
  facet_wrap("category", scales = "free") #tilde before variable name or just put it in quotes +



#scales free_x, free_y
###################################################################################################################
# 3) Col of profits by area and state. Scales of sales in East and west are higher than central & south. 
# best sales in NY then CA. Net loss in TX, IL, TN, NC, FL, PA, OH, CO, and AZ. , 

colnames(data)

#df = data %>%
#  select(category, subcategory, product_name, quantity) %>%
#  group_by(category)


colnames(df)


# WHICH REGIONS AND STATES ARE MOST PROFITABLE most profitable sates: Cali, NY, 

area_sales= data


area_sales = area_sales %>%
  select(state, sales, quantity, discount, profit, region)


ggplot(data = area_sales,
       aes(x= profit,
           y = state,
           fill = profit > 0)) +
  geom_col() +
  labs(title = "Profit by State", subtitle = "Sales highest in CA, NY  and WA. Net loos of profit in 10 States. ") +
  facet_wrap("region", scales = "free")

##########################################################################################################
## 4) trying to bring in long & lat data for zip codes to create heat map

#install.packages('maps')
library('maps')
#install.packages('ggmap')
library('ggmap')

zip = read_csv('Zip Codes.csv')
data = read.csv("superstore_sales.csv")


#rename 'postal_code' to zip so both files have zip in common, make both class char
data = data %>%
  mutate(ZIP = as.character(postal_code)) %>%
  left_join(zip)


#View(data)

#select columns profit, ZIP, LAT, LNG

viz = data %>%
  group_by(ZIP) %>%
  mutate(sumProfit = sum(profit)) %>%
  select(sumProfit, ZIP, LAT, LNG)



#View(viz)

#ggplot(data = viz, 
#      aes(x = LAT, y = LNG, weight = sumProfit)) +
#  geom_point()



us = map_data("state")


ggplot() +
  geom_polygon(
    data = us,
    aes(x = long, y = lat, group = group),
    fill = "gray90", color = "white"
  ) +
  geom_point(
    data = viz,
    aes(x = LNG, y = LAT, color = sumProfit, size = abs(sumProfit)),
    alpha = 0.7
  ) +
  scale_color_gradient2(low = "red", mid = "white", high = "green", midpoint = 0) +
  coord_fixed(1.3) +
  labs(title = "U.S. Profit by Location",
       x = "Longitude", y = "Latitude",
       color = "SumProfit") +
  theme_minimal()


######################################################################################################################
#5) look at profits and highlight if there's a discount. Superstore's profits go up when there's no discount, but
#looses money on most sales with a discount. 

#colnames(data)
#head(data)          

#read in data
data = read_csv('superstore_sales.csv')


#change date col from str to mmddyyyy
data = data %>%
  mutate(fixedDate = as.Date(order_date, format = "%m/%d/%y")) 



#group by year-month

superstore = data %>%
  mutate(yearMonth = floor_date(fixedDate, "month"),
         discountPrice = ifelse(discount > 0, profit, 0 )) %>%
  group_by(yearMonth) %>%
  summarise(sumProfit = sum(profit), discountPrice = sum(discountPrice)) %>%
  pivot_longer(`sumProfit`: `discountPrice`,
               names_to = "profits",
               values_to = "values")


colnames(superstore)



View(superstore)



#View(superstore)

ggplot(data = superstore,
       aes(x = yearMonth, y = values,
           color = profits)) +
  labs(title = "Sum of Sales for Transactions with Discounts and without Discounts Over Time",
       subtitle = "Superstore looses money on most transactions when customer receives a discount.")  +
  geom_line()+
  geom_point()+
  theme_light() +
  scale_color_manual(values = c('darkred', 'green'))

