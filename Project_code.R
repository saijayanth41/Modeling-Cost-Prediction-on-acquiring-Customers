#packages
library(ggplot2)
library(dplyr)
library(caret)
library(EnvStats)
library(forcats)
library(CatEncoders)
library(ggpubr)
library(Metrics)
library(corrr)
library(earth)

#reading data
file <- read.csv("/Users/sanojdoddapaneni/Downloads/media prediction and its cost.csv")
head(file)
set.seed(42)

#splitting data into train and test
sample <- sample(c(TRUE, FALSE), nrow(file), replace=TRUE, prob=c(0.8,0.2))
train  <- file[sample, ]
test   <- file[!sample, ]

##pre processing

#checking the number of factors in each categorical attribute
for (i in 1:ncol(train)){
  if (is.character(train[[i]])){
    print(paste(colnames(train)[i], ' ', length(unique(train[[i]]))))
    
  }
}

#normalizing the data
process <- preProcess(dplyr::select(train, c('store_sqft','grocery_sqft', 'frozen_sqft', 'meat_sqft', "gross_weight","net_weight",'store_sales.in.millions.','store_cost.in.millions.', 'SRP')), method=c("range"))
train <- predict(process, train)
test <- predict(process, test)

#train<-dplyr::select(train,-c("frozen_sqft","store_cost.in.millions.","avg_cars_at.home.approx.","SRP","net_weight","grocery_sqft","meat_sqft"))
#test<-dplyr::select(test,-c("frozen_sqft","store_cost.in.millions.","avg_cars_at.home.approx.","SRP","net_weight","grocery_sqft","meat_sqft"))

colnames(train)

#plotting correlation for the numerical attributes
dplyr::select(train, -c("coffee_bar","video_store","salad_bar","prepared_food","florist", 'low_fat', 
                        'low_fat')) %>% 
  select_if(is.numeric) %>%
  corrr::correlate() %>% 
  corrr::rplot() + 
  scale_x_discrete(guide = guide_axis(angle = 90)) + 
  labs(title = "correlation of numerical attrributes") +
  theme(plot.title = element_text(hjust = 0.5))

#plotting a histogram for different attributes to find skewness
par(mfrow = c(3,3))
for(col in c('store_sqft','grocery_sqft', 'frozen_sqft', 'meat_sqft', "gross_weight","net_weight",
             'store_sales.in.millions.','store_cost.in.millions.', 'SRP')){
  hist(train[[col]], main = col, xlab = col)
}

#performing skewness on the store cost in millions
b <- boxcox(train$store_cost.in.millions.+0.001, optimize = T, lambda = c(-3, 3))
b$lambda
train$store_cost.in.millions. <- (train$store_cost.in.millions.^b$lambda - 1)/b$lambda
test$store_cost.in.millions. <- (test$store_cost.in.millions.^b$lambda - 1)/b$lambda

#performing principal component analysis on the correlated attributes
pca_temp1 <- prcomp(train[, c('store_sqft','grocery_sqft', 'frozen_sqft', 'meat_sqft')])
summary(pca_temp1)
train[, c('PCA_sqft1', 'PCA_sqft2')] <- pca_temp1$x[, c('PC1', 'PC2')]
test[, c('PCA_sqft1', 'PCA_sqft2')] <- predict(pca_temp1, test)[, c('PC1', 'PC2')]
train <- dplyr::select(train, -c('store_sqft','grocery_sqft', 'frozen_sqft', 'meat_sqft'))
test <- dplyr::select(test, -c('store_sqft','grocery_sqft', 'frozen_sqft', 'meat_sqft'))

pca_temp2 <- prcomp(train[, c('store_sales.in.millions.','store_cost.in.millions.', 'SRP')])
summary(pca_temp2)
train[, c('PCA_store1', 'PCA_Store2')] <- pca_temp2$x[, c('PC1', 'PC2')]
test[, c('PCA_store1', 'PCA_Store2')] <- predict(pca_temp2, test)[, c('PC1', 'PC2')]
train <- dplyr::select(train, -c('store_sales.in.millions.','store_cost.in.millions.', 'SRP'))
test <- dplyr::select(test, -c('store_sales.in.millions.','store_cost.in.millions.', 'SRP'))

pca_temp3 <- prcomp(train[, c("gross_weight","net_weight")])
summary(pca_temp3)
train[, c('PCA_Weight')] <- pca_temp3$x[, c('PC1')]
test[, c('PCA_Weight')] <- predict(pca_temp3, test)[, c('PC1')]
train <- dplyr::select(train, -c("gross_weight","net_weight"))
test <- dplyr::select(test, -c("gross_weight","net_weight"))

# for (x in c('PCA_store1','PCA_Store2'))
# {
#   value = train[,x][train[,x] %in% boxplot.stats(train[,x])$out]
#   train[,x][train[,x] %in% value]
# } 

#perofrming mean imputation on PCA_store1 and PCA_Strore2
train$PCA_store1[is.na(train$PCA_store1)]<-mean(train$PCA_store1,na.rm=TRUE)
train$PCA_store1[is.na(train$PCA_Store2)]<-mean(train$PCA_Store2,na.rm=TRUE)

#removing 'avg_cars_at.home.approx..1' as it is a duplicate of 'avg_cars_at.home.approx.'
sum(train$avg_cars_at.home.approx. != train$avg_cars_at.home.approx..1)
train <- dplyr::select(train, -c('avg_cars_at.home.approx..1'))
test <- dplyr::select(test, -c('avg_cars_at.home.approx..1'))


train %>% group_by(num_children_at_home) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = num_children_at_home, y = avg_cost)) + geom_point()

ggplot(data = train, aes( x= num_children_at_home, fill = as.factor(num_children_at_home))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1)

#Categorical variables
par(mfrow = c(3,3))
for(col in c('food_family','sales_country', 'marital_status', 'gender', "education","member_card",
             'occupation','houseowner', 'store_type')){
  plot(factor(train[[col]]))
}

#plotting categorical variables for documentation
#start
cst1 <- train %>% group_by(food_family) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = food_family, y= avg_cost,fill=(as.factor(food_family))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 2), vjust=1.6))

cst2 <- train %>% group_by(sales_country) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = sales_country, y = avg_cost,fill=(as.factor(sales_country))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 2), vjust=1.6))

cst3 <- train %>% group_by(marital_status) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = marital_status, y = avg_cost,fill=(as.factor(marital_status))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 2), vjust=1.6))

cst4 <- train %>% group_by(gender) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = gender, y = avg_cost,fill=(as.factor(gender))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 2), vjust=1.6))

cst5 <- train %>% group_by(education) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = education, y = avg_cost,fill=(as.factor(education))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 2), vjust=1.6))

cst6 <- train %>% group_by(member_card) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = member_card, y = avg_cost,fill=(as.factor(member_card))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 2), vjust=1.6))

cst7 <- train %>% group_by(occupation) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = occupation, y = avg_cost,fill=(as.factor(occupation))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 2), vjust=1.6))

cst8 <- train %>% group_by(houseowner) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = houseowner, y = avg_cost,fill=(as.factor(houseowner))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 2), vjust=1.6))

cst9 <- train %>% group_by(store_type) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = store_type, y = avg_cost,fill=(as.factor(store_type))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 2), vjust=1.6))

ggarrange(cst1, cst2, cst3, cst4, cst5, cst6, cst7, cst8, cst9, ncol = 3, nrow = 3)
#end

#fct_collapse is not required for below columns since the below attributes have 
#less than or equal to 5 factors
# 1) food_family  2)sales_country   3)marital_status   4)gender 5)education   6)member_card  
# 7) "occupation  8)houseowner 9)store_type


#checking food family, removing the attribute for 0.6 difference
cnt <- ggplot(data = train, aes( x= food_family , fill = as.factor(food_family))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(food_family) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = food_family, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

train <- dplyr::select(train, -c('food_family'))
test <- dplyr::select(test, -c('food_family'))

#checking sales_country, not removing and not combine because of only three factors
cnt <- ggplot(data = train, aes( x= sales_country , fill = as.factor(sales_country))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(sales_country) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = sales_country, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

#checking marital_status ,removing the attribute because the less is difference than 1
cnt <- ggplot(data = train, aes( x= marital_status , fill = as.factor(marital_status))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(marital_status) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = marital_status, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

train <- dplyr::select(train, -c('marital_status'))
test <- dplyr::select(test, -c('marital_status'))

#checking gender ,removing the attribute because of the least difference
cnt <- ggplot(data = train, aes( x= gender , fill = as.factor(gender))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(gender) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = gender, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

train <- dplyr::select(train, -c('gender'))
test <- dplyr::select(test, -c('gender'))

#checking education, not removing and not combining because of 5 factors
cnt <- ggplot(data = train, aes( x= education , fill = as.factor(education))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(education) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = education, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

#checking member_card, not removing and not combining because of 4 factors
cnt <- ggplot(data = train, aes( x= member_card , fill = as.factor(member_card))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(member_card) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = member_card, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

#checking occupation, not removing and not combining because of 4 factors
cnt <- ggplot(data = train, aes( x= occupation , fill = as.factor(occupation))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(occupation) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = occupation, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

#checking houseowner, removing because of less difference
cnt <- ggplot(data = train, aes( x= houseowner , fill = as.factor(houseowner))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(houseowner) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = houseowner, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

train <- dplyr::select(train, -c('houseowner'))
test <- dplyr::select(test, -c('houseowner'))

#checking avg..yearly_income, not combing the factors
cnt <- ggplot(data = train, aes( x= avg..yearly_income , fill = as.factor(avg..yearly_income))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(avg..yearly_income) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = avg..yearly_income, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

#checking store_type, not removing and not combining because of 5 factors
cnt <- ggplot(data = train, aes( x= store_type, fill = as.factor(store_type))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(legend.position = "none",plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(store_type) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = store_type, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

#checking store_city
cnt <- ggplot(data = train, aes( x= store_city, fill = as.factor(store_city)),show.legend = FALSE) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(store_city) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = store_city, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

train[train$store_city == 'Acapulco' | train$store_city == 'Bremerton' | train$store_city == 'Tacoma', 'store_city'] <- 'store_city_mean<100'
train[train$store_city == 'Beverly Hills' | train$store_city == 'Los Angeles' | train$store_city == 'Orizaba' | train$store_city == 'Vancouver','store_city' ] <- 'store_city_mean>100'
train[train$store_city == 'Bellingham' | train$store_city == 'Camacho' | train$store_city == 'Guadalajara' | train$store_city == 'Hidalgo' | train$store_city == 'Portland' | train$store_city == 'San Francisco','store_city'] <- 'store_city_mean~105'

test[test$store_city == 'Acapulco' | test$store_city == 'Bremerton' | test$store_city == 'Tacoma', 'store_city'] <- 'store_city_mean<100'
test[test$store_city == 'Beverly Hills' | test$store_city == 'Los Angeles' | test$store_city == 'Orizaba' | test$store_city == 'Vancouver','store_city' ] <- 'store_city_mean>100'
test[test$store_city == 'Bellingham' | test$store_city == 'Camacho' | test$store_city == 'Guadalajara' | test$store_city == 'Hidalgo' | test$store_city == 'Portland' | test$store_city == 'San Francisco','store_city'] <- 'store_city_mean~105'

unique(train$store_city)

#checking store_state
cnt <- ggplot(data = train, aes( x= store_state, fill = as.factor(store_state))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(legend.position = "none",plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(store_state) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = store_state, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)
unique(train$store_state)

train[train$store_state == 'DF','store_state']<-'store_state_mean~118'
train[train$store_state == 'Guerrero',"store_state"]<-'store_state_mean~97'
train[train$store_state == 'OR',"store_state"]<-'store_state_mean~95'
train[train$store_state == 'Yucatan',"store_state"]<-'store_state_mean~90'
train[train$store_state == 'BC' | train$store_state == 'CA' | train$store_state == 'WA'| train$store_state == 'Veracruz', 'store_state'] <- 'store_state_mean~100'
train[train$store_state == 'Jalisco' | train$store_state == 'Zacatecas', 'store_state'] <- 'store_state_mean~105'

test[test$store_state == 'DF',"store_state"]<-'store_state_mean~118'
test[test$store_state == 'Guerrero',"store_state"]<-'store_state_mean~97'
test[test$store_state == 'OR',"store_state"]<-'store_state_mean~95'
test[test$store_state == 'Yucatan',"store_state"]<-'store_state_mean~90'
test[test$store_state == 'BC' | test$store_state == 'CA' | test$store_state == 'WA'| test$store_state == 'Veracruz', 'store_state'] <- 'store_state_mean~100'
test[test$store_state == 'Jalisco' | test$store_state == 'Zacatecas', 'store_state'] <- 'store_state_mean~105'

#checking media_type
cnt <- ggplot(data = train, aes( x= media_type, fill = as.factor(media_type))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(media_type) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = media_type, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

unique(train$media_type)
train[train$media_type == 'Cash Register Handout','media_type']<-'media_type~115'
train[train$media_type == 'Radio','media_type']<-'media_type~97'
train[train$media_type == 'TV','media_type']<-'media_type~85'
train[train$media_type == 'Street Handout','media_type']<-'media_type~108'
train[train$media_type == 'Daily Paper' | train$media_type == 'Daily Paper, Radio, TV'| train$media_type == 'Sunday Paper, Radio, TV', 'media_type'] <- 'media_type~90'
train[train$media_type == 'Bulk Mail' | train$media_type == 'Product Attachment'| train$media_type == 'Sunday Paper, Radio', 'media_type'] <- 'media_type~105'
train[train$media_type == 'Daily Paper, Radio' | train$media_type == 'In-Store Coupon'| train$media_type == 'Sunday Paper','media_type'] <- 'media_type~100'

test[test$media_type == 'Cash Register Handout','media_type']<-'media_type~115'
test[test$media_type == 'Radio','media_type']<-'media_type~97'
test[test$media_type == 'TV','media_type']<-'media_type~85'
test[test$media_type == 'Street Handout','media_type']<-'media_type~108'
test[test$media_type == 'Daily Paper' | test$media_type == 'Daily Paper, Radio, TV'| test$media_type == 'Sunday Paper, Radio, TV', 'media_type'] <- 'media_type~90'
test[test$media_type == 'Bulk Mail' | test$media_type == 'Product Attachment'| test$media_type == 'Sunday Paper, Radio', 'media_type'] <- 'media_type~105'
test[test$media_type == 'Daily Paper, Radio' | test$media_type == 'In-Store Coupon'| test$media_type == 'Sunday Paper','media_type'] <- 'media_type~100'

#food_category
fct_count(train$food_category,sort=TRUE)

temp<-train %>% group_by(food_category) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost))

temp <-temp %>%
  mutate(food_cat=case_when(
    avg_cost >101 ~ "food_category>101",
    avg_cost >100 & avg_cost <101 ~ "food_category_100-101",
    avg_cost >99.5 & avg_cost <100 ~ "food_category_99.5-100",
    avg_cost >99 & avg_cost <99.5 ~ "food_category_99-99.5",
    avg_cost >98.5 & avg_cost <99 ~ "food_category_98.5-99",
    avg_cost >98 & avg_cost <98.5 ~ "food_category_98-98.5",
    avg_cost >97.5 & avg_cost <98 ~ "food_category_97.5-98",
    avg_cost >97 & avg_cost <97.5 ~ "food_category_97-97.5",
    avg_cost <97 ~ "food_category<97"))

temp_new <- merge(temp, train, by = 'food_category')
train <- dplyr::select(temp_new, -c('food_category', 'avg_cost'))
names(train)[names(train) == 'food_cat'] <- 'food_category'

temp_new <- merge(temp, test, by = 'food_category')
test <- dplyr::select(temp_new, -c('food_category', 'avg_cost'))
names(test)[names(test) == 'food_cat'] <- 'food_category'

cnt <- ggplot(data = train, aes( x= food_category, fill = as.factor(food_category))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(food_category) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = food_category, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

#food_department
fct_count(train$food_department,sort=TRUE)

temp<-train %>% group_by(food_department) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost))
temp <-temp %>%
  mutate(food_dep=case_when(
    avg_cost >100 ~ "food_department>100",
    avg_cost >99.5 & avg_cost <100 ~ "food_department_99.5-100",
    avg_cost >99 & avg_cost <99.5 ~ "food_department_99-99.5",
    avg_cost >98.5 & avg_cost <99 ~ "food_department_98.5-99",
    avg_cost >98 & avg_cost <98.5 ~ "food_department_98-98.5",
    avg_cost <98 ~ "food_department<98"))

temp_new <- merge(temp, train, by = 'food_department')
train <- dplyr::select(temp_new, -c('food_department', 'avg_cost'))
names(train)[names(train) == 'food_dep'] <- 'food_department'

temp_new <- merge(temp, test, by = 'food_department')
test <- dplyr::select(temp_new, -c('food_department', 'avg_cost'))
names(test)[names(test) == 'food_dep'] <- 'food_department'

cnt <- ggplot(data = train, aes( x= food_department, fill = as.factor(food_department))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(food_department) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = food_department, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

#promotion_name

fct_count(train$promotion_name,sort=TRUE)

temp<-train %>% group_by(promotion_name) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost))

temp <-temp %>%
  mutate(pro_name=case_when(
    avg_cost >=130 ~ "promotion_name>130",
    avg_cost >=120 & avg_cost <130 ~ "promotion_name_120-130",
    avg_cost >=110 & avg_cost <120 ~ "promotion_name_110-120",
    avg_cost >=100 & avg_cost <110 ~ "promotion_name_100-110",
    avg_cost >=90 & avg_cost <100 ~ "promotion_name_90-100",
    avg_cost >=80 & avg_cost <90 ~ "promotion_name_80-90",
    avg_cost >=70 & avg_cost <80 ~ "promotion_name_70-80",
    avg_cost <70 ~ "promotion_name<70"))

temp_new <- merge(temp, train, by = 'promotion_name')
train <- dplyr::select(temp_new, -c('promotion_name', 'avg_cost'))
names(train)[names(train) == 'pro_name'] <- 'promotion_name'

temp_new <- merge(temp, test, by = 'promotion_name')
test <- dplyr::select(temp_new, -c('promotion_name', 'avg_cost'))
names(test)[names(test) == 'pro_name'] <- 'promotion_name'

cnt <- ggplot(data = train, aes( x= promotion_name, fill = as.factor(promotion_name))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(promotion_name) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = promotion_name, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)

# Brand name
fct_count(train$brand_name,sort=TRUE)

temp<-train %>% group_by(brand_name) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost))

temp <-temp %>%
  mutate(b_name=case_when(
    avg_cost >=101 ~ "brand_name>101",
    avg_cost >=100 & avg_cost <101 ~ "brand_name_100-101",
    avg_cost >=99 & avg_cost <100 ~ "brand_name_90-100",
    avg_cost >=98 & avg_cost <99 ~ "brand_name_98-99",
    avg_cost <98 ~ "brand_name<98"))

temp_new <- merge(temp, train, by = 'brand_name')
train <- dplyr::select(temp_new, -c('brand_name', 'avg_cost'))
names(train)[names(train) == 'b_name'] <- 'brand_name'

temp_new <- merge(temp, test, by = 'brand_name')
test <- dplyr::select(temp_new, -c('brand_name', 'avg_cost'))
names(test)[names(test) == 'b_name'] <- 'brand_name'

cnt <- ggplot(data = train, aes( x= brand_name, fill = as.factor(brand_name))) + 
  geom_bar() +
  geom_text(stat = 'count', aes(label=..count..), vjust=-1) +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

cst <- train %>% group_by(brand_name) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = brand_name, y = avg_cost)) + geom_point() +
  theme(plot.title = element_text(hjust = 0.5), axis.text.x=element_text(angle=90))

ggarrange(cnt, cst, ncol = 2, nrow = 1)


#plotting for documentations
#start
train %>% group_by(brand_name) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = brand_name, y = avg_cost,fill=(as.factor(brand_name))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+#geom_text(aes(label=round(avg_cost,digits = 0), vjust=1.6)) +
  #coord_flip()

train %>% group_by(promotion_name) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = promotion_name, y = avg_cost,fill=(as.factor(promotion_name))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 0), vjust=1.6))

train %>% group_by(food_department) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = food_department, y = avg_cost,fill=(as.factor(food_department))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 1), vjust=1.6))

train %>% group_by(food_category) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = food_category, y = avg_cost,fill=(as.factor(food_category))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 0), vjust=1.6))

train %>% group_by(store_city) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = store_city, y = avg_cost,fill=(as.factor(store_city))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 1), vjust=1.6))

train %>% group_by(store_state) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = store_state, y = avg_cost,fill=(as.factor(store_state))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 1), vjust=1.6))

train %>% group_by(media_type) %>% summarise(avg_cost = mean(cost)) %>%
  arrange(desc(avg_cost)) %>% ggplot(aes(x = media_type, y = avg_cost,fill=(as.factor(media_type))),show.legend = FALSE) + geom_col() +
  theme(legend.position = "none",axis.text.x=element_text(angle=90))+geom_text(aes(label=round(avg_cost,digits = 1), vjust=1.6))
#end

#plotting binary attributes
par(mfrow=c(2,3))
for(col in c("coffee_bar","video_store","salad_bar","prepared_food","florist", 'low_fat')){
  temp1 <- train[[col]]
  temp <- train %>% group_by(train[[col]]) %>% summarise(avg_cost = mean(cost)) %>%
    arrange(desc(avg_cost))
  barplot(temp$avg_cost~temp$`train[[col]]`,main = col, xlab = col, type = 'point', color = 'black')
}
#removing lowfat bcaosue of less difference
train<- dplyr::select(train,-c("low_fat"))
test<- dplyr::select(test,-c("low_fat"))

#converting the binary attributes to factors
train[,c("coffee_bar","video_store","salad_bar","prepared_food","florist")] <- 
  lapply(train[,c("coffee_bar","video_store","salad_bar","prepared_food","florist")],as.factor)

test[,c("coffee_bar","video_store","salad_bar","prepared_food","florist")] <- 
  lapply(test[,c("coffee_bar","video_store","salad_bar","prepared_food","florist")],as.factor)

str(train)
#changing all character attributes to factors
train <- train%>%mutate_if(is.character,as.factor)
test <- test%>%mutate_if(is.character,as.factor)

#lasso coefficents
library(glmnet)
dummy_vars <- dummyVars( ~ ., data = train)
one_hot_train <- predict(dummy_vars, train)
lambdas <- seq(0, 3, 0.001)
lasso_reg <- cv.glmnet(subset(one_hot_train, select = -c(cost)), one_hot_train[, 'cost']
                       , alpha = 1, lambda = lambdas, standardize = TRUE, nfolds = 10)
cv.out <- cv.glmnet(as.matrix(subset(one_hot_train, select = -c(cost))), one_hot_train[, 'cost'],  alpha=1)

coef(lasso_reg) 

#removing attributes after LASSO regression based on coefficients
#food_department,food_category,unit_sales.in.millions.,total_children,education,member_card,occupation,avg..yearly_income,num_children_at_home,
#recyclable_package,units_per_case,coffee_bar,video_store,salad_bar,prepared_food,florist,PCA_sqft2,PCA_store1,PCA_Store2,PCA_Weight

train<- dplyr::select(train,-c("food_department","food_category","unit_sales.in.millions.","total_children","education","member_card","occupation",
                               "avg..yearly_income","num_children_at_home","recyclable_package","units_per_case","coffee_bar","video_store",
                               "salad_bar","prepared_food","florist","PCA_sqft2","PCA_store1","PCA_Store2","PCA_Weight"))
 
test<- dplyr::select(test,-c("food_department","food_category","unit_sales.in.millions.","total_children","education","member_card","occupation",
                             "avg..yearly_income","num_children_at_home","recyclable_package","units_per_case","coffee_bar","video_store",
                             "salad_bar","prepared_food","florist","PCA_sqft2","PCA_store1","PCA_Store2","PCA_Weight"))

#train$cost <- log(train$cost)
#test$cost <- log(test$cost)

#Linear
library(pROC)
fit <- lm(cost~.,train)
summary(fit)
pred <- predict(fit,test)
#rmse, AIC, BIC, R-square
rmse(test$cost,pred)
MAE(pred, test$cost)

#LASSO
#cv=10, seq(0,1) rmse=25
#cv=5 seq(0,3)  error
#cv=5 seq(0,1)
Lasso_Data <- train
control <- trainControl(method = "cv",number=5,p=seq(0, 1, by = 0.1))
tunegrid <- expand.grid(.fraction = seq(0, 1, by = 0.1))
lasso_fit <- train(cost ~ ., data=Lasso_Data,method="lasso",
                   preProcess=c("center","scale"),
                   trControl=control,
                   tuneGrid=tunegrid)
lasso_fit
summary(lasso_fit)
LASSO_pred<-predict(lasso_fit,test)


glance(lasso_fit)
BIC(lasso_fit)
glance(model2) %>%
  dplyr::select(adj.r.squared, sigma, AIC, BIC, p.value)
lasso_fit$modelInfo

#pls
pls_train_x <- train %>% dplyr::select(!cost)
control <- trainControl(method = "cv",number=10,p=0.9)
PLS_fit <- train(pls_train_x, train$cost, method = "pls",
                 tuneGrid = expand.grid(.ncomp = 1:10),
                 trControl = control)
PLS_fit$results
summary(PLS_fit)
#AIC BIC to be found

#robust regression
library(MASS)#for robust regression
#Robust_Data <- train
R_test <- test
R_train <- train
robust_fit <- rlm(cost~promotion_name+avg_cars_at.home.approx.+store_type+store_state+media_type+PCA_sqft1,data=train)
summary(robust_fit)
test_x <- subset(test,select=-c(cost))
robust_predict<- predict(robust_fit,test_x)
rmse(test$cost,robust_predict) #0.1180079
AIC(robust_fit) #-1335.658
BIC(robust_fit) #-1109.946
Rsquared <- function (x, y) cor(x, y) ^ 2
robust_rsquare <-Rsquared(robust_predict,test$cost)
MAE(robust_predict, test$cost)

#glm
#cv=10 rmse=25.14
#cv=5 rmse=  25.14
fitControl <- trainControl(method = "cv", number = 5)
lr_model <- train(cost ~ .,
                  data = train,
                  method = 'glm', 
                  trControl = fitControl)
lrpredict <- predict(lr_model, test)
rmse(test$cost,lrpredict)
glm_rsquare <-Rsquared(lrpredict,test$cost)
MAE(lrpredict, test$cost)

#xgboost
trees <- c(200, 400, 500, 700, 1000)
depth <- c(2, 4, 5, 7)

#cv=5, depth=7, 
trctrl <- trainControl(method = "repeatedcv", number = 5, repeats= 3)
tune_grid <- expand.grid(nrounds = trees, max_depth = depth,eta = 0.05,
                         gamma = 0.01, colsample_bytree = 0.5,
                         min_child_weight = 0, subsample = 0.75)

xgb_fit <- train(cost ~., data = train, method = "xgbTree",
                 trControl=trctrl, preProc= c("center","scale"),
                 tuneGrid = tune_grid, tuneLength = 20) 
xgb_fit$modelInfo

xgb_predict <- predict(xgb_fit, test)
# rmse(test$cost,xgb_predict)
# xgb_rsquare <-Rsquared(xgb_predict,test$cost)
# MAE(xgb_predict, test$cost)
result <- data.frame(mediatype=test$media_type)
result$predict_cost <- xgb_predict
w$predict_cost
ggplot(data=result, aes(x=mediatype, y=predict_cost)) +
  geom_bar(stat="identity") 

#decision tree
#cv=20 rmse=13.32
#cv=10 rmse=13.32
#cv=5 rmse=13.32
depth_rpart <- c(5, 10)
library(rpart)
fit<-rpart(train$cost~.,data=train,
           control=rpart.control(cp=0.001, maxdepth = depth_rpart),
           xval=5)
cp.value <- fit$cptable[which.min(fit$cptable[,"xerror"]),"CP"]

pfit<-prune(fit,cp=cp.value)
pfit$splits
summary(pfit)
dpred<-predict(pfit, newdata=test)
rmse(test$cost,dpred)
d_rsquare <-Rsquared(dpred,test$cost)
MAE(dpred, test$cost)

#gbm
#tree =700 , depth=20, rmse=13.81, cv=5
#tree=500 , depth=15, cv=5, rmse= 15.93
#tree=500 , depth=20, cv=5, rmse= 14.69
#tree=500, depth=25, cv=10, rmse=13.75
trees_gbm <- c(200, 400, 500, 700, 1000)
depth_gbm <- c(2, 4, 5, 7)
library(gbm)
gbm.gbm <- gbm(cost ~ ., data=train, distribution="gaussian", n.trees=trees_gbm, interaction.depth=depth_gbm,
               n.minobsinnode=10, shrinkage=0.01, bag.fraction=0.75, cv.folds=10, verbose=FALSE)
summary(gbm.gbm)
best.iter <- gbm.perf(gbm.gbm, method="cv")
preds <- predict.gbm(object=gbm.gbm, newdata=test)
rmse(preds,test$cost)
d_rsquare <-Rsquared(preds,test$cost)
MAE(preds, test$cost)

