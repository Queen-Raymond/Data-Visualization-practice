getwd()
Mydata <- read.csv("AMR data.csv")
View(Mydata)
summary(Mydata)
AMR_df <- data.frame (
  Sample_ID = c(1:8),
  Total Gene = c(8)
  Antibiotics =c(8)
)
print (AMR_df)








E_friends <- c("Mary","Vivian","Grace","Queen","Isaac")
E_friends <- data.frame(
  name = E_friends,
  age = c(12,14,16,20,22),
  gender = c("F","F","F","F","F"), 
  commute = c(5,10,15,20,25))
mean



var1 <- 1
var2 <- "red"
(var1==1) & (var2=="red")
(var1==1) & (var2=="green")
(var1==1) | (var2=="red")
(var1==1) | (var2=="green")

install.packages("nycflights13")

install.packages ("dplyr")

library(nycflights13)

library(dplyr)
View(flights)


Flights_2025 <- flights %>%
  filter (day == 22 | day == 28 | day ==30)
View(Flights_2025)

most_delayed <- flights %>%
  arrange(desc(dep_delay))

head(most_delayed, 5)



earliest_flight <- flights %>%
  filter(!is.na(dep_time)) %>%
  arrange(dep_time)


head(earliest_flight, 5)

# Using select(), create a new dataframe that contains only the month, day, and departure times of all flights in the dataframe.

Movement_dep <- flights %>%
 select(month, day, dep_time) 

View(Movement_dep)


my_people <- data.frame(
  name = c("Queen","Raymond","Grace","Vivian","Tochi"),
  age = c(30,28, 26,24,22),
  gender = c("female","male","female","female","male"),
  commute = c(30,45,20,35,25))

plot (my_people$age, my_people$commute,
      xlab= "Age",
      ylab= "Commute",
      main= "Age vs Commute",
      pch= ifelse(my_people$name=="Queen", 19, 15),
      col= ifelse(my_people$name== "Queen", "red", "green"))

legend("bottomright", c("Queen", "Others"),        
      col = c("red", "green"),        
      pch = c(19, 15))

scatter.smooth(x=mtcars$mpg, y=mtcars$disp, main= "Disp ~ mpg")

cor.test(mtcars$mpg, mtcars$disp)

cor_result <- cor.test(mtcars$mpg, mtcars$disp)
cor_result$estimate
cor_result$p.value


library(corrplot)

install.packages("corrplot")
library(corrplot)

corrplot(cor(mtcars))


t.test (extra ~ group, data = sleep) #test group 1 vs 2

My_variables <- data.frame(
  months= c("January","Feburary","March","April","May","June","July","August","September","October"),
  Rainy_days = c(5,10,15,20,25,30,35,40,45,50),
  Sunny_days = c(2,4,6,8,10,12,14,16,18,20))
  
View (My_variables)
  
My_variables <- t.test(My_variables$Rainy_days, My_variables$Sunny_days)



linear_mod <- lm(dist~speed, data=cars)

linear_mod2 <- lm(mpg~disp+qsec, data=mtcars)

 summary(linear_mod2)
 
 head(women)
 data()
 
 wUS <- data.frame(
   height= c(58,59,60,61,62,63),
   weight= c(115,117,120,123,126,129))
   
   cor.test (wUS$height, wUS$weight)
   
plot (wUS$height, wUS$weight)

cor_result <- cor.test(wUS$height, wUS$weight)

library(corrplot)


corrplot(cor(wUS))

summary(wUS)



ggplot()

library(ggplot2)


aes()

ggplot(mpg, mapping = aes(x = cty, y = hwy))


ggplot(mpg, aes(cty, hwy)) +
  geom_point() +
  geom_smooth(formula = y ~ x, method = "lm")

ggplot(mpg,aes(cty,hwy)) +
  geom_point() +
  labs(x= "city MPG",
       y= "highway MPG",
       title= "city vs highway MPG")

ggplot(mpg, aes(cty, hwy, color = class)) +
  geom_point() +
  scale_color_viridis_d()	# “d” stands for discrete


ggplot(mpg,aes(cty,hwy))+
  geom_point()+
  facet_grid(year~drv)

ggplot(mpg,aes(cty,hwy))+
  geom_point()+
coord_fixed()


ggplot(mpg,aes(cty,hwy,colour=class)) +
  geom_point()+
  theme_minimal()+
  theme(
    legend.positon= "top",
    axis.line = element_line(linewidth = 0.75),
    axis.line.x.bottom = element_line(colour = "blue")
  )

  
    
    
  