library(tidyverse)
library(dplyr)
library(ggplot2)
library(lubridate)
library(corrplot)
library(tidyr)

#checking missing values
colSums(is.na(delhi_metro_updated))
#Remove rows with missing Passengers
delhi_metro_updated <- delhi_metro_updated[!is.na(delhi_metro_updated$Passengers), ]

#Remove rows with missing Ticket_Type
delhi_metro_updated<- delhi_metro_updated[!is.na(delhi_metro_updated$Ticket_Type), ]

#Replace missing Remarks with "Normal"
delhi_metro_updated$Remarks[is.na(delhi_metro_updated$Remarks)] <- "Normal"

#Step 4: Remove Duplicate Rows
sum(duplicated(delhi_metro_updated))

delhi_metro_updated <- delhi_metro_updated %>%
  distinct()
# checking
sum(duplicated(delhi_metro_updated))

#Step 5: Convert Date
head(delhi_metro_updated$Date)

delhi_metro_updated$Date <- as.Date(delhi_metro_updated$Date)

delhi_metro_updated$Month <- month(delhi_metro_updated$Date,label=TRUE)

delhi_metro_updated$Year <- year(delhi_metro_updated$Date)

delhi_metro_updated$Day <- weekdays(delhi_metro_updated$Date)


#Step 6: Replace Missing Passengers
sum(is.na(delhi_metro_updated$Passengers))

#Step 7: Summary Statistics
summary(delhi_metro_updated)

#Step 8: Passenger Distribution
ggplot(delhi_metro_updated,aes(x=Passengers))+
  
  geom_histogram(bins=30)+
  
  labs(
    title="Distribution of Passenger Count",
    x="Passengers",
    y="Frequency"
  )
#or
ggplot(delhi_metro_updated, aes(x = Passengers)) +
  
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "black"
  ) +
  
  labs(
    title = "Distribution of Passenger Count",
    x = "Passengers",
    y = "Frequency"
  ) +
  
  theme_minimal()

#Step 9: Top 10 Busiest Stations
top_station <- delhi_metro_updated %>%
  
  group_by(From_Station)%>%
  
  summarise(
    Total=sum(Passengers)
  )%>%
  
  arrange(desc(Total))%>%
  
  head(10)

ggplot(top_station,
       aes(x = reorder(From_Station, Total),
           y = Total,
           fill = Total)) +
  
  geom_col(width = 0.7) +
  
  coord_flip() +
  
  scale_fill_gradient(
    low = "skyblue",
    high = "darkblue"
  ) +
  
  labs(
    title = "Top 10 Busiest Delhi Metro Stations",
    subtitle = "Based on Total Passenger Count",
    x = "Metro Station",
    y = "Total Passengers"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(size = 16,
                              face = "bold",
                              hjust = 0.5),
    
    plot.subtitle = element_text(
      hjust = 0.5,
      size = 11
    ),
    
    axis.title = element_text(
      size = 12,
      face = "bold"
    ),
    
    axis.text = element_text(size = 10),
    
    legend.position = "none"
  )
#Step 10: Ticket Type Distribution
ggplot(delhi_metro_updated, aes(x = Ticket_Type, fill = Ticket_Type)) +
  
  geom_bar(color = "black", width = 0.7) +
  
  labs(
    title = "Distribution of Ticket Types in Delhi Metro",
    x = "Ticket Type",
    y = "Count"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(
      size = 16,
      face = "bold",
      hjust = 0.5
    ),
    
    axis.title = element_text(
      size = 12,
      face = "bold"
    ),
    
    axis.text = element_text(size = 10),
    
    legend.position = "none"
  ) +
  
  scale_fill_manual(values = c(
    "#0077B5",   # Blue
    "#00A676",   # Green
    "#F4A261",   # Orange
    "#E63946",   # Red
    "#9B5DE5"    # Purple (if more categories exist)
  ))
#Step 11: Fare vs Distance Analysis (Scatter Plot with Regression Line)
ggplot(delhi_metro_updated,
       aes(x = Distance_km,
           y = Fare)) +
  
  geom_point(
    color = "steelblue",
    alpha = 0.8,
    size = 2
  ) +
  
  geom_smooth(
    method = "lm",
    color = "red",
    se = TRUE,
    linewidth = 1.2
  ) +
  
  labs(
    title = "Relationship between Fare and Distance",
    subtitle = "Delhi Metro Passenger Trips",
    x = "Distance (km)",
    y = "Fare (₹)"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(
      size = 16,
      face = "bold",
      hjust = 0.5
    ),
    
    plot.subtitle = element_text(
      size = 11,
      hjust = 0.5
    ),
    
    axis.title = element_text(
      size = 12,
      face = "bold"
    )
  )

#Step 12: Correlation Matrix
num <- delhi_metro_updated %>%
  
  select(
    
    Distance_km,
    
    Fare,
    
    Passengers,
    
    Cost_per_passenger
    
  )
#correlation
cor_matrix <- cor(num)

corrplot(cor_matrix,
         method="color")
#Step 12: Linear Regression
#question: Can distance predict fare?
model <- lm(
  
  Fare~Distance_km,
  
  data=delhi_metro_updated
  
)

summary(model)
#Step 13: Weekend vs Weekday Analysis
delhi_metro_updated$Type <- ifelse(
  
  delhi_metro_updated$Day %in%
    
    c("Saturday","Sunday"),
  
  "Weekend",
  
  "Weekday"
  
)
t.test(

Passengers~Type,

data=delhi_metro_updated

)
#Step 14: ANOVA
#question: do passenger count differ by remarks
fit <- aov(
  
  Passengers~Remarks,
  
  data=delhi_metro_updated
  
)

summary(fit)
#Step 15: Monthly Ridership Trend
monthly <- delhi_metro_updated %>%
  
  group_by(Month)%>%
  
  summarise(
    
    Passengers=sum(Passengers)
    
  )
#plot
ggplot(monthly,
       
       aes(Month,Passengers,group=1))+
  
  geom_line()+
  
  geom_point()
#or
monthly <- delhi_metro_updated %>%
  group_by(Month) %>%
  summarise(
    Passengers = sum(Passengers, na.rm = TRUE)
  )

ggplot(monthly,
       aes(x = Month,
           y = Passengers,
           group = 1)) +
  
  geom_line(
    color = "#0077B5",
    linewidth = 1.5
  ) +
  
  geom_point(
    color = "#FF6B35",
    size = 4
  ) +
  
  labs(
    title = "Monthly Delhi Metro Ridership Trend",
    subtitle = "Total Passengers by Month",
    x = "Month",
    y = "Total Passengers"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(
      size = 16,
      face = "bold",
      hjust = 0.5
    ),
    
    plot.subtitle = element_text(
      size = 11,
      hjust = 0.5
    ),
    
    axis.title = element_text(
      size = 12,
      face = "bold"
    ),
    
    axis.text = element_text(size = 10)
  )
#Ticket Type and Remarks are associated
#contengency table
table_ticket <- table(
  delhi_metro_updated$Ticket_Type,
 delhi_metro_updated$Remarks
)

table_ticket
chi_result <- chisq.test(table_ticket)

chi_result
#visualisation of chi square
ggplot(delhi_metro_updated,
       aes(x = Ticket_Type,
           fill = Remarks)) +
  
  geom_bar(position = "fill") +
  
  scale_fill_brewer(palette = "Set2") +
  
  labs(
    title = "Ticket Type vs Remarks",
    x = "Ticket Type",
    y = "Proportion"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16,
      hjust = 0.5
    )
  )
# heatmap of correlation
num <- delhi_metro_updated %>%
  
  select(
    Distance_km,
    Fare,
    Passengers,
    Cost_per_passenger
  )

corrplot(
  cor(num),
  method="color",
  type="upper"
)
# boxplot passanger type
ggplot(delhi_metro_updated,
       aes(y = Passengers,
           fill = "Passengers")) +
  
  geom_boxplot() +
  
  scale_fill_manual(values="orange") +
  
  theme_minimal() +
  
  labs(
    title="Passenger Distribution",
    y="Passengers"
  )
ggplot(delhi_metro_updated,
       aes(x="",
           fill=Ticket_Type))+
  
  geom_bar(width=1)+
  
  coord_polar("y")+
  
  theme_void()+
  
  labs(
    title="Ticket Type Distribution"
  )
