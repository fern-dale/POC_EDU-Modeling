datasheet <- data.frame(
  school = c("Central High School","Barringer High School", "West Side Highschools", "East Side High School", "Camden High School","Passaic High School", "Pleasantville High School", "Trenton Central High School", "Orange High School","New Brunswick High School", "Irvington High School","Perth Amboy High School","Egg Harbor Township High School","Bloomfield High School", "Ewing High School", "Hamilton High School West", "Woodbridge High School", "Clifton High School", "Rahway High School", "Linden High School", "Union High School", "Pennsauken High School","Cherry Hill East","Chatham High School", "Glen Ridge High School", "Livingston High School", "Millburn High School", "Montgomery High School", "Northern Highlands Regional High School", "Princeton High School", "Ridgewood High School", "West Windsor-Plainsboro High School South"),
  income = c(36354, 80789, 62378, 60649, 40546, 55371, 53661, 52537, 52847, 65810, 61609, 61977, 97190, 103604, 91267, 52537, 108928, 98237, 98237, 92915, 64310, 87680, 121502, 241500, 250000, 229806, 250000, 226771, 160162, 192079, 152414, 197190), 
  poc_ptg = c(99.2, 99.5, 99.4, 84.02, 84.02, 99.2, 99, 98.9, 99.9, 99.67, 99.8, 99.8, 61.5, 78.2, 79.9, 76.4, 69, 74.9,87, 86.9, 86.8, 93, 46.6, 26, 26, 48, 53.3, 47, 30.4, 54, 42, 87), 
  Grad = c(86, 76, 72, 54, 62, 69, 74, 84, 89, 74, 80, 86, 94, 85, 85, 90, 91, 82, 81, 92, 92, 84, 96, 97, 100, 98, 99, 97, 99, 92, 96, 98)
)

datasheet$poc <- datasheet$poc_ptg / 100 

fit_Grad <- glm(Grad ~ income + poc, data = datasheet, family = gaussian(link = "identity")) 

summary(fit_Grad)

library(ggplot2)
ggplot(data = datasheet, aes(x = income, y = Grad)) +
  geom_point(aes(fill = poc_ptg), size = 4, alpha = 0.85, stroke = 0.5, color = "black", shape = 21) +
  geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "dashed", linewidth = 1) +
  scale_fill_gradient(low = "purple", high = "red") +
  scale_x_continuous(labels = scales::dollar) +
  labs(
    title = "Influence of Median Income and POC percentage on Graduation Rates",
    x = "Median Household Income",
    y = "Average NJ Schools Graduation Rate (%)",
    fill = "POC Population %"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13, margin = margin(b = 15)),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(size = 10, face = "bold")
  )
