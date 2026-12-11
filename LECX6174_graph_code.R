install.packages("psych")
install.packages("tidyverse")
install.packages("ggplot2")
install.packages("plotly")
install.packages("htmlwidgets")

library(psych)
library(tidyverse)
library(ggplot2)
library(plotly)
library(htmlwidgets)

plumerise_data <- read.csv("../Plumerise_r/plumerise_data.csv")





################################################################################################
###PLOTLY 3D GRAPH###


plumerise_colour <- (plumerise_data$Specific_source_velocity * plumerise_data$Gas_mass_fraction * plumerise_data$Vent_radius) / (5000 * 1 * 500)

plumerise_figure <- plot_ly(type = "scatter3d", 
                            mode = "markers", 
                            x = plumerise_data$Specific_source_velocity, 
                            y = plumerise_data$Gas_mass_fraction, 
                            z = plumerise_data$Vent_radius, 
                            color = plumerise_colour, 
                            colors = c("#FE6307", "#1600A3"))

plumerise_figure <- plumerise_figure %>% layout(
  scene = list(
    xaxis = list(title = "Source velocity (ms⁻¹)", 
                 tickvals = c(0, 100, 200, 300, 400, 500), 
                 range = c(0, 500)
                 ), 
    yaxis = list(title = "Gas mass (fraction)", 
                 tickvals = c(0, 0.02, 0.04, 0.06, 0.08, 0.10, 0.12, 0.14, 0.16), 
                 range = c(0, 0.16)
                 ), 
    zaxis = list(title = "Vent radius (m)", 
                 tickvals = c(0, 1000, 2000, 3000, 4000, 5000), 
                 range = c(0, 5000)
    )
  )
)
plumerise_figure <- plumerise_figure %>% colorbar(
  title = "Fraction of<br>maximum value",
  x = 0.8,
  y = 0.8
)


print(plumerise_figure)

################################################################################################
###GGPLOT 2D GRAPH###

plumerise_colour <- plumerise_data$Vent_radius

plumerise_2d_graph <- ggplot(data = plumerise_data, aes(x = Specific_source_velocity, y = Gas_mass_fraction, colour = plumerise_colour)) +
  geom_point(size = 5, alpha = 0.8) +
    scale_colour_gradient(low = "#FE6307",high = "#1600A3", limits = c(0, 5000), breaks = c(0, 1000, 2000, 3000, 4000, 5000)) +
  theme_light() +
  scale_y_continuous(breaks = c(0, 0.02, 0.04, 0.06, 0.08, 0.10, 0.12, 0.14, 0.16)) +
  scale_x_continuous(breaks = c(0, 100, 200, 300, 400, 500)) +
  expand_limits(x = 0, y = 0) +
  expand_limits(x = 550, y = 0.17) +
  labs(x = "Velocity (ms⁻¹)", y = "Gas mass fraction", colour = "Vent radius (m)") +
  theme(axis.title = element_text(size = 14, face = "bold"),
        axis.text = element_text(size = 10),
        axis.title.y = element_text(margin = margin(r = 15, l = 10)),
        axis.title.x = element_text(margin = margin(t = 15, b = 10)),
        legend.title = element_text(margin = margin(b = 12), face = "bold", size = 10)) +
  coord_cartesian(expand = FALSE)
print(plumerise_2d_graph)

ggsave(plumerise_2d_graph, 
       filename = "Plumerise_2d_graph.jpeg",
       device = "jpeg",
       height = 14, width = 20, units = "cm")










plumerise_3d_plot <- plot_ly(z = plumerise_data_matrix$Vent_radius, type = "surface")


