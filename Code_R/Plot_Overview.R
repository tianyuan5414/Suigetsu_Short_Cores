#This script aims at plotting basic information (chronology) on the short cores
  #of SG25-P(L)-01-UPPER
#Load necessary packages
{
  #Plot
  library(ggplot2)
  library(patchwork)
  
  #Load arial font into R
  library(showtext)
  font_add(family = "arial", regular = file.path('Packages_R', 'Fonts', 'arial.ttf'))
  showtext_auto()
  
  #Palette
  library(RColorBrewer)
}

#Read raw data
rawShortCores <- read.csv(file = file.path('Data_R', 'Chronology_Output.csv'),
                          row.names = 1)

# Sort data by increasing position
rawShortCores <- rawShortCores[order(rawShortCores$Position..cm.), ]

# Calculate increasing steps of Age.mid..calBP. at each Position..cm.
rawShortCores$AgeStep <- c(NA, diff(rawShortCores$Age.mid..calBP.))

# Calculate scaling for secondary axis
age_min <- min(rawShortCores$Age.mid..calBP.)
age_max <- max(rawShortCores$Age.mid..calBP.)
age_range <- age_max - age_min
AgeStep_min <- min(rawShortCores$AgeStep, na.rm = TRUE)
AgeStep_max <- max(rawShortCores$AgeStep, na.rm = TRUE)
AgeStep_range <- AgeStep_max - AgeStep_min
rawShortCores$AgeStep_scaled <- (rawShortCores$AgeStep - AgeStep_min) / AgeStep_range * age_range + age_min
position_min <- min(rawShortCores$Position..cm.)
position_max <- max(rawShortCores$Position..cm.)
position_range <- position_max - position_min

samalasYear <- 1950 - 1257
samalasDepth <- c(approx(x = rawShortCores$Age.mid..calBP.,
                       y = rawShortCores$Position..cm.,
                       xout = samalasYear)[[2]],
                  approx(x = rawShortCores$Age.lower..calBP.,
                          y = rawShortCores$Position..cm.,
                          xout = samalasYear)[[2]],
                   approx(x = rawShortCores$Age.upper..calBP.,
                           y = rawShortCores$Position..cm.,
                           xout = samalasYear)[[2]])

#Plot the chronology
plotShortCores <- ggplot(rawShortCores) +
  geom_ribbon(aes(y = Position..cm.,
                  xmin = Age.lower..calBP.,
                  xmax = Age.upper..calBP.),
              fill = 'black',
              alpha = 0.4) +
  geom_line(aes(y = Position..cm.,
                x = Age.mid..calBP.),
            color = 'red') +
  geom_line(aes(y = Position..cm.,
                x = AgeStep_scaled),
            orientation = 'y',
                color = 'blue') +
  geom_vline(xintercept = samalasYear,
             color = 'green',
             linetype = 2) +
  geom_hline(yintercept = samalasDepth[1],
             color = 'green',
             linetype = 2) +
  geom_hline(yintercept = samalasDepth[2],
             color = 'green',
             linetype = 2,
             alpha = 0.3) +
  geom_hline(yintercept = samalasDepth[3],
             color = 'green',
             linetype = 2,
             alpha = 0.3) +
  scale_y_reverse(limit = c(100, 0),
                     breaks = seq(100, 0, by = -5),
                     labels = c(100, rep('',4),
                                75, rep('',4),
                                50, rep('',4),
                                25, rep('',4),
                                0),
                     name = 'Depth (cm)',
                     sec.axis = sec_axis(trans = ~ .,
                                         name = "Depth (cm)")) +
  scale_x_reverse(limit = c(850, 400),
                     breaks = seq(900, 400, by = -10),
                     labels = c(900, rep('',4),
                                850, rep('',4),
                                800, rep('',4),
                                750, rep('',4),
                                700, rep('',4),
                                650, rep('',4),
                                600, rep('',4),
                                550, rep('',4),
                                500, rep('',4),
                                450, rep('',4),
                                400),
                     name = 'Cal year BP',
                     sec.axis = sec_axis(trans = ~ (. - age_min) / age_range * AgeStep_range + AgeStep_min,
                                         name = "Age Step (years/cm)")) +
  theme_classic() + 
  theme(plot.title = element_blank(), 
        axis.title.y = element_text(size = 14, family = 'arial'),
        axis.text.y = element_text(size = 12, family = 'arial'),
        axis.title.x = element_text(size = 14, family = 'arial'),
        axis.text.x = element_text(size = 12, family = 'arial'),
        axis.title.y.right = element_text(size = 14, family = 'arial'),
        axis.text.y.right = element_text(size = 12, family = 'arial'),
        axis.title.x.top = element_text(size = 14, family = 'arial'),
        axis.text.x.top = element_text(size = 12, family = 'arial'),
        panel.border = element_rect(colour = "black", fill=NA, linewidth=1)
  )
  
#Output the figure
pdf(file = file.path('Figures_R', 'Chronology.pdf'),   # The directory you want to save the file in
    width = 10, # The width of the plot in inches
    height = 10)

plotShortCores

dev.off()
