load("../dataset/kuehe.RData")

################################################################################
# Stacked Bar Chart
# Question : How does the frequency of cows vary across
#            different farms according to their breeds?
################################################################################

# Checking NAs
any(is.na(kuehe$rasse))
# FALSE
any(is.na(kuehe$farm))
# FALSE

# Set up the window with specified parameter
windows(width = 8, height = 6)

# Set margins and plotting parameters
opar <- par(mar = c(4.2, 4.2, 1.7, 2.1), las = 1)

# Aggregate the data to count the number of cows of each breed on each farm
aggregate_data <- table(kuehe$rasse, kuehe$farm)

# Create the stacked bar chart
barplot(aggregate_data,
        beside = FALSE, # Stacked bars
        legend = rownames(aggregate_data),
        col = c("skyblue", "salmon"),
        ylim = c(0, 350),
        xlab = "Farm",
        ylab = "Number of Cows",
        main = "Frequency of Cow Breeds across Farms")
# Add a box around the plot
box()

# Reset the plotting parameters
par(opar)



################################################################################
# Histogram
# Question : How are the weights of each breed of cows distributed within the
#           dataset?
################################################################################

# Checking for NAs
any(is.na(kuehe$rasse))
# FALSE
any(is.na(kuehe$farm))
# FALSE
any(is.na(kuehe$gew))
# TRUE

# Set up the window with specified parameter
windows(width = 8, height = 6)

# Set margins and plotting parameters
opar <- par(mar = c(4.8, 4.7, 3.5, 2.0), las = 3, lwd = 2, cex.lab = 1.4,
            cex.axis = 1.4, yaxs = "i")

# Define breaks
breaks <- seq(500, 1100, length.out = 16)

# Plot the histogram for Fleckvieh race (na.omit to remove NAs)
flackvieh_data <- na.omit(kuehe$gew[kuehe$rasse == "Fleckvieh"])
hist(flackvieh_data, breaks = breaks, freq = FALSE, main = "",
     xlab = "Bodyweight (kg)", ylab = "Density",
     col = rgb(0, 0, 1, 0.1), border = NA, xlim = c(500, 1100),
     ylim = c(0, 0.006), xaxt = "n")

# Add a box around the histogram
box()

# Plot the density curve
density_curve <- density(flackvieh_data, bw = "nrd0", adjust = 1,
                         kernel = "gaussian", na.rm = TRUE)
lines(density_curve, col = "black",lty = 2)

# Add the normal distribution curve
mu <- mean(flackvieh_data)
sigma <- sd(flackvieh_data)
x_values <- seq(min(density_curve$x), max(density_curve$x),
                length.out = 100)
distribution_curve <- dnorm(x_values, mean = mu, sd = sigma)
lines(x_values, distribution_curve, col = "black")

# Make x-axis labels horizontal
axis(side = 1, las = 0)

# Plot the histogram for Holstein-Schwarzbunt race (na.omit to remove NAs)
holstein_data <- na.omit(kuehe$gew[kuehe$rasse == "Holstein-Schwarzbunt"])
hist(holstein_data, breaks = breaks, freq = FALSE, add = TRUE,
     col = rgb(1, 0, 0, 0.2), border = NA, xlim = c(500, 1100),
     ylim = c(0, 0.006), xaxt = "n")

# Plot the density curve
density_curve <- density(holstein_data, bw = "nrd0", adjust = 1,
                         kernel = "gaussian", na.rm = TRUE)
lines(density_curve, col = "brown",lty = 2)

# Add the normal distribution curve
mu1 <- mean(holstein_data)
sigma1 <- sd(holstein_data)
x_values <- seq(min(density_curve$x), max(density_curve$x), length.out = 100)
distribution_curve <- dnorm(x_values, mean = mu1, sd = sigma1)
lines(x_values, distribution_curve, col = "brown")

# Make x-axis labels horizontal
axis(side = 1, las = 0)

# Make a title
title(main = "Distribution of Cows' Bodyweight by Breed", line = 1.5)

# Make a legend
legend("topright", legend = c("Fleckvieh Histogram",
                              "Holstein Histogram", "Fleckvieh Density & Normal Curve",
                              "Holstein Density & Normal Curve"),
       fill = c(rgb(0, 0, 1, 0.1), rgb(1, 0, 0, 0.2), "black", "brown"),
       border = "white", x.intersp = 0.5, inset = c(-0.001, 0.00), cex = 0.873)

# Reset the plotting parameters
par(opar)


################################################################################
# Scatter plots + Trendline
# Question : Is there an association between milk yield and body condition score
#            (BCS) among different cow breeds.
################################################################################

# Checking NAs
any(is.na(kuehe$mkg))
# TRUE
any(is.na(kuehe$bcs))
# TRUE
any(is.na(kuehe$rasse))
# FALSE

# Graphic window with specified dimensions
windows(width = 10, height = 6)
opar <- par(mar = c(4.2, 4.0, 1.7, 2.1), las = 1)

# Prepare the data
my_data <- kuehe[!is.na(kuehe$mkg) & !is.na(kuehe$bcs), ]

# Split the data by breed
data_split <- split(my_data, my_data$rasse)

# Set up the plotting area for side-by-side plots
par(mfrow = c(1, 2))

# Loop over the split data for each breed
for (breed in names(data_split)) {
  breed_data <- data_split[[breed]]

  # Plot milk yield vs. BCS
  plot(breed_data$bcs, breed_data$mkg, main = paste("Milk Yield vs. BCS for", breed),
       xlab = "Body Condition Score (BCS)", ylab = "Milk Yield (kg)",
       col = "dodgerblue3", pch = 1, lwd=1)

  # Fit a linear model and add the regression line
  fit <- lm(mkg ~ bcs, data = breed_data)
  abline(fit, col = "salmon")

  # Check summary of the fit
  print(summary(fit))
}

# Reset plotting area and parameters
par(mfrow = c(1, 1))
par(opar)


################################################################################
# Color coded Bubble Plot
# Question : What is the relationship between the glucose level, insulin level
#            and body weight of the cows?
################################################################################

# Checking for NAs
any(is.na(kuehe$glukose))
# TRUE
any(is.na(kuehe$insulin))
# TRUE
any(is.na(kuehe$gew))
# TRUE

# Set up the window with specified parameter
windows(width = 8, height = 6)
opar <- par(mar = c(3.8, 4.7, 5.5, 2.0))

library(ggplot2) # Using ggplot2 package
library(viridis) # Using viridis for color grading

# Select columns for the plot
selected_columns <- c("glukose", "gew", "insulin")

# Remove NA values for the selected columns
data_no_na <- na.omit(kuehe[, selected_columns])

# Define five specific insulin levels for five bubble sizes
insulin_levels <- c(125, 100, 75, 50, 25)

# Create a bubble plot with viridis color palette
ggplot(data_no_na, aes(x = glukose, y = gew, size = insulin, color = insulin)) +
  geom_point(alpha = 0.7) +  # Transparency for better visualization
  scale_size_continuous(breaks = insulin_levels, range = c(2, 10)) +  # Specify the breaks for five bubble sizes
  scale_color_viridis(option = "D", direction = -1) +  # Use Viridis color palette
  labs(x = "Glucose (mmol/L)", y = "Bodyweight (kg)", size = "Insulin (\u00B5U/mL)", color = "Insulin (\u00B5U/mL)")+
  ggtitle("Bubble Plot of Glucose and Bodyweight, Sized by Insulin") +
  theme_minimal() +
  theme(panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.background = element_rect(fill = "white")) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# Reset the plotting parameters
par(opar)


################################################################################
# Scatter plot + Trendline
# Question : How does the weight of dairy cows from different breeds change as
#            they age, and are there breed-specific growth patterns?
################################################################################

# Checking for NAs
any(is.na(kuehe$gebdat))
# FALSE
any(is.na(kuehe$datum))
# FALSE
any(is.na(kuehe$rasse))
# FALSE
any(is.na(kuehe$gew))
# TRUE

# Open a new graphic window with specified dimensions
windows(width = 8, height = 6)

# Set margins and plotting parameters
opar <- par(mar = c(4.2, 4.0, 1.7, 2.1), las = 1)

# Convert dates to Date class
kuehe$gebdat <- as.Date(kuehe$gebdat, format = "%Y-%m-%d")
kuehe$datum <- as.Date(kuehe$datum, format = "%Y-%m-%d")

# Calculate age in years at the time of observation
kuehe$age_in_years <- as.numeric(difftime(kuehe$datum, kuehe$gebdat,
                                          units = "days")) / 365.25

# Assign colors to each breed
breed_colors <- c("Holstein-Schwarzbunt" = "skyblue", "Fleckvieh" = "salmon")
kuehe$color <- breed_colors[as.character(kuehe$rasse)]

# Plot with color-coded points
plot(kuehe$age_in_years, kuehe$gew, col = kuehe$color, pch = 19,
     xlab = "Age (Years)", ylab = "Bodyweight (kg)",
     main = "Bodyweight of Cows with Respect to Age and Breed")

# Add a legend with a box around it
legend("topright", inset = c(0.01, 0.01), legend = names(breed_colors),
       col = breed_colors, pch = 19, pt.cex = 1, cex = 0.7, box.lwd = 1)


# Fit a linear model for each breed and add the lines to the plot
breeds <- unique(kuehe$rasse)
for (breed in breeds) {
  breed_data <- subset(kuehe, rasse == breed)
  fit <- lm(gew ~ age_in_years, data = breed_data)
  abline(fit, col = breed_colors[as.character(breed)], lwd = 2)
}
# Reset the plotting parameters
par(opar)



