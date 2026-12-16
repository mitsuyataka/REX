library(plotly)
library(gapminder)
library(dplyr)

data("gapminder", package = "gapminder")
head(gapminder)
str(gapminder)
summary(gapminder)
# 2. Scatter Plot Using Plotly
scatter_plot <- plotly::plot_ly(
  data = gapminder,
  x = ~gdpPercap,
  y = ~lifeExp,
  color = ~continent,
  size = ~pop,
  sizes = c(5, 40),
  type = "scatter",
  mode = "markers",
  text = ~paste(
    "Country:", country,
    "<br>Continent:", continent,
    "<br>GDP per Capita:", round(gdpPercap, 2),
    "<br>Life Expectancy:", lifeExp
  ),
  hoverinfo = "text"
)

scatter_plot <- plotly::layout(
  scatter_plot,
  title = list(text = "GDP vs Life Expectancy by Continent"),
  xaxis = list(title = "GDP per Capita"),
  yaxis = list(title = "Life Expectancy")
)
scatter_plot
# 3. Bar Chart Using Plotly
gapminder_2007 <- gapminder %>%
  filter(year == 2007)

bar_chart <- plotly::plot_ly(
  data = gapminder_2007,
  x = ~country,
  y = ~lifeExp,
  type = "bar",
  marker = list(color = "steelblue"),
  text = ~paste(
    "Country:", country,
    "<br>Life Expectancy:", lifeExp
  ),
  hoverinfo = "text"
)

bar_chart <- plotly::layout(
  bar_chart,
  title = list(text = "Life Expectancy by Country in 2007"),
  xaxis = list(title = "Country", tickangle = -90),
  yaxis = list(title = "Life Expectancy")
)
bar_chart
# 4. Line Chart Using Plotly
asia_data <- gapminder %>%
  filter(continent == "Asia")

line_chart <- plotly::plot_ly(
  data = asia_data,
  x = ~year,
  y = ~lifeExp,
  color = ~country,
  type = "scatter",
  mode = "lines",
  text = ~paste(
    "Country:", country,
    "<br>Year:", year,
    "<br>Life Expectancy:", lifeExp
  ),
  hoverinfo = "text"
)

line_chart <- plotly::layout(
  line_chart,
  title = list(text = "Life Expectancy Trend in Asia"),
  xaxis = list(title = "Year"),
  yaxis = list(title = "Life Expectancy")
)
line_chart
# 5. Combine All Plots into One Interactive Dashboard
dashboard <- plotly::subplot(
  scatter_plot,
  bar_chart,
  line_chart,
  nrows = 1,
  margin = 0.05
)
dashboard <- plotly::layout(
  dashboard,
  title = list(
    text = "Gapminder Data Visualization Dashboard"
  ),
  showlegend = TRUE
)
dashboard

cat("Program 10 executed successfully!\n")
cat("Scatter plot created successfully!\n")
cat("Bar chart created successfully!\n")
cat("Line chart created successfully!\n")
cat("Combined dashboard created successfully!\n")
