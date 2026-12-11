# Ernest Park Final Project

## annual.csv contains the data for annual population of the 48 contiguous states from 1900 to 2019. 
## CPIAUCSL.csv contains the consumer price index data monthly from 1947 to 2019. 
## master_1983to2019.csv contains the data from "mandatory seatbelt laws and traffic fatalities: a reassessment" (Anderson, Liang, Sabia 2024)
### For the CPI, I just averaged across each year. I multiplied the CPI of 2019 and divided the CPI of whatever year I was calculating the tax of to get the inflation-adjusted tax price.
### I joined the CPI-adjusted tax data and the population data to the master dataset
### I used only states that were reported in the previous paper, so taking out Alaska, Hawaii, and Washington DC

### I added regions of the US to the data (CT, ME, MA, NH, RI, VT, NJ, NY, PA are in "Northeast", etc.)
### To change my model from 6% unemployment rate to 4%, I changed  unemployment_centered = unemprate - 6 to  unemployment_centered = unemprate - 4 (same process for 8% unemployment)

# Thanks for the great class!
