library(tidyhydat)
library(lubridate)
library(dplyr)
library(readr)
library(stringr)
library(ggplot2)
library(dataRetrieval)
library(glue)
library(RPostgres)


# stations = c("USGS-12009500", "USGS-12010000", "USGS-12010500", "USGS-12010700", "USGS-12011000", "USGS-12011500", "USGS-12012000", "USGS-12013500", "USGS-12014500", "USGS-12015100", "USGS-12015500", "USGS-12017000", 
# "USGS-12020000", "USGS-12020900", "USGS-12024000", "USGS-12025000", "USGS-12025700", "USGS-12027500", "USGS-12031000", "USGS-12032500", "USGS-12035000", "USGS-12035450", "USGS-12035500", "USGS-12036650", 
# "USGS-12039000", "USGS-12039005", "USGS-12039300", "USGS-12039500", "USGS-12040000", "USGS-12040500", "USGS-12041000", "USGS-12041200", "USGS-12041500", "USGS-12043000", "USGS-12043100", "USGS-12043163", 
# "USGS-12043300", "USGS-12045500", "USGS-12047500", "USGS-12048000", "USGS-12050500", "USGS-12053000", "USGS-12054000", "USGS-12054500", "USGS-12054600", "USGS-12056500", "USGS-12058000", "USGS-12060000", 
# "USGS-12060500", "USGS-12063000", "USGS-12065500", "USGS-12068500", "USGS-12073500", "USGS-12078400", "USGS-12079000", "USGS-12080000", "USGS-12080010", "USGS-12082500", "USGS-12083000", "USGS-12084000", 
# "USGS-12084500", "USGS-12087000", "USGS-12088000", "USGS-12092000", "USGS-12093900", "USGS-12094000", "USGS-12095000", "USGS-12096500", "USGS-12097000", "USGS-12097500", "USGS-12097850", "USGS-12103400", 
# "USGS-12104000", "USGS-12104500", "USGS-12105710", "USGS-12113347", "USGS-12113500", "USGS-12114500", "USGS-12115000", "USGS-12120500", "USGS-12121000", "USGS-12121600", "USGS-12124000", "USGS-12126000", 
# "USGS-12127100", "USGS-12128000", "USGS-12133000", "USGS-12134000", "USGS-12134500", "USGS-12137290", "USGS-12141000", "USGS-12141300", "USGS-12141500", "USGS-12142000", "USGS-12143000", "USGS-12143400", 
# "USGS-12143600", "USGS-12144000", "USGS-12144500", "USGS-12145500", "USGS-12147500", "USGS-12147600", "USGS-12149000", "USGS-12150800", "USGS-12152500", "USGS-12155300", "USGS-12158010", "USGS-12158040", 
# "USGS-12161000", "USGS-12162500", "USGS-12164000", "USGS-12165000", "USGS-12166500", "USGS-12167000", "USGS-12168500", "USGS-12172000", "USGS-12173500", "USGS-12174000", "USGS-12174500", "USGS-12175500", 
# "USGS-12176000", "USGS-12177500", "USGS-12178100", "USGS-12179900", "USGS-12181100", "USGS-12182500", "USGS-12185300", "USGS-12186000", "USGS-12187500", "USGS-12189000", "USGS-12189500", "USGS-12191500", 
# "USGS-12192700", "USGS-12196000", "USGS-12196500", "USGS-12199800", "USGS-12201500", "USGS-12202310", "USGS-12202400", "USGS-12205000", "USGS-12206900", "USGS-12207200", "USGS-12207750", "USGS-12208000", 
# "USGS-12209000", "USGS-12209490", "USGS-12209500", "USGS-12210000", "USGS-12210500", "USGS-12210700", "USGS-12211500", "USGS-12212000", "USGS-12212430", "USGS-12213100", "USGS-12302000", "USGS-12302055", 
# "USGS-12302500", "USGS-12303100", "USGS-12305500", "USGS-12306500", "USGS-12307500", "USGS-12316800", "USGS-12320500", "USGS-12321000", "USGS-12321500", "USGS-12323500", "USGS-12323670", "USGS-12323710", 
# "USGS-12323720", "USGS-12324100", "USGS-12330000", "USGS-12332000", "USGS-12339450", "USGS-12343400", "USGS-12346500", "USGS-12350000", "USGS-12354000", "USGS-12355500", "USGS-12357000", "USGS-12358500", 
# "USGS-12359000", "USGS-12359800", "USGS-12361000", "USGS-12365000", "USGS-12365700", "USGS-12370000", "USGS-12374250", "USGS-12377150", "USGS-12381400", "USGS-12383500", "USGS-12388400", "USGS-12389500", 
# "USGS-12390700", "USGS-12392155", "USGS-12392300", "USGS-12396900", "USGS-12400500", "USGS-12401500", "USGS-12404500", "USGS-12408300", "USGS-12408500", "USGS-12434590", "USGS-12437500", "USGS-12438900", 
# "USGS-12439300", "USGS-12442000", "USGS-12442500", "USGS-12443500", "USGS-12446500", "USGS-12447383", "USGS-12447390", "USGS-12448000", "USGS-12448500", "USGS-12448998", "USGS-12449500", "USGS-12449600", 
# "USGS-12449950", "USGS-12451000", "USGS-12451500", "USGS-12452800", "USGS-12452890", "USGS-12452990", "USGS-12454000", "USGS-12455000", "USGS-12456500", "USGS-12457000", "USGS-12458000", "USGS-12459000", 
# "USGS-12461400", "USGS-12462500", "USGS-12464800", "USGS-12465400", "USGS-12472500", "USGS-12513000", "USGS-15008000", "USGS-15011500", "USGS-15012000", "USGS-15019990", "USGS-15022000", "USGS-15024800", 
# "USGS-15026000", "USGS-15028300", "USGS-15034000", "USGS-15036000", "USGS-15038000", "USGS-15039900", "USGS-15040000", "USGS-15041200", "USGS-15048000", "USGS-15049900", "USGS-15050000", "USGS-15051010", 
# "USGS-15052000", "USGS-15052800", "USGS-15053200", "USGS-15054000", "USGS-15055500", "USGS-15056200", "USGS-15056210", "USGS-15056560", "USGS-15059500", "USGS-15060000", "USGS-15067900", "USGS-15068000", 
# "USGS-15070000", "USGS-15072000", "USGS-15076000", "USGS-15078000", "USGS-15080000", "USGS-15081497", "USGS-15081580", "USGS-15085100", "USGS-15085600", "USGS-15085700", "USGS-15085800", "USGS-15087570", 
# "USGS-15087590", "USGS-15087690", "USGS-15088000", "USGS-15088200", "USGS-15093400", "USGS-15098000", "USGS-15100000", "USGS-15101490", "USGS-15101500", "USGS-15102000", "USGS-15106920", "USGS-15106960", 
# "USGS-15106980", "USGS-15107000", "USGS-15108000", "USGS-15109000", "USGS-15129500")



# remove "USGS-" from string

# stations = c("12020000", "12020900", "12024000", "12025000", "12025700", "12027500", "12031000", "12032500", "12035000", "12035450", "12035500", "12036650", 
# "12039000", "12039005", "12039300", "12039500", "12040000", "12040500", "12041000", "12041200", "12041500", "12043000", "12043100", "12043163", 
# "12043300", "12045500", "12047500", "12048000", "12050500", "12053000", "12054000", "12054500", "12054600", "12056500", "12058000", "12060000", 
# "12060500", "12063000", "12065500", "12068500", "12073500", "12078400", "12079000", "12080000", "12080010", "12082500", "12083000", "12084000")


# write a cte query to get station info and daily time series info for a given station number, the relationship between stations_discharge and daily_value (which is the timeseries for daily flow values) is stations_discharge.daily_ts_id = daily_value.id. 
# Return a tibble with the following fields from the daily_value table: date AS Date value AS Flow Unit_of_Measure AS Units approval_status AS Status




stations = c("12013500")


drv = RPostgres::Postgres()
# open the connection using user, passsword, etc., as
con <- dbConnect(drv, dbname = "usgs_data", user = "postgres", password = "postgres", host = "localhost", port = 5431)

for (stn in stations) {
    # Query to get daily time series data
    instant_flow_query = sprintf("
        SELECT 
            iv.date,
            iv.value AS flow_cfs,
            iv.approval_status
        FROM public.instant_values iv
        WHERE iv.time_series_id = (
            SELECT s.instant_ts_id 
            FROM public.stations_discharge s
            WHERE s.station_number = '%s'
        )
        ORDER BY iv.date
    ", stn)
    
    # Get daily flow data
    instant_flow_data <- dbGetQuery(con, instant_flow_query)
    
    # Convert date and value to proper types
    instant_flow_data <- instant_flow_data %>%
        mutate(
            date = as.Date(date),
            flow = flow_cfs
        )
    
    # Calculate annual maximum flows using tidyverse
    annual_max_flows <- instant_flow_data %>%
        mutate(year = year(date)) %>%
        group_by(year) %>%
        summarize(
            max_flow = max(flow, na.rm = TRUE),
            date_of_max = date[which.max(flow)],
            .groups = 'drop'
        )
    
    # Plot annual maximum flows
    p <- ggplot(annual_max_flows, aes(x = year, y = max_flow)) +
        geom_line(color = "blue") +
        geom_point(color = "blue", size = 2) +
        labs(
            title = paste("Annual Maximum Flows for Station", stn),
            x = "Year",
            y = "Maximum Flow (cms)"
        ) +
        theme_minimal()
    
    # Save plot to file
    ggsave(filename = paste0("annual_max_flow_", stn, ".png"), plot = p, width = 12, height = 6, dpi = 150)
    print(paste("Plot saved to:", paste0("annual_max_flow_", stn, ".png")))
    
    # Also display in Plots pane
    print(p)
    
    print(paste("Station:", stn))
    print(annual_max_flows)
}
# Close the database connection
dbDisconnect(con)


I have added the exisiting schema for the database to our chat.  

I want to create a new table based on the instantaneous_values table called instant_flows.  

The new table will be like the the instantaneous_values table with the following changes:

"value" column will be renamed to "flow_cfs" and will be cast as a float not the existing string
a new column called "flow_cms" will be added which is the flow in cubic meters per second (1 cfs = 0.0283168 cms)
unit_of_measure column will be renamed to "units"
"approval_status" column will be renamed to "status"

please outline the pros and cons of doing this in R versus exilir and what would be the most efficient way given the very large number of records.
