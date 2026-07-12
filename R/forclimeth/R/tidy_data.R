tidy_data<-function (df, begin, end)
{

  "Year"<-"Jan"<-"Feb"<- "Mar"<- "Apr"<- "May"<- "Jun" <- "Jul" <- "Aug"<- "Sep"<- "Oct" <- "Nov" <- "Dec"<-NULL
  names(df)[names(df) == "NA."] <- "Jan"
  names(df)[names(df) == "nyrs"] <- "Feb"
  names(df)[names(df) == "X12"] <- "Mar"
  names(df)[names(df) == "V4"] <- "Apr"
  names(df)[names(df) == "V5"] <- "May"
  names(df)[names(df) == "V6"] <- "Jun"
  names(df)[names(df) == "V7"] <- "Jul"
  names(df)[names(df) == "V8"] <- "Aug"
  names(df)[names(df) == "V9"] <- "Sep"
  names(df)[names(df) == "V10"] <- "Oct"
  names(df)[names(df) == "V11"] <- "Nov"
  names(df)[names(df) == "V12"] <- "Dec"
  df$Year <- c(begin:end)
  df <- df %>% dplyr::relocate(Year, .before = Jan)
  df <- tidyr::pivot_longer(df, cols = c(Jan, Feb, Mar, Apr, May,
                                    Jun, Jul, Aug, Sep, Oct, Nov, Dec), names_to = "Months",
                      values_to = "var")
}
