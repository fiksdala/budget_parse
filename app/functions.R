library(shiny)
library(stringr)
library(lubridate)
library(dplyr)
library(DT)

format_capitalone <- function(text_input){
  if(text_input == ''){
    data.frame(
      `Paste`='',
      Transactions='',
      For='',
      Table=''
    )
  } else {
    text_input %>%
      str_split('\n') %>%
      unlist() %>%
      .[!str_detect(., regex('^\\d+(\\.\\d+)?x miles$', ignore_case = TRUE))] %>%
      matrix(ncol=5, byrow=T) %>%
      `colnames<-`(c('Date', 'Description', 'Category', 'Card', 'Amount')) %>% 
      as_tibble() -> input.string
    

    if (input.string$Date[1] != 'Pending'){
      input.string %>%
        mutate(
          Date = parse_date_time(Date, "m d") %>% as_date()
        ) -> input.string
      
      # In case it is the end/beginning of the year
      if((input.string$Date %>% min() %>% month()  == 1) &
         (input.string$Date %>% max() %>% month()  > 2) ){
        input.string[
          input.string$Date %>% month() == 1, 
        ]$Date <- input.string[
          input.string$Date %>% month() == 1, 
        ]$Date + years(1)
      }
      
      input.string %>%
        mutate(
          Amount = as.numeric(sub(',', '', sub('\\$', '', Amount)))
        ) %>%
        arrange(Date, Amount, Description) -> input.string
    }
    input.string
  }
}

# ---- Capital One parser ----
#
# Capital One changes its layout often, so nothing here relies on line counts or
# a fixed field order. Each field is recognized by what it looks like:
#   date:        "Pending", "Dec 11", "Dec" + "11", "12/11/2026", ...
#   amount:      "$1,234.50", "-$5.00", ...
#   card:        ends in "...1234"
#   category:    one of known_categories
#   description: whatever text is left
# Missing categories and cards are left blank, unrecognized text goes in an
# "Extra" column, and anything ambiguous is an error rather than a guess.

known_categories <- c(
  'Airfare', 'Car Rental', 'Dining', 'Entertainment', 'Fee/Interest Charge',
  'Gas/Automotive', 'Grocery', 'Healthcare', 'Insurance', 'Internet', 'Lodging',
  'Merchandise', 'Other', 'Other Services', 'Other Travel', 'Payment',
  'Payment/Credit', 'Phone/Cable', 'Professional Services', 'Utilities'
)

month_pattern <- paste0(
  '(?:', paste(c(month.name, month.abb, 'Sept'), collapse = '|'), ')\\.?'
)

parse_error <- function(...){
  stop(safeError(simpleError(paste(...))))
}

# Trimmed, non-empty lines without miles
clean_lines <- function(text_input){
  lines <- text_input %>%
    str_split('[\\r\\n\\t]+') %>%
    unlist() %>%
    str_remove_all('[\\u200b\\ufeff]') %>%
    str_squish() %>%
    # "2x miles", alone or at the end of another field
    str_remove(regex(
      '(^|[\\s\\u2022\\u00b7|,-]+)\\d+(\\.\\d+)?x (miles|points)$',
      ignore_case = TRUE
    )) %>%
    # "+46 miles", only when alone
    str_remove(regex('^(earned )?\\+?[\\d,]+ (miles|points)$', ignore_case = TRUE))
  lines[lines != '']
}

# Standardize dates to "Pending", "month-day" or "year-month-day". NA if not a date
read_dates <- function(lines){
  lines <- str_remove(
    lines, regex('^(mon|tue|wed|thu|fri|sat|sun)[a-z]*\\.?,? ', ignore_case = TRUE)
  )
  named <- str_match(lines, regex(
    paste0('^(', month_pattern, ') (\\d{1,2})(?:,? (\\d{4}))?$'), ignore_case = TRUE
  ))
  slashed <- str_match(lines, '^(\\d{1,2})/(\\d{1,2})(?:/(\\d{2}|\\d{4}))?$')
  iso <- str_match(lines, '^(\\d{4})-(\\d{1,2})-(\\d{1,2})$')

  month <- coalesce(
    as.character(match(tolower(str_sub(named[,2], 1, 3)), tolower(month.abb))),
    slashed[,2], iso[,3]
  )
  day <- coalesce(named[,3], slashed[,3], iso[,4])
  year <- coalesce(named[,4], slashed[,4], iso[,2])
  year <- if_else(str_length(year) == 2, paste0('20', year), year)

  case_when(
    toupper(lines) == 'PENDING' ~ 'Pending',
    is.na(month) ~ NA_character_,
    is.na(year) ~ paste(month, day, sep = '-'),
    TRUE ~ paste(year, month, day, sep = '-')
  )
}

# Put dates that are split over two or three lines ("Dec", "11") on one line
join_split_dates <- function(lines){
  is_month <- str_detect(
    lines, regex(paste0('^', month_pattern, '$'), ignore_case = TRUE)
  ) & str_detect(lead(lines, default = ''), '^\\d{1,2},?$')
  has_year <- is_month & str_detect(lead(lines, 2, default = ''), '^20\\d{2}$')

  starts <- which(is_month)
  years <- which(has_year)
  lines[starts] <- paste(lines[starts], str_remove(lines[starts + 1], ','))
  lines[years] <- paste(lines[years], lines[years + 2])
  drop <- c(starts + 1, years + 2)
  if(length(drop) > 0) lines[-drop] else lines
}

is_card <- function(x){
  str_detect(x, regex(
    '(\\.{3}|\\u2026|[*\\u2022]{2,}|ending in) ?\\d{4}$', ignore_case = TRUE
  ))
}

is_category <- function(x) tolower(x) %in% tolower(known_categories)

# Prefer amounts with a "$". Only accept "12.34" if there are none.
is_amount <- function(x){
  x <- str_replace(x, '^\\u2212', '-')
  dollars <- str_detect(x, '^\\(?[-+]? ?\\$ ?-?[\\d,]+(\\.\\d{1,2})?\\)?$')
  if(any(dollars)) dollars else str_detect(x, '^\\(?[-+]?[\\d,]+\\.\\d{2}\\)?$')
}

read_amount <- function(x){
  value <- as.numeric(str_remove_all(x, '[^\\d.]'))
  if_else(str_detect(x, '[-\\u2212(]'), -value, value)
}

# Split lines into one group per transaction. The date isn't necessarily the
# first field, so try each possible number of fields before it and keep the one
# giving the most complete transactions.
split_transactions <- function(lines, dates){
  at <- which(!is.na(dates))
  split_at <- function(n_before){
    starts <- at - n_before
    ends <- c(starts[-1] - 1, length(lines))
    lapply(seq_along(at), function(i){
      rows <- setdiff(starts[i]:ends[i], at[i])
      list(date = dates[at[i]], fields = lines[rows])
    })
  }
  completeness <- function(groups){
    sum(sapply(groups, function(group){
      x <- group$fields
      amount <- is_amount(x)
      (sum(amount) == 1) + any(is_card(x)) + any(is_category(x)) +
        any(!amount & !is_card(x) & !is_category(x))
    }))
  }
  options <- lapply(0:(min(at[1], diff(at)) - 1), split_at)
  options[[which.max(sapply(options, completeness))]]
}

parse_transactions <- function(text_input){
  lines <- join_split_dates(clean_lines(text_input))
  dates <- read_dates(lines)

  # Two dates in a row (e.g. transaction and posted date) are one transaction.
  # Keep the first, unless the other one is "Pending".
  repeated <- which(!is.na(dates) & !is.na(lag(dates)))
  for(i in rev(repeated)){
    if(dates[i] == 'Pending') dates[i - 1] <- 'Pending'
  }
  if(length(repeated) > 0){
    lines <- lines[-repeated]
    dates <- dates[-repeated]
  }
  if(all(is.na(dates))){
    parse_error('No transactions found in the pasted text.')
  }

  groups <- lapply(split_transactions(lines, dates), function(group){
    x <- group$fields
    amount <- which(is_amount(x))
    if(length(amount) != 1){
      parse_error(
        'Expected one amount but found', length(amount), 'in transaction:',
        paste(c(group$date, x), collapse = ' | ')
      )
    }
    group$amount <- read_amount(x[amount])
    x <- x[-amount]

    # Payment descriptions can also end in "...1234", but the real card is
    # repeated in other transactions
    card <- which(is_card(x))
    if(length(card) > 0){
      uses <- sapply(x[card], function(value) sum(lines == value))
      card <- max(card[uses == max(uses)])
      # Without any other description, it is the description and not the card
      if(all(is_category(x[-card]))) card <- integer(0)
    }
    group$card <- if(length(card) > 0) x[card] else NA_character_
    group$text <- if(length(card) > 0) x[-card] else x
    group
  })

  # Learn from recognized categories if they come before or after descriptions
  category_last <- unlist(lapply(groups, function(group){
    known <- is_category(group$text)
    if(sum(known) == 1 && length(known) > 1) which(known) > 1
  }))
  category_last <- is.null(category_last) || mean(category_last) >= 0.5

  # Text in nearly every transaction is a label (e.g. "View details")
  text_uses <- table(unlist(lapply(groups, function(group) unique(group$text))))
  labels <- names(text_uses)[
    text_uses >= 0.8 * length(groups) & length(groups) >= 3
  ]

  output <- bind_rows(lapply(groups, function(group){
    x <- group$text
    category <- which(is_category(x))
    # A new category, if there's just one other piece of text
    if(length(category) == 0 && length(x) == 2) category <- 1:2
    if(length(category) > 0){
      category <- if(category_last) max(category) else min(category)
    }
    rest <- setdiff(seq_along(x), category)
    if(length(rest) == 0){
      parse_error(
        'No description found in transaction:',
        paste(c(group$date, x, group$card, group$amount), collapse = ' | ')
      )
    }
    description <- c(rest[!x[rest] %in% labels], rest)[1]
    extra <- setdiff(rest, description)
    tibble(
      Date = group$date,
      Description = x[description],
      Category = if(length(category) > 0) x[category] else NA_character_,
      Card = group$card,
      Amount = group$amount,
      Extra = if(length(extra) > 0) paste(x[extra], collapse = ' | ') else NA_character_
    )
  }))
  # Only show Extra if there is any
  if(all(is.na(output$Extra))) select(output, -Extra) else output
}

format_capitalone_no_print <- function(input.string){
  if(input.string == ''){
    output <- data.frame(
      `Paste`='',
      Transactions='',
      For='',
      Table=''
    )
  } else {
    output <- parse_transactions(input.string)
    is_pending <- output$Date == 'Pending'

    if(!any(is_pending)){
      has_year <- str_detect(output$Date, '^\\d{4}-')
      output <- output %>%
        mutate(Date = if_else(has_year, Date, paste(year(today()), Date, sep = '-')) %>% ymd()) %>%
        arrange(Date, Amount, Description)
      
      # In case it is the end/beginning of the year
      if(!any(has_year) &
         (output$Date %>% min() %>% month()  == 1) &
         (output$Date %>% max() %>% month()  > 2) ){
        output[
          output$Date %>% month() > 1,
        ]$Date <- output[
          output$Date %>% month() > 1,
        ]$Date - years(1)
        output <- output %>% 
          arrange(Date, Amount, Description)
      }
    } else if(!all(is_pending)){
      stop(safeError(simpleError(
        'Found both pending and posted transactions. Paste them in separate boxes.'
      )))
    }
  }
  output 
}

