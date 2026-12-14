pacman::p_load('tidyverse', 'lubridate', 'DatawRappr', 
               'zoo', 'rvest', 'readxl', 'readODS',
               'httr', 'jsonlite')

options(timeout = 120)  # longer timeout for slow government servers

# Retry wrapper for download.file — handles 429 rate-limiting from ONS etc.
safe_download <- function(url, destfile, retries = 3, pause = 10, ...) {
  Sys.sleep(3)  # breathing gap to avoid ONS rate-limiting
  for (i in seq_len(retries)) {
    err <- tryCatch({ download.file(url, destfile, quiet = TRUE, mode = 'wb', ...); NULL }, error = function(e) e)
    if (is.null(err)) return(invisible())
    if (i < retries) { message("  429/error on attempt ", i, ", retrying in ", pause * i, "s..."); Sys.sleep(pause * i) }
  }
  stop("Download failed after ", retries, " attempts: ", url)
}

# Retry wrapper for read_html — same rate-limiting protection
safe_read_html <- function(url, retries = 3, pause = 10, ...) {
  Sys.sleep(3)
  # NHS England's CDN serves stale listing pages for a while after a release; a unique query string bypasses it
  if (grepl('england\\.nhs\\.uk', url)) url <- paste0(url, ifelse(grepl('\\?', url), '&', '?'), 'nocache=', as.integer(Sys.time()))
  for (i in seq_len(retries)) {
    result <- tryCatch(rvest::read_html(url, ...), error = function(e) e)
    if (!inherits(result, 'error')) return(result)
    if (i < retries) { message("  read_html error on attempt ", i, ", retrying in ", pause * i, "s..."); Sys.sleep(pause * i) }
  }
  stop("read_html failed after ", retries, " attempts: ", url)
}

# Retry wrapper for read_csv — same rate-limiting protection
safe_read_csv <- function(url, retries = 3, pause = 10, ...) {
  Sys.sleep(3)
  for (i in seq_len(retries)) {
    result <- tryCatch(readr::read_csv(url, ...), error = function(e) e)
    if (!inherits(result, 'error')) return(result)
    if (i < retries) { message("  read_csv error on attempt ", i, ", retrying in ", pause * i, "s..."); Sys.sleep(pause * i) }
  }
  stop("read_csv failed after ", retries, " attempts: ", url)
}

# "Rscript script.R --quick" refreshes only the fast-moving daily/weekly series
# (petrol, diesel, gilts, small boat crossings, BoE base rate, mortgage rates)
# and reuses the last full run's data for everything else — see quick-update.sh.
quick <- '--quick' %in% commandArgs(trailingOnly = TRUE)

# Permanent ids for developers: unlike `position`, these never change when sparklines are reordered.
# New measures take the next unused number; never reuse or renumber. If a label is renamed, rename it here and keep its id.
metric_ids <- tribble(
  ~id, ~label,
  # Economy
  1,  'Inflation',
  2,  'Unemployment',
  3,  'Job vacancies',
  4,  'Real GDP per capita',
  5,  'Payrolled employees',
  6,  'GDP growth (annual rate)',
  7,  'Mortgage arrears',
  8,  'Redundancies',
  9,  'Flights',
  10, 'Debit card spend',
  11, 'Debt-to-GDP ratio',
  12, 'Vehicle production',
  # Living standards
  13, 'Real wages',
  14, 'Average 2-year mortgage rate',
  15, 'Consumer confidence',
  16, 'Petrol price',
  17, 'Diesel price',
  18, 'BoE base rate',
  19, 'Price of a pint',
  20, 'Real disposable income',
  21, 'Electricity price',
  22, 'Average 5-year mortgage rate',
  23, 'Direct debits failing',
  24, 'Price of a coffee',
  25, 'Price of a meal',
  # Housing
  26, 'House prices',
  27, 'Renting a 2-bed',
  28, 'Housing starts',
  29, 'Rough sleeping',
  30, 'Spend on rent',
  31, 'House price to earnings',
  # Government
  32, 'National debt',
  33, 'Gilt yields',
  34, 'Electricity from renewables',
  35, 'Public sector net borrowing',
  36, 'Net government approval',
  # Health
  37, 'NHS waiting list',
  38, 'A&E seen in 4 hours',
  39, 'Long-term sick',
  40, 'Average NHS wait',
  41, 'Seen within 18 weeks',
  42, 'Prompt cancer treatment',
  43, 'Bed occupancy',
  # Crime
  44, 'Prisoners',
  45, 'Prison capacity used',
  46, 'Shoplifting',
  47, 'Survey-based crime',
  48, 'Theft from the person',
  49, 'Crown court caseload',
  50, 'Knife crime',
  # Immigration
  51, 'Small boat crossings',
  52, 'Asylum grants',
  53, 'Net migration',
  54, 'Visas granted',
  # Education
  55, 'School suspensions',
  56, 'School absence',
  57, 'GCSE attainment',
  58, 'A-level attainment',
  59, 'NEETS aged 16-24',
  # Other
  60, 'England world ranking',
  61, 'Live births'
  # New measures go here, from 62
) %>%
  mutate(id = as.integer(id))
stopifnot(!anyDuplicated(metric_ids$id), !anyDuplicated(metric_ids$label))

metric_id_for <- function(labels) {
  missing <- setdiff(labels, metric_ids$label)
  if (length(missing) > 0) stop('No id in metric_ids for: ', paste(missing, collapse = ', '), ' \u2014 add it with the next unused number.')
  metric_ids$id[match(labels, metric_ids$label)]
}

# Shared position-agnostic "build file" logic, used by both the full and
# quick-update paths. Position is attached by the caller afterwards.
compute_file <- function(master_in) {
  master_in <- master_in %>% filter(date >= as.Date('2020-01-01'))

  master.adj <- master_in %>%
    bind_rows(master_in %>%
                group_by(label) %>%
                filter(date == max(date)) %>%
                mutate(date = date - years(1),
                       total = NA),
              master_in %>%
                group_by(label) %>%
                filter(date == max(date)) %>%
                mutate(date = date - years(2),
                       total = NA),
              master_in %>%
                group_by(label) %>%
                filter(date == max(date)) %>%
                mutate(date = date - years(5),
                       total = NA)) %>%
    group_by(label) %>%
    arrange(date) %>%
    mutate(total = zoo::na.locf(total)) %>%
    unique()

  master.adj %>%
    left_join(master.adj %>%
                group_by(label) %>%
                filter(date == max(date)) %>%
                select(label, 'now' = total) %>%
                left_join(master.adj %>%
                            group_by(label) %>%
                            filter(date == max(date) - years(1)) %>%
                            select(label, y1 = total)) %>%
                left_join(master.adj %>%
                            group_by(label) %>%
                            filter(date == max(date) - years(2)) %>%
                            select(label, y2 = total)) %>%
                left_join(master.adj %>%
                            group_by(label) %>%
                            filter(date == max(date) - years(5)) %>%
                            select(label, y5 = total)) %>%
                mutate(change1 = now - y1,
                       change2 = now - y2,
                       change5 = now - y5) %>%
                select(-y1, -y2, -y5)) %>%
    arrange(label, date) %>%
    group_by(label, note, parent, now, change1, change2, change5, up, unit) %>%
    nest(data = c(date, total)) %>%
    ungroup() %>%
    mutate(c1 = ifelse(change1 > 0, up, 'reverse'),
           c1 = ifelse(c1 == 'reverse' & up == 'bad', 'good', c1),
           c1 = ifelse(c1 == 'reverse' & up == 'good', 'bad', c1),
           colour1 = ifelse(c1 == 'bad', 'red', ifelse(c1 == 'good', 'green', 'grey'))) %>%
    mutate(c2 = ifelse(change2 > 0, up, 'reverse'),
           c2 = ifelse(c2 == 'reverse' & up == 'bad', 'good', c2),
           c2 = ifelse(c2 == 'reverse' & up == 'good', 'bad', c2),
           colour2 = ifelse(c2 == 'bad', 'red', ifelse(c2 == 'good', 'green', 'grey'))) %>%
    mutate(c5 = ifelse(change5 > 0, up, 'reverse'),
           c5 = ifelse(c5 == 'reverse' & up == 'bad', 'good', c5),
           c5 = ifelse(c5 == 'reverse' & up == 'good', 'bad', c5),
           colour5 = ifelse(c5 == 'bad', 'red', ifelse(c5 == 'good', 'green', 'grey'))) %>%
    select(label, note, parent, 'colour' = colour1, colour2, colour5, now, 'change' = change1, change2, change5, unit, data) %>%
    mutate(data = map(data, ~ {
      df <- .x
      map2(as.character(df$date), df$total, ~ set_names(list(.y), .x))
    }))
}

# Dynamic NHS financial year (April-March)
fy_start <- ifelse(lubridate::month(Sys.Date()) >= 4, lubridate::year(Sys.Date()), lubridate::year(Sys.Date()) - 1)
nhs_wl_url <- paste0('https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-', fy_start, '-', formatC((fy_start + 1) %% 100, width = 2, flag = '0'), '/')

if (!quick) {

#1. INFLATION

inf <- safe_read_csv('https://www.ons.gov.uk/generator?format=csv&uri=/economy/inflationandpriceindices/timeseries/d7g7/mm23') %>%
  slice(220:nrow(.)) %>%
  select('date' = 1, 'inf' = 2) %>%
  mutate(date = ym(date),
         inf = as.numeric(inf))

#2. REAL GDP PER CAPITA

gdp <- safe_read_csv('https://www.ons.gov.uk/generator?format=csv&uri=/economy/grossdomesticproductgdp/timeseries/ihxw/pn2') %>%
  slice(190:nrow(.)) %>%
  select('date' = 1, 'gdp' = 2) %>%
  mutate(date = yq(date) + months(3) - days(1),
         gdp = as.numeric(gdp),
         gdp = rollsum(gdp, 4, fill = NA, align = 'right'))


#3. UNEMPLOYMENT

unemp <- safe_read_csv('https://www.ons.gov.uk/generator?format=csv&uri=/employmentandlabourmarket/peoplenotinwork/unemployment/timeseries/mgsx/lms') %>%
  slice(310:nrow(.)) %>%
  select('date' = 1, 'unem' = 2) %>%
  mutate(date = ym(date),
         unem = as.numeric(unem))




#4. HOUSE PRICES

hp <- read.csv('https://landregistry.data.gov.uk/app/ukhpi/download/new.csv?from=1991-01-01&location=http%3A%2F%2Flandregistry.data.gov.uk%2Fid%2Fregion%2Funited-kingdom&thm%5B%5D=property_type&in%5B%5D=avg') %>%
  filter(`Reporting.period` == 'monthly') %>%
  (\(d) { pc <- grep('All.property|Pob.math', names(d), ignore.case = TRUE)[1]; tibble(date = ym(d$Period), price = as.numeric(d[[pc]])) })()


#5. NHS WAITING LISTS

wl.url <- nhs_wl_url %>%
  safe_read_html() %>%
  html_nodes('a') %>%
  html_attr('href') 

safe_download(wl.url[grepl('Overview-Timeseries', wl.url)],destfile = 'downloads/latest-waiting-list.xlsx')

waits <- read_excel('downloads/latest-waiting-list.xlsx', skip = 11) %>%
  select('date' = 2, 'total' = 22, 'average' = 3, 'within18' = 8) %>%
  mutate(total = as.numeric(total),
         within18 = 100 * as.numeric(within18),
         date = as.Date(as.numeric(date)),
         average = as.numeric(average)) %>%
  filter(!is.na(total)) %>%
  mutate(date = zoo::na.approx(date),
         date = as.Date(date, origin = '1899-12-30'))


#6. IMMIGRATION

im.url <- 'https://www.ons.gov.uk/peoplepopulationandcommunity/populationandmigration/internationalmigration/datasets/longterminternationalimmigrationemigrationandnetmigrationflowsprovisional' %>%
  safe_read_html() %>%
  html_nodes('.btn--thick') %>%
  html_attr('href')

safe_download(paste0('https://www.ons.gov.uk', im.url[1]) , 'downloads/immigration.xlsx')

imm <- read_excel('downloads/immigration.xlsx', 5, skip = 5)  %>%
  select('flow' = 1, 'date' = 2, 'total' = 3) %>%
  filter(grepl('Net', flow)) %>%
  mutate(date = lubridate::my(date)) %>%
  select(date, total)

closeAllConnections()


#7. HOUSING STARTS
'https://www.ons.gov.uk/peoplepopulationandcommunity/housing/datasets/ukhousebuildingpermanentdwellingsstartedandcompleted' %>%
  safe_read_html() %>%
  html_nodes('.btn--thick') %>%
  html_attr('href') %>%
  paste0('https://www.ons.gov.uk', .) %>%
  safe_download(destfile = 'downloads/houses.xlsx')

housing <- read_excel('downloads/houses.xlsx', 6, skip = 5) %>%
  select('date' = 2, 'start' = 3, 'complete' = 7) %>%
  mutate(date = lubridate::my(gsub('(.*) - ','', date )),
         rolling = rollsum(start, 4, align = 'right', 
                           fill = NA))  %>%
  select(date, 'start' = rolling)




#8. CRIME

crime.url <- 'https://www.ons.gov.uk/peoplepopulationandcommunity/crimeandjustice/datasets/crimeinenglandandwalesappendixtables'  %>%
  safe_read_html() %>%
  html_nodes('.btn--thick') %>%
  html_attr('href')

safe_download(paste0('https://www.ons.gov.uk', crime.url[1]) , 'downloads/crime.xlsx')

crime <- read_excel('downloads/crime.xlsx', 4, skip = 7) %>%
  select(1:ncol(.)) %>%
  gather(date, t, 2:ncol(.)) %>%
  rename('offence' = 1, 'date' = 2) %>%
  mutate(date = lubridate::my(substr(trimws(gsub('(.*) to', '', date)), 1, 8)),
         t = as.numeric(t),
         offence = gsub(' \\[(.*)', '', offence)) %>%
  filter(grepl('ALL CSEW HEADLINE', offence), !is.na(t)) %>%
  mutate(t = t * 1000) %>%
  spread(offence, t) %>%
  rename('Without fraud' = 2, 'With fraud' = 3)

}

#9. SMALL BOATS

boat_url = "https://www.gov.uk/government/publications/migrants-detected-crossing-the-english-channel-in-small-boats" %>%
  safe_read_html() %>%
  html_nodes('a') %>%
  html_attr('href') 


safe_download(boat_url[grepl('.ods', boat_url)][1],
              'downloads/boats.ods')

boats.daily <- readODS::read_ods('downloads/boats.ods', 3)  %>%
  mutate(date = lubridate::dmy(Date),
         rolling = rollsum(`Migrants arrived`, 365, align = 'right', fill = NA)) %>%
  select(date, 'migrants' = 2, 
         'boats' = 3,  rolling) 

dates.boats <- seq(max(boats.daily$date), min(boats.daily$date), by = '-7 days')

boats <- boats.daily %>% filter(date %in%  dates.boats) 

if (!quick) {

#10. INACTIVITY BY REASON

inac <- safe_read_csv('https://www.ons.gov.uk/generator?format=csv&uri=/employmentandlabourmarket/peoplenotinwork/economicinactivity/timeseries/lf69/lms') %>%
  slice(300:nrow(.)) %>%
  rename('date' = 1, 'total' = 2) %>%
  mutate(date = lubridate::ym(date), 
         total = 1000 * as.numeric(total))

}

#11. BASE RATES

bra <- 'https://www.bankofengland.co.uk/boeapps/database/Bank-Rate.asp#' %>%
  safe_read_html() %>%
  html_table() %>%
  nth(1) %>%
  select('date' = 1, 'rate' = 2) %>%
  mutate(date = lubridate::dmy(date))

br <-  bra %>%
  arrange(date) %>%
  mutate(step_date = date - days(1),
         step_rate = lag(rate)) %>%
  filter(!is.na(step_rate)) %>%
  select(date = step_date, rate = step_rate) %>%
  bind_rows(bra,
            bra %>% 
              filter(date == max(date)) %>%
              mutate(date = Sys.Date()),
            tibble(date = Sys.Date() - years(1)))  %>%
  arrange((date))  %>%
  mutate(rate = zoo::na.locf(rate)) 



if (!quick) {

#12. Job vacancies

vac <- 'https://www.ons.gov.uk/generator?format=csv&uri=/employmentandlabourmarket/peopleinwork/employmentandemployeetypes/timeseries/ap2y/unem' %>%
  read_csv() %>%
  slice(150:nrow(.)) %>%
  select('date' = 1, 'vacancies' = 2) %>%
  mutate(date = lubridate::ym(date),
         vacancies = 1000 * as.numeric(vacancies))


#13. real wages (regular pay seasonally adjusted)

wages <- safe_read_csv('https://www.ons.gov.uk/generator?format=csv&uri=/employmentandlabourmarket/peopleinwork/earningsandworkinghours/timeseries/kai7/emp',
                  skip = 150) %>%
  select('date' = 1, 'pay' = 2)  %>%
  mutate(date = lubridate::ym(date)) %>%
  left_join(safe_read_csv('https://www.ons.gov.uk/generator?format=csv&uri=/economy/inflationandpriceindices/timeseries/d7bt/mm23')  %>%
              slice(200:nrow(.)) %>%
              select('date' = 1, 'inf' = 2) %>%
              # keep monthly rows only — ym() parses "2026 Q3" as March
              filter(grepl('^\\d{4} [A-Z]{3}$', date)) %>%
              mutate(date = lubridate::ym(date),
                     inf = as.numeric(inf),
                     inf2 = inf / last(inf)))  %>%
  mutate(realpay = pay / inf2) %>%
  select(date, 'wages' = realpay)

}


#14. petrol & diesel prices (DESNZ weekly road fuel prices)
# GOV.UK page moved; scrape new URL with fallback to known asset
fuel_url <- tryCatch({
  links <- 'https://www.gov.uk/government/statistics/weekly-road-fuel-prices' %>%
    safe_read_html() %>%
    html_nodes('a') %>%
    html_attr('href')
  url <- links[grepl('CSV.*2018.*\\.csv$', links, ignore.case = TRUE)] %>%
    .[!grepl('2003_to_2017', .)] %>%
    .[1]
  if (is.na(url)) stop('No matching fuel CSV found')
  url
}, error = function(e) {
  message('Fuel URL scrape failed, using fallback: ', conditionMessage(e))
  'https://assets.publishing.service.gov.uk/media/6a79e642e9c8ef7358ccc0b5/CSV__2018_-__.csv'
})

safe_download(fuel_url, 'downloads/fuel_prices.csv')

fuel_raw <- read_csv('downloads/fuel_prices.csv', show_col_types = FALSE)

petrol <- fuel_raw %>%
  select('date' = 1, 'petrol' = 2) %>%
  mutate(date = lubridate::dmy(date),
         petrol = petrol / 100) %>%
  filter(!is.na(date))

if (!quick) {

#15. government approval

tryCatch({
  'https://api-test.yougov.com/public-data/v5/uk/trackers/government-approval/download/' %>%
    safe_download(paste0('downloads/', 'approval.xlsx'))
}, error = function(e) {
  message('YouGov download failed (SSL/timeout): ', conditionMessage(e), '. Skipping government approval.')
})

app <- tryCatch({
  read_excel('downloads/approval.xlsx') %>%
    gather(date, t, 2:ncol(.)) %>%
    select('q' = 1, date, t) %>%
    filter(grepl('prov', q)) %>%
    spread(q, t) %>%
    mutate(net = 100 * (Approve - Disapprove),
           date = lubridate::ymd(date))  %>%
    select(date, net)
}, error = function(e) {
  message('Could not parse approval.xlsx, returning empty tibble')
  tibble(date = as.Date(character()), net = numeric())
})


#16. consumer confidence

# Historic data supplied by the Times business desk, sourced directly from GfK/NIM
# (GfK's raw Overall Index Score isn't otherwise available as a downloadable
# time series — FRED/OECD's "composite consumer confidence" series is a
# differently-constructed measure and is NOT comparable/mergeable with it).
# This file is version-controlled and each run writes the scraped latest figure
# back into it (see below), since older releases drop off NIQ's press-release
# listing. Do not point this at downloads/ (gitignored).
consumer_historic <- read_csv('data/gfk_consumer_historic.csv') %>%
  mutate(date = lubridate::ymd(date))

# Scrape GfK/NIQ's own press release for the latest published headline score,
# and append it if it's newer than the historic file's last entry.
consumer_latest <- tryCatch({
  gfk_links <- safe_read_html('https://nielseniq.com/global/en/news-center/press-releases/') %>%
    html_nodes('a') %>%
    html_attr('href')
  gfk_url <- gfk_links[grepl('consumer-confidence', gfk_links, ignore.case = TRUE)][1]

  gfk_text <- safe_read_html(gfk_url) %>% html_text2()
  gfk_score_text <- str_extract(gfk_text, '(?:Consumer Confidence Index|Overall Index Score) was[^.]*\\.')

  gfk_value <- str_match(gfk_score_text, '(?:to|at) (-?\\d+(?:\\.\\d+)?) in [A-Za-z]+')[, 2]
  gfk_month <- str_match(gfk_score_text, '(?:to|at) -?\\d+(?:\\.\\d+)? in ([A-Za-z]+)')[, 2]
  # Dateline format varies between "London, Month Day, Year" and "London (Month Day, Year)"
  gfk_year <- str_match(gfk_text, 'London\\s*[,(]\\s*[A-Za-z]+\\s+\\d{1,2},?\\s*(\\d{4})')[, 2]

  gfk_date <- lubridate::my(paste(gfk_month, gfk_year))

  if (is.na(gfk_date) || is.na(gfk_value)) stop('could not parse GfK press release')
  tibble(date = gfk_date, consumer = as.numeric(gfk_value))
}, error = function(e) {
  message('  GfK press release scrape failed, using historic data only: ', conditionMessage(e))
  tibble(date = as.Date(character()), consumer = numeric())
})

consumer <- consumer_historic %>%
  filter(!date %in% consumer_latest$date) %>%
  bind_rows(consumer_latest) %>%
  arrange(date)

write_csv(consumer, 'data/gfk_consumer_historic.csv')



#17.  renewables

rlink <- 'https://www.gov.uk/government/statistics/electricity-section-5-energy-trends' %>%
  safe_read_html() %>%
  html_nodes('a')   %>%
  html_attr('href')

rlink[grepl('5.1_', rlink)] %>% unique() %>%
  safe_download('downloads/renewables.xlsx')

r1 <- read_excel('downloads/renewables.xlsx', 'Quarter', skip = 5)  %>%
  slice(40:80) %>%
  filter(`Generator type` == 'All generating companies') %>%
  gather(date, t, 3:ncol(.)) %>%
  mutate(date = gsub("[\r\n]", "", date),
         q = substr(date, 9, 9),
         y = substr(trimws(date), 11,14),
         date = lubridate::yq(paste(y, q)) + months(3) - days(1),
         t = as.numeric(t))


ren <- r1 %>%
  filter(grepl('Total all', Fuel)) %>%
  select(date,  'total' = t) %>%
  left_join(r1 %>% 
              filter(grepl('Hydr|Total wind|Solar|Bioener', Fuel)) %>%
              group_by(date) %>%
              summarise('renewable' = sum(t, na.rm = T))) %>%
  mutate(renewablepc = 100 * renewable / total)

}


#18. gov borrowing (rates)

gilts.daily <- 'https://www.bankofengland.co.uk/boeapps/database/fromshowcolumns.asp?Travel=NIxIRxSUx&FromSeries=1&ToSeries=50&DAT=ALL&FNY=&CSVF=TT&html.x=54&html.y=45&C=C6S&Filter=N' %>%
  safe_read_html() %>%
  html_table() %>%
  nth(1) %>%
  select('date' = 1, 'yield' = 2) %>%
  mutate(date = lubridate::dmy(date)) 


gilts.dates <- seq(max(gilts.daily$date), min(gilts.daily$date), by = "-7 days")


gilts <- gilts.daily %>% filter(date %in% gilts.dates)

if (!quick) {

#19  asylum grants

as.u <- 'https://www.gov.uk/government/statistical-data-sets/immigration-system-statistics-data-tables#asylum' %>%
  safe_read_html() %>%
  html_nodes('.gem-c-attachment-link .govuk-link') %>%
  html_attr('href')

safe_download(as.u[grepl('/asylum-claims-datasets', as.u)], 'downloads/asylumclaims.xlsx')

asylum <- read_excel('downloads/asylumclaims.xlsx', 11, skip = 1) %>%
  mutate(date = lubridate::yq(Quarter) + months(3) - days(1)) %>%
  filter(`Case outcome group` == 'Grant of Protection') %>%
  group_by(date) %>%
  summarise(protec = sum(Decisions)) %>%
  mutate(protec = rollsum(protec, 4, align = 'right', fill = NA)) 



#20. direct debit failure rate

dd.url <- 'https://www.ons.gov.uk/economy/economicoutputandproductivity/output/datasets/monthlydirectdebitfailurerateandaveragetransactionamount' %>%
  safe_read_html() %>%
  html_nodes('.btn--thick') %>%
  html_attr('href')
safe_download(paste0('https://www.ons.gov.uk', dd.url[1]), 'downloads/dd.xlsx')
dd <- read_excel('downloads/dd.xlsx', 4, skip = 4) %>%
  mutate_at(2:ncol(.), function(x) 100 * x) %>%
  select('date' = 1, 'ddfail' = 2)


#21. A&E 


ae.links <- 'https://www.england.nhs.uk/statistics/statistical-work-areas/ae-waiting-times-and-activity/' %>%
  safe_read_html() %>%
  html_nodes('a') %>%
  html_attr('href')

ae.links[grepl('Monthly-AE', ae.links)] %>%
  safe_download(destfile = 'downloads/latest-ae.xls')

ae <- read_excel('downloads/latest-ae.xls', 2) %>%
  select('date' = 1, 'pc4hour' = 10) %>%
  mutate_at(1:2, as.numeric) %>%
  mutate(date = as.Date(date, origin = '1899-12-30'),
         pc4hour = 100 * pc4hour) %>%
  filter(!is.na(date)) 


#22. private rents

'https://www.ons.gov.uk/economy/inflationandpriceindices/datasets/priceindexofprivaterentsukmonthlypricestatistics' %>%
  safe_read_html() %>%
  html_nodes('.btn--thick') %>%
  html_attr('href') %>%
  nth(1) %>%
  paste0('https://www.ons.gov.uk', .) %>%
  safe_download('downloads/rents.xlsx')

rent <- read_excel('downloads/rents.xlsx', 4, skip = 2)  %>%
  filter(`Area name` == "United Kingdom") %>%
  select('date' = 1, 'rent2bed' = 16)  %>%
  mutate(rent2bed = as.numeric(rent2bed)) 

# 23. PRISONS

prison_dw <- tryCatch({
  tmp_dw <- tempfile(fileext = '.csv')
  httr::GET('https://datawrapper.dwcdn.net/XLaXA/4/dataset.csv',
            httr::config(ssl_verifypeer = FALSE),
            httr::write_disk(tmp_dw, overwrite = TRUE))
  read_tsv(tmp_dw, show_col_types = FALSE) %>%
    mutate(date = lubridate::my(Date),
           prison = as.numeric(Population)) %>%
    select(date, prison)
}, error = function(e) {
  message('Datawrapper prison data failed (SSL/network): ', conditionMessage(e))
  tibble(date = as.Date(character()), prison = numeric())
})

prison_capacity_dw <- tryCatch({
  tmp_dw2 <- tempfile(fileext = '.csv')
  httr::GET('https://datawrapper.dwcdn.net/XLaXA/4/dataset.csv',
            httr::config(ssl_verifypeer = FALSE),
            httr::write_disk(tmp_dw2, overwrite = TRUE))
  read_tsv(tmp_dw2, show_col_types = FALSE) %>%
    mutate(
      date = lubridate::my(Date),
      population = as.numeric(Population),
      usable_capacity = as.numeric(`Useable operational capacity`),
      capacity_pc = 100 * population / usable_capacity
    ) %>%
    select(date, capacity_pc) %>%
    filter(!is.na(date), !is.na(capacity_pc))
}, error = function(e) {
  message('Datawrapper prison capacity failed (SSL/network): ', conditionMessage(e))
  tibble(date = as.Date(character()), capacity_pc = numeric())
})

# Scrape current + previous year GOV.UK pages to fill in months after Datawrapper ends
prison_yr <- lubridate::year(Sys.Date())
prison_urls <- c(prison_yr, prison_yr - 1) %>%
  purrr::map(function(yr) {
    paste0('https://www.gov.uk/government/publications/prison-population-monthly-prison-figures-', yr) %>%
      safe_read_html() %>%
      html_nodes('a') %>%
      html_attr('href') %>%
      .[grepl('prison-pop', ., ignore.case = TRUE) & grepl('\\.ods$', ., ignore.case = TRUE)]
  }) %>%
  unlist() %>%
  unique()

prison_govuk <- purrr::map_dfr(prison_urls, function(url) {
  tmp <- tempfile(fileext = '.ods')
  tryCatch({
    download.file(url, tmp, quiet = TRUE)
    df <- readODS::read_ods(tmp, 1)
    total_row <- df[grepl('^Total$', df[[1]]), ]
    pop <- as.numeric(gsub('[^0-9.]', '', total_row[[5]][1]))
    op_capacity <- as.numeric(gsub('[^0-9.]', '', total_row[[4]][1]))
    date_str <- gsub('Monthly Bulletin - ', '', names(df)[1])
    tibble(date = lubridate::my(date_str), prison = pop, op_capacity = op_capacity)
  }, error = function(e) NULL)
})

# GOV.UK takes precedence for any overlapping months
prison <- bind_rows(prison_govuk, prison_dw) %>%
  select(date, prison) %>%
  arrange(date) %>%
  distinct(date, .keep_all = TRUE)

prison_capacity_govuk <- prison_govuk %>%
  mutate(capacity_pc = 100 * prison / op_capacity) %>%
  select(date, capacity_pc) %>%
  filter(!is.na(date), !is.na(capacity_pc), is.finite(capacity_pc))

prison_capacity <- bind_rows(prison_capacity_govuk, prison_capacity_dw) %>%
  arrange(date) %>%
  distinct(date, .keep_all = TRUE)



# 24. NEETS
'https://www.ons.gov.uk/employmentandlabourmarket/peoplenotinwork/unemployment/datasets/youngpeoplenotineducationemploymentortrainingneettable1' %>%
  safe_read_html() %>%
  html_nodes('.btn--thick')  %>%
  html_attr('href') %>%
  paste0('https://www.ons.gov.uk', .)  %>%
  safe_download(., destfile = 'downloads/neets.xlsx')

neets <- read_excel('downloads/neets.xlsx', 2)  %>%
  select('date' = 1, 'neet' = 6) %>%
  mutate(date = lubridate::my(gsub('(.*)-', '', date)),
         neet = as.numeric(neet))  %>%
  filter(!is.na(neet), !is.na(date))


# 24b. SUSPENSIONS (termly, England)

safe_download(
  'https://content.explore-education-statistics.service.gov.uk/api/releases/0e388e4d-3748-49a4-984c-08dece27c222/files?fromPage=ReleaseDownloads',
  'downloads/exclusions.zip'
)

unzip('downloads/exclusions.zip', files = 'data/exc_termly_by_geography.csv', exdir = 'downloads')

suspensions <- read_csv('downloads/data/exc_termly_by_geography.csv') %>%
  filter(geographic_level == 'National', education_phase == 'Total') %>%
  mutate(
    start_year = as.integer(substr(as.character(time_period), 1, 4)),
    end_year = 2000 + as.integer(substr(as.character(time_period), 5, 6)),
    quarter = case_when(
      time_identifier == 'Autumn term' ~ 'Q4',
      time_identifier == 'Spring term' ~ 'Q1',
      time_identifier == 'Summer term' ~ 'Q2',
      TRUE ~ NA_character_
    ),
    year = if_else(time_identifier == 'Autumn term', start_year, end_year),
    date = lubridate::yq(paste(year, quarter)) + months(3) - days(1)
  ) %>%
  select(date, susp_rate) %>%
  filter(!is.na(date), !is.na(susp_rate))


# 24c. SCHOOL ABSENCE (termly, England)

safe_download(
  'https://content.explore-education-statistics.service.gov.uk/api/releases/bc053a9f-7963-4523-9e7b-08df18a929bb/files?fromPage=ReleaseDownloads',
  'downloads/absence.zip'
)

unzip('downloads/absence.zip', files = 'data/Absence_2term_nat_reg_la_termly.csv', exdir = 'downloads')

absence <- read_csv('downloads/data/Absence_2term_nat_reg_la_termly.csv') %>%
  filter(geographic_level == 'National', education_phase == 'Total') %>%
  mutate(
    start_year = as.integer(substr(as.character(time_period), 1, 4)),
    end_year = 2000 + as.integer(substr(as.character(time_period), 5, 6)),
    quarter = case_when(
      time_identifier == 'Autumn term' ~ 'Q4',
      time_identifier == 'Spring term' ~ 'Q1',
      time_identifier == 'Summer term' ~ 'Q2',
      TRUE ~ NA_character_
    ),
    year = if_else(time_identifier == 'Autumn term', start_year, end_year),
    date = lubridate::yq(paste(year, quarter)) + months(3) - days(1),
    absence_rate = as.numeric(sess_overall_percent)
  ) %>%
  select(date, absence_rate) %>%
  filter(!is.na(date), !is.na(absence_rate))


# 24d. GCSE ATTAINMENT (grade 5+ English & maths, annual, England)

safe_download(
  'https://content.explore-education-statistics.service.gov.uk/api/releases/82886c22-59d8-489d-aa4b-92a25f3ff399/files?fromPage=ReleaseDownloads',
  'downloads/gcse.zip'
)

# filename is year-prefixed (e.g. 202526_...) so match on the stable suffix
gcse.files <- unzip('downloads/gcse.zip', list = TRUE)$Name
gcse.file <- gcse.files[grepl('national_characteristics_by_school_types_provisional\\.csv$', gcse.files)]
unzip('downloads/gcse.zip', files = gcse.file, exdir = 'downloads')

gcse <- read_csv(file.path('downloads', gcse.file)) %>%
  filter(establishment_type_group == 'All state-funded', breakdown_topic == 'Total') %>%
  mutate(
    end_year = 2000 + as.integer(substr(as.character(time_period), 5, 6)),
    date = lubridate::ymd(paste0(end_year, '-08-31')),
    gcse_rate = as.numeric(engmath_95_percent)
  ) %>%
  select(date, gcse_rate) %>%
  filter(!is.na(date), !is.na(gcse_rate))


# 24e. A-LEVEL ATTAINMENT (average point score, annual, England)

safe_download(
  'https://content.explore-education-statistics.service.gov.uk/api/releases/a918dd51-e050-4e34-9179-d7e9ccc7b15b/files?fromPage=ReleaseDownloads',
  'downloads/alevel.zip'
)

# filename is year-suffixed (e.g. ..._201625_API.csv) so match on the stable prefix
alevel.files <- unzip('downloads/alevel.zip', list = TRUE)$Name
alevel.file <- alevel.files[grepl('^data/aggregated_attainment_timeseries.*_API\\.csv$', alevel.files)]
unzip('downloads/alevel.zip', files = alevel.file, exdir = 'downloads')

alevel <- read_csv(file.path('downloads', alevel.file)) %>%
  filter(cohort == 'A level', breakdown == 'All students') %>%
  mutate(
    end_year = 2000 + as.integer(substr(as.character(time_period), 5, 6)),
    date = lubridate::ymd(paste0(end_year, '-08-31')),
    aps = as.numeric(aps_per_entry)
  ) %>%
  select(date, aps) %>%
  filter(!is.na(date), !is.na(aps))


# 25. Crown court open caseload


safe_download('https://assets.publishing.service.gov.uk/media/6941934a1ec67214e98f303a/cc_open_tool.xlsx',
              'downloads/cc.xlsx')

cc  <- read_excel('downloads/cc.xlsx', 2, skip = 8) %>%
  mutate(year = zoo::na.locf(year),
         date = lubridate::yq(paste(year, quarter)) + months(3) - days(1)) %>%
  select(date, 'crowncourt' = 3)



# 26. PINT COST

safe_download('https://raw.githubusercontent.com/onsdigital/cpi-items-actions/main/datadownload.xlsx',
              'downloads/pint.xlsx')

pint <- read_excel('downloads/pint.xlsx', 3) %>%
  filter(ID_DESC == 'Premium lager - draught (4.3-7.5%)') %>%
  mutate(date = as.Date(INDEX_DATE),
         total = as.numeric(AVERAGE_PRICE)) %>%
  select(date, total)


# 27. Knife crime

crimelink <- 'https://www.gov.uk/government/statistical-data-sets/police-recorded-crime-and-outcomes-open-data-tables' %>%
  safe_read_html() %>%
  html_nodes('.govuk-link') %>%
  html_attr('href')

safe_download(crimelink[grepl('knife', crimelink)], 'downloads/knifecrime.ods')

knife <- read_ods( 'downloads/knifecrime.ods',  5) %>%
  mutate(year = as.numeric(paste0('20', substr(`Financial Year`, 6,7))),
         q = as.numeric(gsub('Q', '', `Financial Quarter`)),
         q = ifelse(q == 4, 3, (q*3)+3),
         year = ifelse(q == 3, year , year - 1),
         date = lubridate::ym(paste(year, q))) %>%
  group_by(date) %>%
  summarise(knife = sum(`Force Offences`, na.rm = T)) %>%
  mutate(knife = rollsum(knife, 4, fill = NA, align = 'right')) 


# 28. cup of coffee

coffee <- read_excel('downloads/pint.xlsx', 3) %>%
  filter(ID_DESC == 'Restaurant coffee') %>%
  mutate(date = as.Date(INDEX_DATE),
         total = as.numeric(AVERAGE_PRICE)) %>%
  select(date, total)


# 29. Restaurant main

restaurant <- read_excel('downloads/pint.xlsx', 3) %>%
  filter(ID_DESC == 'Restaurant meal - main course') %>%
  mutate(date = as.Date(INDEX_DATE),
         total = as.numeric(AVERAGE_PRICE)) %>%
  select(date, total)

}

# 30. Diesel (reuses DESNZ fuel_prices.csv downloaded in section 14)

diesel <- fuel_raw %>%
  select('date' = 1, 'diesel' = 3) %>%
  mutate(date = lubridate::dmy(date),
         diesel = diesel / 100) %>%
  filter(!is.na(date))

if (!quick) {

# 31. Cancer delays

can.url <- 'https://www.england.nhs.uk/statistics/statistical-work-areas/cancer-waiting-times/'  %>%
  safe_read_html() %>%
  html_nodes('a') %>%
  html_attr('href') 

can.url[grepl('National-Time-Series', can.url)][1] %>%
  safe_download(destfile = 'downloads/latest-cancer.xlsx')

safe_download('https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2024/01/Cancer-Waiting-Times-National-Time-Series-Oct-2009-Sep-2023-with-Revisions.xlsx',
              'downloads/cancer-old.xlsx')



cancer <- read_excel('downloads/latest-cancer.xlsx', 2, skip = 3) %>%
  select('date' = 1, 'cancer62' = 19) %>%
  filter(!is.na(cancer62)) %>%
  mutate(cancer62 = 100 * cancer62) %>%
  bind_rows(read_excel('downloads/cancer-old.xlsx', 2, skip = 3) %>%
              select('date' = 1, 'cancer62' = 47) %>%
              mutate(cancer62 = 100 * cancer62) %>%
              filter(date < as.Date('2022-04-01')))


# 32. bed occupancy

bed.url <- 'https://www.england.nhs.uk/statistics/statistical-work-areas/bed-availability-and-occupancy/critical-care-and-general-acute-beds-urgent-and-emergency-care-daily-situation-reports/' %>%
  safe_read_html() %>%
  html_nodes('a') 

safe_download(html_attr(bed.url[grepl('.xlsx', bed.url)] , 'href'), 
              'downloads/beds.xlsx')

beds <- read_excel('downloads/beds.xlsx', 2, skip = 12) %>%
  select('date' = Month, 'occupancy' = `G&A occupancy rate` ) %>%
  mutate(date = lubridate::my(date), occupancy = 100 * occupancy) %>%
  filter(!is.na(occupancy))

# 33. national debt

debt <- safe_read_csv('https://www.ons.gov.uk/generator?format=csv&uri=/economy/governmentpublicsectorandtaxes/publicsectorfinance/timeseries/hf6w/pusf') %>%
  slice(300:nrow(.)) %>%
  select('date' = 1, 'debt' = 2) %>%
  mutate(date= lubridate::ym(date),
         debt = 1000000000 * as.numeric(debt)) %>%
  filter(!is.na(debt))


# 34. house price to earnings

house.price.earnings <- read.csv('https://landregistry.data.gov.uk/app/ukhpi/download/new.csv?from=1991-01-01&location=http%3A%2F%2Flandregistry.data.gov.uk%2Fid%2Fregion%2Funited-kingdom&thm%5B%5D=property_type&in%5B%5D=avg') %>%
  filter(`Reporting.period` == 'monthly') %>%
  (\(d) { pc <- grep('All.property|Pob.math', names(d), ignore.case = TRUE)[1]; tibble(date = ym(d$Period), price = as.numeric(d[[pc]])) })() %>%
  left_join(safe_read_csv('https://www.ons.gov.uk/generator?format=csv&uri=/employmentandlabourmarket/peopleinwork/earningsandworkinghours/timeseries/kab9/emp') %>%
              slice(140:nrow(.)) %>%
              rename('date' = 1, 'earn' = 2) %>%
              mutate(date = lubridate::ym(date), earn =  as.numeric(earn),
                     earn = 52 * rollmean(earn, 12, fill = NA, align = 'right'))) %>%
  mutate(ratio = price / earn) %>%
  select(date, ratio) %>%
  filter(!is.na(ratio))

#35.  shoplifting

shop <- read_excel('downloads/crime.xlsx', 13, skip = 8) %>%
  gather(date, crimes, 3:(ncol(.)-1)) %>%
  filter(grepl('Shoplifting', `Offence category`)) %>%
  mutate(date = lubridate::my(trimws(gsub('(.*) to ', '', date))),
         crimes = as.numeric(crimes)) %>%
  select('code' = 1, 'category' = 2, date, crimes) %>%
  filter(!is.na(code))



#36. theft from the person

theft.person <- read_excel('downloads/crime.xlsx', 13, skip = 8) %>%
  gather(date, crimes, 3:(ncol(.)-1)) %>%
  filter(grepl('Theft from the person', `Offence category`)) %>%
  mutate(date = lubridate::my(trimws(gsub('(.*) to ', '', date))),
         crimes = as.numeric(crimes)) %>%
  select('code' = 1, 'category' = 2, date, crimes) %>%
  filter(!is.na(code))

#37 PAYROLL EMPLOYEES

rti_url <- 'https://www.ons.gov.uk/employmentandlabourmarket/peopleinwork/earningsandworkinghours/datasets/realtimeinformationstatisticsreferencetableseasonallyadjusted' %>%
  safe_read_html() %>%
  html_nodes('.btn--thick') %>%
  html_attr('href') %>%
  paste0('https://www.ons.gov.uk', .)

safe_download(rti_url[1], 'downloads/rti_sa.xlsx')

# UK total payrolled employees is in table 1 - row label is "United Kingdom"
payrolled <- read_excel('downloads/rti_sa.xlsx',skip = 4, 2) %>%
  mutate(date = lubridate::my(Date)) %>%
  select(date, 'payroll' = 2)


#38. GDP growth (annual rate)

# Official annual (year-on-year) growth rate from the monthly GDP release
# (ED2R, dataset MGDP) — chained-volume, seasonally-adjusted, updates monthly.
gdp.monthly <- safe_read_csv('https://www.ons.gov.uk/generator?format=csv&uri=/economy/grossdomesticproductgdp/timeseries/ed2r/mgdp') %>%
  slice(8:nrow(.)) %>%
  select('date' = 1, 'gdp' = 2) %>%
  mutate(date = ym(date),
         gdp = as.numeric(gdp))


#39. Debt as % of GDP

debt.gdp <-  safe_read_csv('https://www.ons.gov.uk/generator?format=csv&uri=/economy/governmentpublicsectorandtaxes/publicsectorfinance/timeseries/hf6x/pusf') %>%
  slice(270:nrow(.)) %>%
  select('date' = 1, 'debt.gdp' = 2) %>%
  mutate(date= lubridate::ym(date),
         debt.gdp = as.numeric(debt.gdp)) %>%
  filter(!is.na(debt.gdp))


#40. potential redundancies

'https://www.ons.gov.uk/economy/economicoutputandproductivity/output/datasets/advancednotificationofpotentialredundancies' %>%
  safe_read_html() %>%
  html_nodes('.btn--thick') %>%
  html_attr('href') %>%
  nth(1) %>%
  paste0('https://ons.gov.uk', .) %>%
  safe_download('downloads/redundancies.xlsx')

red <- read_excel('downloads/redundancies.xlsx', 4, skip = 4) %>%
  select('date' = 1, 'redundancies' = 4)  %>%
  mutate(redundancies = as.numeric(redundancies)) %>%
  filter(!is.na(redundancies))


#41. electricity price

'https://www.ons.gov.uk/economy/economicoutputandproductivity/output/datasets/systempriceofelectricity'  %>%
  safe_read_html() %>%
  html_nodes('.btn--thick') %>%
  html_attr('href') %>%
  nth(1) %>%
  paste0('https://ons.gov.uk', .) %>%
  safe_download('downloads/electricity.xlsx')

electricity <- read_excel('downloads/electricity.xlsx', 5, skip = 4) %>%
  select('date' = 1, 'electricity' = 2)

#42. debit card spending

'https://www.ons.gov.uk/economy/economicoutputandproductivity/output/datasets/revolutspendingondebitcards' %>%
  safe_read_html() %>%
  html_nodes('.btn--thick') %>%
  html_attr('href') %>%
  nth(1) %>%
  paste0('https://ons.gov.uk', .) %>%
  safe_download('downloads/revolut.xlsx')

debitcard <- read_excel('downloads/revolut.xlsx', 9, skip =4) %>%
  select('date' = 1, 'spending' = 2) %>%
  mutate(date = lubridate::my(date),
         spending = as.numeric(spending))


#43. % spent on rent

'https://www.ons.gov.uk/economy/economicoutputandproductivity/output/datasets/renteraffordability' %>%
  safe_read_html() %>%
  html_nodes('.btn--thick') %>%
  html_attr('href') %>%
  nth(1) %>%
  paste0('https://ons.gov.uk', .) %>%
  safe_download('downloads/rentspend.xlsx')

rentspend <- read_excel('downloads/rentspend.xlsx', 4, skip = 4) %>%
  select('date' = 1, 'rentspend' = 3) %>%
  mutate(date = lubridate::my(date),
         rentspend = 100 * as.numeric(rentspend))

#44. flights 

'https://www.ons.gov.uk/economy/economicoutputandproductivity/output/datasets/dailyukflights' %>%
  safe_read_html() %>%
  html_nodes('.btn--thick') %>%
  html_attr('href') %>%
  nth(1) %>%
  paste0('https://ons.gov.uk', .) %>%
  safe_download('downloads/flights.xlsx')

flights <- read_excel('downloads/flights.xlsx', 5, skip = 4) %>%
  select('date' = 1, 'flights' = 3)


#45. vehicle production

'https://www.ons.gov.uk/economy/economicoutputandproductivity/output/datasets/uknewvehicleregistrationsandproduction' %>%
  safe_read_html() %>%
  html_nodes('.btn--thick') %>%
  html_attr('href') %>%
  nth(1) %>%
  paste0('https://ons.gov.uk', .) %>%
  safe_download('downloads/cars.xlsx')

vehicle <- read_excel('downloads/cars.xlsx', 6, skip = 5) %>%
  select('date' = 1, 'vehicles' = 9 )


#46. Real household disposable income

rhdi <- safe_read_csv('https://www.ons.gov.uk/generator?format=csv&uri=/economy/grossdomesticproductgdp/timeseries/crxx/ukea' , skip = 100)  %>%
  select('date' = 1, 'rhdi' = 2) %>%
  mutate(date = lubridate::yq(date) + months(3) - days(1),
         rhdi = 4*as.numeric(rhdi))


#47. ROUGH SLEEPING

# MHCLG annual autumn snapshot of people sleeping rough on a single night (England).
# Dynamically find the latest snapshot release and its ODS attachment, so this
# survives the annual publication (e.g. autumn 2026 lands in early 2027).
rough_snaps <- 'https://www.gov.uk/government/collections/homelessness-statistics' %>%
  safe_read_html() %>%
  html_nodes('a') %>%
  html_attr('href') %>%
  .[grepl('rough-sleeping-snapshot-in-england-autumn-[0-9]{4}$', .)]

rough_latest <- paste0('https://www.gov.uk',
                       rough_snaps[which.max(as.integer(str_extract(rough_snaps, '[0-9]{4}$')))])

rough_ods <- rough_latest %>%
  safe_read_html() %>%
  html_nodes('a') %>%
  html_attr('href') %>%
  .[grepl('\\.ods$', ., ignore.case = TRUE)] %>%
  .[1]

safe_download(rough_ods, 'downloads/rough_sleep.ods')

# Wide table: Table_1_Total. Year columns run across the header row; the England
# row holds national totals. Locate both dynamically so column shifts don't break it.
rough_raw <- read_ods('downloads/rough_sleep.ods', sheet = 'Table_1_Total', col_names = FALSE)
rough_hdr <- which(rough_raw[[5]] == '2010')[1]
rough_eng <- which(rough_raw[[4]] == 'England')[1]
rough_hdrvals <- as.character(unlist(rough_raw[rough_hdr, ]))
rough_cols <- which(grepl('^20[0-9]{2}$', rough_hdrvals) & suppressWarnings(as.integer(rough_hdrvals)) >= 2010)

rough_sleep <- tibble(date = as.Date(paste0(as.integer(rough_hdrvals[rough_cols]), '-10-01')),
                      rough_sleep = as.numeric(unlist(rough_raw[rough_eng, rough_cols]))) %>%
  filter(!is.na(rough_sleep)) %>%
  arrange(date)


#48. England national team rankings 

eng <- tryCatch({
  tmp_elo <- tempfile(fileext = '.tsv')
  httr::GET('https://eloratings.net/England.tsv',
            httr::config(ssl_verifypeer = FALSE),
            httr::write_disk(tmp_elo, overwrite = TRUE))
  read_tsv(tmp_elo, col_names = FALSE, show_col_types = FALSE) %>%
    select('y'= 1,'m' = 2,'d' = 3,
           'home'= 4,'away'=5,
           'home.elo' = 15, 'away.elo' = 16) %>%
    mutate(date = lubridate::ymd(paste(y,m,d))) %>%
    select(date, home, away, home.elo, away.elo)
}, error = function(e) {
  message('eloratings.net fetch failed (SSL/network): ', conditionMessage(e))
  tibble(date = as.Date(character()), home = character(), away = character(),
         home.elo = numeric(), away.elo = numeric())
})


eng <- bind_rows(eng %>%
            select(date, 'team' = home, 'elo' = home.elo),
          eng %>%
            select(date, 'team' = away, 'elo' = away.elo)) %>%
  filter(team == 'EN') %>%
  filter(date >= as.Date('2020-01-01')) 



#49. Mortgage arrears (% of total mortgage balances)

safe_download('https://www.bankofengland.co.uk/-/media/boe/files/statistics/mortgage-lenders-and-administrators/mlar-longrun-detailed.xlsx',
              'downloads/mlar-longrun-detailed.xlsx')

mlar <- read_excel('downloads/mlar-longrun-detailed.xlsx', sheet = '1.7', col_names = FALSE)

# Quarter columns are identified by Q1-Q4 on row 7, with year labels on row 6.
mlar_q <- as.character(unlist(mlar[7, ]))
mlar_y <- as.character(unlist(mlar[6, ]))
mlar_cols <- which(!is.na(mlar_q) & mlar_q %in% c('Q1', 'Q2', 'Q3', 'Q4'))

mlar_year <- mlar_y[mlar_cols]
for (i in seq_along(mlar_year)) {
  if (is.na(mlar_year[i]) || mlar_year[i] == '') mlar_year[i] <- if (i == 1) NA else mlar_year[i - 1]
}

# Use sub-table C (all regulated + non-regulated) row 11:
# "Balances as % total loan balances".
mlar_c_start <- which(mlar[[1]] == 'C' & grepl('Residential loans to individuals: All', mlar[[3]], ignore.case = TRUE))[1]
mlar_row <- which(seq_len(nrow(mlar)) > mlar_c_start &
                    seq_len(nrow(mlar)) < (mlar_c_start + 40) &
                    mlar[[1]] == '11' &
                    grepl('Balances as % total loan balances', mlar[[3]], ignore.case = TRUE))[1]

mortgage_arrears <- tibble(
  date = lubridate::yq(paste(mlar_year, mlar_q[mlar_cols])) + months(3) - days(1),
  arrears = suppressWarnings(as.numeric(unlist(mlar[mlar_row, mlar_cols])))
) %>%
  filter(!is.na(date), !is.na(arrears)) %>%
  arrange(date)


#51. Public sector net borrowing (monthly)

psnb <- safe_read_csv('https://www.ons.gov.uk/generator?format=csv&uri=/economy/governmentpublicsectorandtaxes/publicsectorfinance/timeseries/j5ii/pusf',
                  show_col_types = FALSE, col_names = FALSE) %>%
  rename('date' = 1, 'psnb' = 2) %>%
  filter(grepl('^[0-9]{4} [A-Z]{3}$', date)) %>%
  # ONS cites this chart series as "-J5II" i.e. sign-flipped, to match headline borrowing figures
  mutate(date = lubridate::ym(date),
         psnb = -1 * as.numeric(psnb) * 1000000)


#54. Entry clearance visas granted, excluding visitor visas (Home Office)

# Same quarterly Home Office "Immigration system statistics" release used for
# asylum grants (section 19). Uses the detailed quarterly dataset (not the
# annual summary table) so we get a genuine rolling 12-month total that updates
# every quarter, the same technique as asylum grants and small boat crossings.
visa_d02_url <- 'https://www.gov.uk/government/statistical-data-sets/immigration-system-statistics-data-tables' %>%
  safe_read_html() %>%
  html_nodes('a') %>%
  html_attr('href') %>%
  .[grepl('entry-clearance-visa-outcomes-datasets.*\\.xlsx$', ., ignore.case = TRUE)] %>%
  .[1]

safe_download(visa_d02_url, 'downloads/visa_outcomes.xlsx')

visa_raw <- read_excel('downloads/visa_outcomes.xlsx', sheet = 'Data_Vis_D02', col_names = FALSE)
visa_hdr <- as.character(unlist(visa_raw[4, ]))
visa_d <- visa_raw[-(1:4), ]
names(visa_d) <- visa_hdr

visas <- visa_d %>%
  filter(`Case outcome` == 'Issued', `Visa type group` != 'Visitor') %>%
  mutate(Decisions = as.numeric(Decisions)) %>%
  group_by(Quarter) %>%
  summarise(total = sum(Decisions, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(date = lubridate::yq(Quarter) + months(3) - days(1)) %>%
  arrange(date) %>%
  mutate(total = rollsum(total, 4, align = 'right', fill = NA)) %>%
  filter(!is.na(total)) %>%
  select(date, total)


#55. Live births (England and Wales, annual)

safe_download('https://www.ons.gov.uk/visualisations/dvc3620/fig01/datadownload.xlsx', 'downloads/births.xlsx')

births <- read_excel('downloads/births.xlsx', 'Figure_1', skip = 9) %>%
  select('date' = 1, 'births' = 2) %>%
  mutate(date = as.Date(paste0(date, '-12-31')),
         births = as.numeric(births)) %>%
  filter(!is.na(births))

}


#56. Mortgage rates (Moneyfacts average 2-year and 5-year fixes)

# Moneyfacts' API only supports "latest value" queries on our customer ID (date
# ranges return error 1503), so we build our own history: splice today's reading
# into data/moneyfacts_mortgage_historic.csv under today's actual date (not
# rounded to month start), replacing any existing row for today if we've already
# run this script today. The historic rows stay first-of-month (as supplied);
# going forward new rows land on whatever date we happened to run on.
mortgage_rates_historic <- read_csv('data/moneyfacts_mortgage_historic.csv') %>%
  mutate(date = as.Date(date))

mf_body <- list(tenors = list('Two-Year Fixed', 'Five-Year Fixed'))
mf_resp <- httr::POST('https://api.moneyfactsgroup.co.uk/averagerates/mortgages/customerId/613000BD-C84F-4F77-8096-E3DD7650DE66',
                       body = jsonlite::toJSON(mf_body, auto_unbox = TRUE),
                       httr::content_type_json(), encode = 'raw')
mf_json <- jsonlite::fromJSON(httr::content(mf_resp, as = 'text', encoding = 'UTF-8'), flatten = TRUE)

mf_rate <- function(tenor_label) {
  idx <- grep(tenor_label, mf_json$tenors$name, fixed = TRUE)
  as.numeric(mf_json$tenors$values[[idx]]$rate[1])
}

mortgage_rates_latest <- tibble(
  date = Sys.Date(),
  rate_2yr = mf_rate('Two-Year Fixed'),
  rate_5yr = mf_rate('Five-Year Fixed')
)

mortgage_rates <- mortgage_rates_historic %>%
  filter(date != mortgage_rates_latest$date) %>%
  bind_rows(mortgage_rates_latest) %>%
  arrange(date)

write_csv(mortgage_rates, 'data/moneyfacts_mortgage_historic.csv')




########## STEP TWO

#COMBINE THEM. Note the order is set by the order you arrange them here

if (!quick) {

  master <- bind_rows(list(
    boats %>%
      mutate(label = 'Small boat crossings',
             note = "Number of people who have crossed the Channel in the past year (Home Office)",
             parent = 'Immigration',
             up = 'bad',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = rolling),
    imm %>%
      mutate(label = 'Net migration',
             note = "Latest annual estimate of UK immigration, minus emigration (ONS)",
             parent = 'Immigration',
             up = 'bad',
             unit = '') %>%
      select(label, note, parent, date, up, unit, total),
    inf %>%
      mutate(label = 'Inflation',
             up = 'bad',
             note = "Consumer prices index, change on previous 12 months (ONS)",
             parent = 'Economy',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = inf),
    unemp %>%
      mutate(label = 'Unemployment',
             up = 'bad',
             note = "Percentage of people not in work but looking for a job (ONS)",
             parent = 'Economy',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = unem),
    vac %>%
      mutate(label = 'Job vacancies',
             note = "Total number of job vacancies (ONS)",
             parent = 'Economy',
             up = 'good',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = vacancies),
    wages %>%
      mutate(label = 'Real wages',
             note = "Average weekly wage, adjusted for inflation (ONS)",
             parent = 'Living standards',
             up = 'good',
             unit = '£') %>%
      select(label, note, parent, date, up, unit, 'total' = wages),
    waits %>%
      mutate(label = 'NHS waiting list',
             note = "Total size of waiting list (NHS England)",
             parent = 'Health',
             up = 'bad',
             unit = '') %>%
      select(label, note, parent, date, up, unit, total),
    gdp %>%
      mutate(label = 'Real GDP per capita',
             up = 'good',
             note = "Annualised quarterly GDP per person, adjusted for inflation (ONS)",
             parent = 'Economy',
             unit = '£') %>%
      select(label, note, parent, date, up, unit, 'total' = gdp),
    mortgage_rates %>%
      mutate(label = 'Average 2-year mortgage rate',
             note = 'Average rate on new 2-year fixed mortgages (Moneyfacts)',
             parent = 'Living standards',
             up = 'bad',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = rate_2yr),
    consumer %>%
      mutate(label = 'Consumer confidence',
             note = "Long-running index of consumers' financial mood (GfK)",
             parent = 'Living standards',
             up = 'good',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = consumer),
    petrol %>%
      mutate(label = 'Petrol price',
             note = "Price of a litre of unleaded petrol (DESNZ)",
             parent = 'Living standards',
             up = 'bad',
             unit = '£') %>%
      select(label, note, parent, date, up, unit, 'total' = petrol),
    hp %>%
      mutate(label = 'House prices',
             up = 'neutral',
             note = "Rolling annual average of sold UK house prices (Land Registry)",
             parent = 'Housing',
             unit = '£') %>%
      select(label, note, parent, date, up, unit, 'total' = price),
    diesel %>%
      mutate(label = 'Diesel price',
             note = "Price of a litre of diesel (DESNZ)",
             parent = 'Living standards',
             up = 'bad',
             unit = '£') %>%
      select(label, note, parent, date, up, unit, 'total' = diesel),
    debt %>%
      mutate(label = 'National debt',
             note = "Size of the national debt (ONS)",
             parent = 'Government',
             up = 'bad',
             unit = '£') %>%
      select(label, note, parent, date, up, unit, 'total' = debt),
    br %>%
      mutate(label = 'BoE base rate',
             up = 'bad',
             note = "Base rate that underpins mortgage and savings rates (Bank of England)",
             parent = 'Living standards',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = rate),
    pint %>%
      mutate(label = 'Price of a pint',
             note = "Average price of a pint of premium lager (ONS)",
             parent = 'Living standards',
             up = 'bad',
             unit = '£') %>%
      select(label, note, parent, date, up, unit, total),
    rhdi %>%
      mutate(label = 'Real disposable income',
             note = "Annualised real household disposable income per person (ONS)",
             parent = 'Living standards',
             up = 'good',
             unit = '£') %>%
      select(label, note, parent, date, up, unit, 'total' = rhdi),
    gilts %>%
      mutate(label = 'Gilt yields',
             note = "10-year government borrowing costs(Bank of England)",
             parent = 'Government',
             up = 'bad',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = yield),
    payrolled %>%
      mutate(label = 'Payrolled employees',
             up = 'good',
             note = "Number of payrolled employees (ONS)",
             parent = 'Economy',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = payroll),
    ren %>%
      mutate(label = 'Electricity from renewables',
             note = "Percentage of UK electricity generated through renewable sources (Department for Energy Security and Net Zero)",
             parent = 'Government',
             up = 'good',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = renewablepc),
    asylum %>%
      mutate(label = 'Asylum grants',
             note = "Number of people granted asylum at initial decision in the past year (Home Office)",
             parent = 'Immigration',
             up = 'neutral',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = protec),
    electricity %>%
      mutate(label = 'Electricity price',
             note = 'System price of electricity per kilowatt-hour, monthly average (ONS, Elexon)',
             parent = 'Living standards',
             up = 'bad',
             unit = 'p') %>%
      select(label, note, parent, date, up, unit, 'total' = electricity),
    gdp.monthly %>%
      mutate(label = 'GDP growth (annual rate)',
             up = 'good',
             note = "Year-on-year growth in UK economic output, seasonally-adjusted and adjusted for inflation (ONS)",
             parent = 'Economy',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = gdp),
    mortgage_rates %>%
      mutate(label = 'Average 5-year mortgage rate',
             note = 'Average rate on new 5-year fixed mortgages (Moneyfacts)',
             parent = 'Living standards',
             up = 'bad',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = rate_5yr),
    rent %>%
      mutate(label = 'Renting a 2-bed',
             note = "Cost of privately renting a 2-bed property (ONS)",
             parent = 'Housing',
             up = 'bad',
             unit = '£') %>%
      select(label, note, parent, date, up, unit, 'total' = rent2bed),
    psnb %>%
      mutate(label = 'Public sector net borrowing',
             note = 'Monthly government borrowing (ONS)',
             parent = 'Government',
             up = 'bad',
             unit = '£') %>%
      select(label, note, parent, date, up, unit, 'total' = psnb),
    prison %>%
      mutate(label = 'Prisoners',
             note = "Total prison population (Ministry of Justice)",
             parent = 'Crime',
             up = 'bad',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = prison),
    prison_capacity %>%
      mutate(label = 'Prison capacity used',
             note = 'Prison population as a percentage of usable operational prison capacity (Ministry of Justice)',
             parent = 'Crime',
             up = 'bad',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = capacity_pc),
    mortgage_arrears %>%
      mutate(label = 'Mortgage arrears',
             note = 'Mortgage balances in arrears as a share of all mortgage balances (Bank of England/FCA MLAR)',
             parent = 'Economy',
             up = 'bad',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = arrears),
    housing %>%
      mutate(label = 'Housing starts',
             note = "Number of housing units on which construction has started in England in the past year (MHCLG)",
             parent = 'Housing',
             up = 'good',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = start),
    rough_sleep %>%
      mutate(label = 'Rough sleeping',
             up = 'bad',
             note = "Estimated number of people sleeping rough on a single night in autumn (MHCLG, England)",
             parent = 'Housing',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = rough_sleep),
    suspensions %>%
      mutate(label = 'School suspensions',
             note = 'Suspension rate in state-funded schools, termly (Department for Education, England)',
             parent = 'Education',
             up = 'bad',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = susp_rate),
    absence %>%
      mutate(label = 'School absence',
             note = 'Overall absence rate in state-funded schools, termly (Department for Education, England)',
             parent = 'Education',
             up = 'bad',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = absence_rate),
    gcse %>%
      mutate(label = 'GCSE attainment',
             note = 'Percentage of pupils achieving grade 5 or above in English and maths GCSEs (Department for Education, England)',
             parent = 'Education',
             up = 'good',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = gcse_rate),
    alevel %>%
      mutate(label = 'A-level attainment',
             note = 'Average A-level point score per entry (Department for Education, England)',
             parent = 'Education',
             up = 'good',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = aps),
    neets %>%
      mutate(label = 'NEETS aged 16-24',
             note = "Percentage of people aged 16-24 who are not in employment, education or training (Department for Education)",
             parent = 'Education',
             up = 'bad',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = neet),
    ae %>%
      mutate(label = 'A&E seen in 4 hours',
             note = "Percentage of A&E patients seen within 4 hours (NHS England)",
             parent = 'Health',
             up = 'good',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = pc4hour),
    red %>%
      mutate(label = 'Redundancies',
             note = "Total potential redundancies from HR1 forms, rolling four-week average (Insolvency Service)",
             parent = 'Economy',
             up = 'bad',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = redundancies),
    flights %>%
      mutate(label = 'Flights',
             note = 'Number of monthly flights to and from UK airports, seasonally-adjusted (ONS, EUROCONTROL)',
             parent = 'Economy',
             up = 'good',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = flights),
    debitcard %>%
      mutate(label = 'Debit card spend',
             up = 'good',
             note = "Monthly debit card spending index from Revolut, where 100 = 2023 average (ONS, Revolut)",
             parent = 'Economy',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = spending),
    rentspend %>%
      mutate(label = 'Spend on rent',
             up = 'bad',
             note = 'Monthly rental spend as a percentage of gross income for new tenancies (ONS, PriceHubble)',
             parent = 'Housing',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = rentspend),
    debt.gdp %>%
      mutate(label = 'Debt-to-GDP ratio',
             up = 'bad',
             note = 'National debt as a percentage of GDP (ONS)',
             parent = 'Economy',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = debt.gdp),
    vehicle %>%
      mutate(label = 'Vehicle production',
             up = 'good',
             note = 'Total number of vehicles made in Britain each month, seasonally-adjusted (ONS, SMMT)',
             parent = 'Economy',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = vehicles),
    inac %>%
      mutate(label = 'Long-term sick',
             up = 'bad',
             note = "Number of people who are inactive due to long-term sickness",
             parent = 'Health',
             unit = '') %>%
      select(label, note, parent, date, up, unit, total),
    shop %>%
      mutate(label = 'Shoplifting',
             note = 'Shoplifting offences recorded by police',
             parent = 'Crime',
             up = 'bad',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = crimes),
    crime %>%
      mutate(label = 'Survey-based crime',
             note = "Victim-based crime estimate using the Crime Survey of England and Wales (ONS)",
             parent = 'Crime',
             up = 'bad',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = `With fraud`),
    app %>%
      mutate(label = 'Net government approval',
             note = "Government approval minus government disapproval (YouGov)",
             parent = 'Government',
             up = 'good',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = net),
    theft.person %>%
      mutate(label = 'Theft from the person',
             note = 'Police-recorded theft of items (includes phone snatching)',
             parent = 'Crime',
             up = 'bad',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = crimes),
    dd %>%
      mutate(label = 'Direct debits failing',
             note = "Monthly direct debit failure rate (ONS)",
             parent = 'Living standards',
             up = 'bad',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = ddfail),
    waits %>%
      mutate(label = 'Average NHS wait',
             note = 'Median number of weeks spent waiting for NHS treatment (NHS England)',
             parent = 'Health',
             up = 'bad',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = average),
    waits %>%
      mutate(label = 'Seen within 18 weeks',
             note = 'Percentage of patients who received hospital treatment within 18 weeks (NHS England)',
             parent = 'Health',
             up = 'good',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = within18),
    cc %>%
      mutate(label = 'Crown court caseload',
             note = "Number of crown court cases currently open (Ministry of Justice)",
             parent = 'Crime',
             up = 'bad',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = crowncourt),
    knife %>%
      mutate(label = 'Knife crime',
             note = "Offences involving a knife, recorded by policer (Home Office)",
             parent = 'Crime',
             up = 'bad',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = knife),
    coffee %>%
      mutate(label = 'Price of a coffee',
             note = "Average price of a cup of takeaway coffee (ONS)",
             parent = 'Living standards',
             up = 'bad',
             unit = '£') %>%
      select(label, note, parent, date, up, unit, 'total' = total),
    restaurant %>%
      mutate(label = 'Price of a meal',
             note = "Average price of a restaurant main course (ONS)",
             parent = 'Living standards',
             up = 'bad',
             unit = '£') %>%
      select(label, note, parent, date, up, unit, 'total' = total),
    cancer %>%
      mutate(label = 'Prompt cancer treatment',
             note = "Percentage starting cancer treatment within 62 days of referral (NHS)",
             parent = 'Health',
             up = 'good',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = cancer62),
    beds %>%
      mutate(label = 'Bed occupancy',
             note = "Percentage of general acute beds occupied (NHS)",
             parent = 'Health',
             up = 'bad',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = occupancy),
    house.price.earnings %>%
      mutate(label = 'House price to earnings',
             note = "Ratio of house prices to average annual wages (ONS)",
             parent = 'Housing',
             up = 'bad',
             unit = 'x') %>%
      select(label, note, parent, date, up, unit, 'total' = ratio),
    eng %>%
      mutate(label = 'England world ranking',
             note = 'England men’s national football team official world ranking (FIFA)',
             parent = 'Other',
             up = 'bad',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = elo),
    visas %>%
      mutate(label = 'Visas granted',
             note = 'Number of visas granted in the past year, excluding visitor visas (Home Office)',
             parent = 'Immigration',
             up = 'neutral',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = total),
    births %>%
      mutate(label = 'Live births',
             note = 'Number of live births registered each year in England and Wales (ONS)',
             parent = 'Other',
             up = 'neutral',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = births)
  )) %>%
    filter(date >= as.Date('2020-01-01'))

  # POSITION SET BY ORDER OF FIRST APPEARANCE ABOVE
  label_order <- master %>%
    select(label) %>%
    unique() %>%
    mutate(position = 1:nrow(.))

  file <- compute_file(master) %>%
    left_join(label_order, by = 'label') %>%
    mutate(id = metric_id_for(label)) %>%
    arrange(position) %>%
    select(id, position, everything())

  file %>%
    write_json('sparklines-page.json', auto_unbox = T, pretty = T)

  file %>%
    write_json('sparklines-slice.json', auto_unbox = T, pretty = T)

} else {

  message('--- Quick update: refreshing petrol, diesel, gilts, small boat crossings, BoE base rate and mortgage rates only ---')

  quick_master <- bind_rows(list(
    petrol %>%
      mutate(label = 'Petrol price',
             note = "Price of a litre of unleaded petrol (DESNZ)",
             parent = 'Living standards',
             up = 'bad',
             unit = '£') %>%
      select(label, note, parent, date, up, unit, 'total' = petrol),
    diesel %>%
      mutate(label = 'Diesel price',
             note = "Price of a litre of diesel (DESNZ)",
             parent = 'Living standards',
             up = 'bad',
             unit = '£') %>%
      select(label, note, parent, date, up, unit, 'total' = diesel),
    gilts %>%
      mutate(label = 'Gilt yields',
             note = "10-year government borrowing costs(Bank of England)",
             parent = 'Government',
             up = 'bad',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = yield),
    boats %>%
      mutate(label = 'Small boat crossings',
             note = "Number of people who have crossed the Channel in the past year (Home Office)",
             parent = 'Immigration',
             up = 'bad',
             unit = '') %>%
      select(label, note, parent, date, up, unit, 'total' = rolling),
    br %>%
      mutate(label = 'BoE base rate',
             up = 'bad',
             note = "Base rate that underpins mortgage and savings rates (Bank of England)",
             parent = 'Living standards',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = rate),
    mortgage_rates %>%
      mutate(label = 'Average 2-year mortgage rate',
             note = 'Average rate on new 2-year fixed mortgages (Moneyfacts)',
             parent = 'Living standards',
             up = 'bad',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = rate_2yr),
    mortgage_rates %>%
      mutate(label = 'Average 5-year mortgage rate',
             note = 'Average rate on new 5-year fixed mortgages (Moneyfacts)',
             parent = 'Living standards',
             up = 'bad',
             unit = '%') %>%
      select(label, note, parent, date, up, unit, 'total' = rate_5yr)
  )) %>%
    filter(date >= as.Date('2020-01-01'))

  if (!file.exists('sparklines-page.json')) {
    stop('Quick mode needs an existing sparklines-page.json to merge into \u2014 run a full update first.')
  }

  previous <- jsonlite::read_json('sparklines-page.json', simplifyVector = FALSE)
  position_lookup <- setNames(sapply(previous, function(r) r$position), sapply(previous, function(r) r$label))

  missing_labels <- setdiff(unique(quick_master$label), names(position_lookup))
  if (length(missing_labels) > 0) {
    stop('Quick mode: no previous position found for: ', paste(missing_labels, collapse = ', '))
  }

  quick_file <- compute_file(quick_master) %>%
    mutate(position = unname(position_lookup[label]))

  # Everything else keeps its previous record, with its id (re)attached
  kept <- Filter(function(r) !(r$label %in% quick_file$label), previous)
  kept <- lapply(kept, function(r) c(list(id = metric_id_for(r$label)), r[setdiff(names(r), 'id')]))

  quick_records <- lapply(seq_len(nrow(quick_file)), function(i) {
    list(
      id = metric_id_for(quick_file$label[[i]]),
      position = quick_file$position[[i]],
      label = quick_file$label[[i]],
      note = quick_file$note[[i]],
      parent = quick_file$parent[[i]],
      colour = quick_file$colour[[i]],
      colour2 = quick_file$colour2[[i]],
      colour5 = quick_file$colour5[[i]],
      now = quick_file$now[[i]],
      change = quick_file$change[[i]],
      change2 = quick_file$change2[[i]],
      change5 = quick_file$change5[[i]],
      unit = quick_file$unit[[i]],
      data = quick_file$data[[i]]
    )
  })

  combined <- c(kept, quick_records)
  combined <- combined[order(sapply(combined, function(r) r$position))]

  combined %>%
    write_json('sparklines-page.json', auto_unbox = T, pretty = T)

  combined %>%
    write_json('sparklines-slice.json', auto_unbox = T, pretty = T)

  message('--- Quick update complete ---')
}

