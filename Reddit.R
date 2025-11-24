library(httr)
library(dplyr)
library(jsonlite)
library(magick)
library(caTools)

setwd("/home/rstudio/ribsocheesecake")

print("RIBS OR CHEESECAKE")
creds=readLines("creds.txt")
source("functions.R")

key=creds[21]
qw=c("ribs","cheesecake") %>% sample(1)

headers = c(
  Authorization = key
)

params = list(
  query = qw,
  page= sample(12,1),
  per_page = "80"
)
s=NULL; while(is.null(s)){
  res <- httr::GET(url = "https://api.pexels.com/v1/search", httr::add_headers(.headers=headers), query = params)
  stop_for_status(res)
  b=content(res)$photos %>% lapply("[",c("width","height","src","alt")) %>% lapply(data.frame) %>% lapply(flatten) %>% do.call(rbind,.)
  s=b$src.original[grepl(qw,tolower(b$alt))] %>% sample(1)
}
paste0(s,"?auto=compress&cs=tinysrgb&h=1024&w=1024&fit=crop") %>% image_read %>% image_strip %>% image_write("imx.jpg",format="jpeg",quality=80)


tweet_text=qw %>% toupper


lmno <- creds[22]
image_path="imx.jpg"


post_reddit=function(){
  if(!exists("image_url")) imgur_link()
  
  t0 <- POST("https://www.reddit.com/api/v1/access_token",
             authenticate(creds[10], creds[11]),
             user_agent("XYZ"),
             body = list(grant_type="password", 
                         username="Ribs-or-Cheesecake", 
                         password=lmno))
  
  access_token=t0$content %>% rawToChar %>% fromJSON %>% .$access_token
  
  subreddit <- "Ribs_or_Cheesecake"
  title <- tweet_text; if(title=="") title="-"
  
  # Post request
  response <- POST(
    url = "https://oauth.reddit.com/api/submit",
    add_headers(Authorization = paste("bearer", access_token),
                `User-Agent` = "R:RedditImagePoster:v1.0 (by /u/sportbot1119834)"),
    body = list(
      sr = subreddit,
      title = title,
      url = image_url,
      kind = "link",       # Reddit image posts via link use kind=link
      resubmit = TRUE,
      api_type = "json"
    ),
    encode = "form"
  )
}

post_reddit()
