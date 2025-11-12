#### Setup
# Set seed
set.seed(0721)

# Required packages
pckgs <- c("dplyr", "magick", "mgsub", "readxl", "readxl", 
           "rvest", "stringr", "tibble", "tm", "wordcloud")


# Load packages
sapply(pckgs, FUN = require, character.only = TRUE)


#### Functions
# Function to clean the text up
clean_text <- function(x) {
  mgsub(string = x, 
        pattern = c("[[:space:]]+", "[^a-zA-Z0-9 ]"), 
        replacement = c(" ", ""))
}

# Function to extract data		
scrape_data <- function(x) {
  
  key_omit <- paste(c("Activity:","Course Unit", "Course usually offered", 
                      "Taught by:", "Prerequisite:", "course offered"), 
                    collapse = "|")
  
  current_courses <- 
    read_html(x) |>
    html_nodes(".courseblockextra") |>
    html_text() |>
    as_tibble() |>
    filter(!str_detect(tolower(value), tolower(key_omit))) |>
    unlist() |>
    clean_text() |>
    tolower() |>
    paste(collapse = " ")
}


#### Import and scrape data
# create data frame to store data
courses <- 
  read_excel("./data/penn_sp2_courses.xlsx",
             sheet = "courses",
             col_types = rep("text", times = 3)) |>
  rowwise() |>
  mutate(Courses.Text = scrape_data(Courses)) |>
  ungroup() |>
  data.frame()


#### Manipulate corpus
## cull corpus of data	
all <- 
  c(swrk = courses[grep("swrk",tolower(courses$Program)),3], 
    mssp = courses[grep("mssp",tolower(courses $Program)),3],
    npl = courses[grep("npl",tolower(courses $Program)),3])


## create corpus
all_docs <- 
  VCorpus(VectorSource(all))  |>
  # make sure text is lower case
  tm_map(content_transformer(tolower)) |>
  # remove numbers
  tm_map(removeNumbers) |>
  # remove certain words/string
  tm_map(removeWords, 
         c(stopwords("english"), 
           "sp2","mssp","swrk","npld", "penn", "university","courses","faculty","will", 
           "advisor", "requirements", "will", "course", "grade", "students", "student", 
           "week", "activity", "link", "links", "readings", "literature","university", 
           "press", "also","assignment", "independent", "assignments", "reading", "class", 
           "absenteeism", "ability", "expectations", "able", "using","book", "identify",
           "understand", "understanding", "philadelphia", "expect", "expected", "possible", 
           "syllabus", "canvas", "way", "ways", "required", "requires", "seminar", "academic", 
           "access", "york", "cambridge", "paper", "project", "seminar", "addresses", "address", 
           "journal", "chapter", "pennsylvania","book", "books", "term","fall", "spring","catalog",
           "unit","offered","lecture", "usually","also", "including", "include", "taught", "can",
           "units","learn", "either","prerequisite","throughout", "summer", "well","website", 
           "html",".com", "catalog", "2020-21","2020", "2021")) |>
  # remove punctuation
  tm_map(removePunctuation) |>
  # remove white space
  tm_map(stripWhitespace)

# create term-document matrix
docs_tdm <- 
  all_docs |>
  TermDocumentMatrix() |>
  as.matrix() |> 
  data.frame() |>
  rename(swrk = 1,
         mssp = 2,
         npl = 3)


#### Visualize data
##  Place three separate clouds on the same page
dev.new(width=10, height=6, unit="in")
png(file= paste0("./images/sp2_courses_wc_",substring(Sys.Date(), 1,4),".png"), 
    width = 12, height = 6, units = 'in', res = 300, bg = "transparent")
par(mfrow=c(1,3))
# word cloud of mssp courses
wordcloud(rownames(docs_tdm), docs_tdm$mssp, min.freq = 3, 
          scale=c(5, .08), random.order = FALSE, rot.per = 0, 
          max.words = 50,  random.color = FALSE, colors= c("#c31f2b"))
# word cloud of social work courses
wordcloud(rownames(docs_tdm), docs_tdm$swrk, min.freq = 3, 
          scale=c(5, .08), random.order = FALSE, rot.per = 0, 
          max.words = 50, random.color = FALSE, colors= c("#004685"))
# word cloud of nonprofit leadership courses
wordcloud(rownames(docs_tdm), docs_tdm$npl, min.freq = 3, 
          scale=c(5, .08), random.order = FALSE, rot.per = 0, 
          max.words = 50, random.color = FALSE, colors= c("#404041"))
dev.off(); dev.off()


##  Create GIF
# import files
img_files <- list.files("./resources", full.names = TRUE)
names(img_files) <- paste0("Courses in ", c(2021, 2025))

# create GIF
lapply(seq_along(img_files), function(x) {
  current_img <-  image_read(img_files[[x]])
  image_annotate(current_img, text = names(img_files)[[x]], 
                 size = 200, color = "#7F7F7F", gravity = "NorthWest",
                 degrees = 0, location = "+150+50", font = "sans", 
                 boxcolor = NULL)
  
}) |>
  image_join() |>
  image_animate(fps = 0.25) |>
  image_write(path = "./resources/sp2-courses.gif")
