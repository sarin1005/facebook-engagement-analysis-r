#---------------------------------------------------#
# Social Media Engagement Analysis                  #
#---------------------------------------------------#

# Two factors:
# 1) Sincerity (text-derived): dictionary-based (Brand Personality)
# 2) Content type (non-text): photo / video / album / link / other
# Dependent variable: engagement = likes + comments + shares

rm(list = ls())
##### load libraries ###########################################################
library(tidyverse)
library(lubridate)
library(dplyr)
library(ggplot2)
library(quanteda)
library(SnowballC)
library(readtext)
library(psych)
library(nortest)
library(effects)
library(broom)


##### import data ##############################################################
df <- read.csv("A3-Banks.csv", header= TRUE, na.strings = c("", "NA"), stringsAsFactors = FALSE)
summary(df)
head(df, 10)
str(df)


##### Data Pre-processing #######################################################
# Check variable names to locate post text, engagement, and content type
names(df)

# Create engagement variables
eng_share <- as.numeric(df$statistics.share_count)
eng_like <- as.numeric(df$statistics.like_count)
eng_comment <- as.numeric(df$statistics.comment_count)

# use the summary() function see a brief of descriptive statistics
#summary(eng_share)

# Reactions (Love, Wow, Haha, Sad, Angry, Care) 
reaction_love <- as.numeric(df$statistics.love_count)
reaction_wow <- as.numeric(df$statistics.wow_count)
reaction_haha <- as.numeric(df$statistics.haha_count)
reaction_sad <- as.numeric(df$statistics.sad_count)
reaction_angry <- as.numeric(df$statistics.angry_count)
reaction_care <- as.numeric(df$statistics.care_count)

## Compute the percentage of each type of reactions out of the total reactions.
total_reactions <- reaction_love + reaction_wow + reaction_haha + reaction_sad + reaction_angry + reaction_care
perc_love <- reaction_love / total_reactions
perc_wow <- reaction_wow / total_reactions
perc_haha <- reaction_haha / total_reactions
perc_sad <- reaction_sad / total_reactions
perc_angry <- reaction_angry / total_reactions
perc_care <- reaction_care / total_reactions

# Date and time when a post was created
## Extract year, month, day and treat them as categorical variables
year_post <- as.factor(year(df$creation_time))
summary(year_post)
month_post <- as.factor(month(df$creation_time))
summary(month_post)
day_post <- as.factor(day(df$creation_time))
summary(day_post)


# Convert Date to Weekdays 
weekday <- weekdays(as.Date(df$creation_time))
head(weekday, 10)

weekday_post <- ifelse(weekday == "Sunday",1,
                       ifelse(weekday=="Monday",2,
                              ifelse(weekday=="Tuesday",3,
                                     ifelse(weekday=="Wednesday",4,
                                            ifelse(weekday=="Thursday",5,
                                                   ifelse(weekday=="Friday",6,
                                                          ifelse(weekday=="Saturday",7,99)))))))

head(weekday_post,10)
weekday_post <- as.factor(weekday_post)
str(weekday_post)

# Hour post
hour_post <- as.numeric(hour(df$creation_time))
summary(hour_post)

# Convert Date to Weekend (1 = weekend, 0 = weekday)
weekend_post <- ifelse(weekday == "Sunday",1,
                       ifelse(weekday=="Saturday",1,0))
head(weekend_post,10)
weekend_post <- as.factor(weekend_post)
str(weekend_post)


# type of post
# distribution of content types
table(df$content_type)
df$content_type[df$content_type == ""] <- NA
table(df$content_type, useNA = "ifany")
content_type <- as.factor(df$content_type)
print(content_type)

# create dummy variables for content types
album_post <- ifelse(content_type == "albums", 1, 0)
link_post  <- ifelse(content_type == "links",  1, 0)
photo_post <- ifelse(content_type == "photos", 1, 0)
reshare_post <- ifelse(content_type == "reshare", 1, 0)
status_post<- ifelse(content_type == "status", 1, 0)
video_post <- ifelse(content_type == "videos", 1, 0)
head(album_post,10)
head(link_post,10)
head(photo_post,10)
head(reshare_post,10)
head(status_post,10)
head(video_post,10)

####################################################
# Missing value
# identify missing values
# create a new data frame
df1 <- data.frame(df$post_owner.name, eng_like, eng_comment, eng_share, perc_love, perc_haha, perc_wow, perc_sad, 
                  perc_angry, perc_care, year_post, month_post, day_post, 
                  hour_post, weekday_post, weekend_post, content_type,
                  album_post, link_post, photo_post, reshare_post,status_post, video_post, df$text)
names(df1)[names(df1) == "df.post_owner.name"] <- "post_ownername"
summary(df1)              # overall summary
colSums(is.na(df1))       # check missing value for each column
names(df1)[names(df1) == "df.text"] <- "text"

# remove rows with empty content_type and eng_like
df1 <- df1[!is.na(df1$content_type), ] # removed 199 rows
df1 <- df1[!is.na(df1$eng_like), ] # removed 5 rows
colSums(is.na(df1))   

##### Operationalise Text-derived Variable: Sincerity ############################
# Convert text to lowercase for consistency
df1$text <- tolower(df1$text)

# text length
text_length <- as.numeric(nchar(as.character(df1$text)))
summary(text_length)

# Define Brand Personality – Sincerity dictionary
#stem dictionary
dict_bp<- dictionary(list(
  competence = c("able", "able bodied", "adept", "adroit", "assiduous", "assured", "astute", "award winning", "blooming", "booming", "brainy", "celebratory", "certified", "competence", "competent", "complete", "comprehensive", "concern", "conclusive", "confined", "conglomerate", "conquering", "conscientious", "consistent", "constant", "craftiness", "crafty", "cunning", "dependable", "dexterous", "diligence", "diligent", "doingwell", "dominant", "enterprise", "enterprisingness", "equipotent", "establishment", "everlasting", "exhaustive", "experienced", "exultant", "fail safe", "firm", "first place", "flourishing", "foolproof", "for certain", "forefront", "gainful", "genius", "get ahead", "gifted", "glorious", "governance", "guarantee", "guaranteed", "hard working", "hardworking", "hi tech", "illustrious", "imperishable", "in charge", "in front", "in no doubt", "industrial", "industrialise", "industrialised", "industrialized", "industrious", "industriousness", "industry", "intellectual", "intelligent", "jubilant", "knowing", "knowledgeable", "knowledgeable about", "lasting", "leader", "license", "logical", "long lasting", "long lived", "loyal", "lucrative", "manufacture", "marketable", "mechanical", "mercantile", "methodological", "meticulous", "money making", "moneymaking", "outstanding", "painstaking", "partnership", "perpetual", "persevering", "persistent", "poised", "potent", "prize winning", "procedural", "production", "profit", "profit making", "profitable", "promising", "protected", "proud", "punctilous", "reliable", "responsible", "safe", "salable", "saleable", "scientific", "secure", "self assured", "self confident", "self possessed", "sellable", "smart", "solid", "staunch", "steadfast", "steady", "strong", "successful", "superior", "systematic", "talented", "technical", "thorough", "thoroughgoing", "thriving", "tireless", "topplace", "trusty", "unattackable", "unbeatable", "unbeaten", "unbendable", "undeviating", "unfailing", "unfaltering", "unflagging", "unfluctuating", "unshakable", "unswerving", "unwavering", "up and coming", "unmatched", "vendable", "vendible", "venture", "victorious", "wily", "winning", "witty"), 
  
  excitement = c("active", "aggressive", "artistic", "arty", "autonomous", "avant garde", "awe inspiring", "awesome", "bold", "boldness", "boost", "bracing", "brand new", "brandnew", "brave", "bravery", "breathtaking", "brisk", "colorful", "colourful", "cool", "courage", "courageous", "courageousness", "courant", "crazy", "creative", "creativity", "current", "daring", "dazzling", "designer", "determined", "early", "elevate", "emancipate", "emancipated", "energise", "energising", "energize", "energizing", "enliven", "enlivening", "exalt", "exalting", "excitation", "excite", "excited", "excitement", "exciting", "exhilarate", "exhilarating", "exuberant", "feisty", "forceful", "fresh", "freshness", "gutsy", "happening", "heroic", "heroism", "high spirited", "hip", "imaginative", "independent", "individual", "innovative", "inspiring", "intrepid", "inventive", "invigorating", "lifting", "liven up", "lone", "modern", "modern day", "modernistic", "moving", "nerve", "new", "newly arisen", "nifty", "present", "present day", "prevailing", "pristine", "represent", "risky", "rousing", "shake up", "sharp", "smashing", "sole", "solitary", "solo", "sovereign", "specific", "spine tingling", "spirited", "stimulating", "stirring", "strong willed", "thrilling", "tonic", "trendy", "turn on", "unique", "unconstrained", "undeveloped", "unfettered", "up to date", "up to the minute", "valiant", "vibrant", "vibrate", "vital", "vouge", "young", "youthful"),
  
  ruggedness = c("al fresco", "alfresco", "animal", "animals", "arduous", "beefy", "boisterous", "brutal", "bumpy", "callous", "challenge", "challenging", "coarse", "confrontation", "cowboy", "cragged", "craggy", "crimson", "crudeness", "crudity", "cruel", "dangerous", "daunting", "daybreak", "dayspring", "demanding", "desert", "difficult", "durable", "effortful", "endeavor", "endeavour", "endure", "external", "extinct", "extreme", "extremum", "ferocious", "forcible", "fresco", "freshair", "frontier", "furrow", "godforsaken", "granitelike", "granitic", "grating", "gravel", "grueling", "gruelling", "hard", "hard boiled", "hard hitting", "hardened", "harsh", "hazardous", "hunt", "hunting", "huskiness", "inhumane", "insensitive", "irregular", "jagged", "jeans", "jerking", "jerky", "jolting", "jolty", "jungle", "labourious", "leathery", "macho", "manfully", "manly", "mannish", "masculine", "maverick", "mountainous", "mountains", "nerve racking", "nerve wracking", "open air", "out of door", "out of doors", "outdoor", "outdoors", "outdoorsy", "outer", "outside", "pachydermatous", "perdurable", "perilous", "physical", "plucky", "pointy", "potholed", "prairie", "precarious", "prohibited", "rampageous", "resilient", "rigorous", "robust", "rocklike", "rocky", "rough", "rough textured", "roughened", "roughish", "rugged", "ruggedness", "ruthless", "rutted", "safari", "scraggy", "scratchy", "serrated", "severe", "spartan", "stony", "stout", "straining", "strapping", "strenuous", "strong arm", "struggle", "sturdy", "survivor", "testing", "thick skinned", "touch and go", "tough", "toughened", "toughness", "treacherous", "trek", "trekking", "tricky", "uncharitable", "uncivilised", "uncivilized", "uncomfortable", "uncovered", "undomesticated", "uneven", "unforgiving", "unkind", "unpadded", "unpleasant", "unpolished", "unrefined", "unrelenting", "unsmooth", "unsteady", "untamed", "violent", "weather beaten", "weathered", "weatherworn", "westerly", "western", "wild", "wildlife", "woodland"),
  
  sincerity = c("above board", "accommodating", "accurate", "actual", "affable", "authentic", "benevolent", "benign", "blunt", "bonafide", "bright", "buoyant", "candid", "charitable", "cheerful", "civil", "civilised", "civility", "civilized", "clean cut", "clear cut", "common", "commonplace", "companionable", "compassionate", "congenial", "content", "conventional", "convivial", "cooperative", "cordial", "correct", "courteous", "customary", "decent", "defensible", "earnest", "ebullient", "emotional", "everyday", "existent", "existing", "fact based", "factual", "faithful", "forthcoming", "forthright", "friendly", "generous", "genial", "genuine", "glad", "good", "good hearted", "good humoured", "gracious", "gregarious", "guileless", "hale and hearty", "healthful", "heartfelt", "hearty", "helpful", "honest", "honestness", "honesty", "honorable", "honorableness", "honourable", "honourableness", "humane", "humble", "indisputable", "inimitable", "inspired", "jovial", "kin", "kind", "kindly", "kinship", "legitimate", "legitimatise", "legitimatize", "legitimise", "legitimize", "lucky", "natural", "nourishing", "novel", "obliging", "old fashioned", "open", "openhearted", "ordinary", "original", "originality", "plainspoken", "pleasant", "plentiful", "polite", "politeness", "positive", "practical", "pragmatic", "proper", "properness", "prosper", "prospering", "prosperous", "real", "realistic", "relation", "relations", "relationship", "reliable", "remarkable", "respectable", "responsive", "scrupulous", "self effacing", "sentimental", "simple", "simple minded", "sincere", "single", "small town", "smiling", "sociable", "sprightliness", "standard", "straight", "straightforward", "straightness", "sympathetic", "the right way", "true", "true life", "trustworthy", "truthful", "typical", "unadulterated", "unassuming", "unchanging", "understanding", "unostentatious", "unpretentious", "unquestionable", "unspoilt", "up front", "valid", "veritable", "verity", "vigorous", "virtuous", "vivacious", "warm", "welcoming", "well founded", "well mannered", "wholesome", "unglamorous", "unglamourous", "uninterested"),
  
  sophistication = c("a la mode", "alluring", "amiable", "angelic", "appealing", "aristocracy", "aristocrat", "aristocratic", "aristocratical", "attractive", "baronial", "beautiful", "blue blood", "blue blooded", "brush up", "captivate", "captivating", "celebrated", "charismatic", "charm", "charming", "cherubic", "classy", "cosmopolitan", "cotoure", "courtier", "cultivated", "cultured", "cute", "dandyish", "de luxe", "delicate", "dignified", "distinction", "distinguished", "downy", "dulcet", "edification", "elegant", "eloquent", "enchant", "enchanting", "endearing", "engaging", "ennobling", "enrapture", "enthral", "enthrall", "enthralling", "enticing", "entrancing", "epicurean", "esteemed", "esthetic", "excellent", "exclusive", "exclusivity", "expensive", "exquisite", "exquisitely", "extravagant", "eye catching", "fabulous", "fantabulous", "fascinating", "fashionable", "female", "feminine", "first class", "first rate", "flossy", "fluent", "fragile", "fragrant", "fulgid", "genteel", "gentle", "gentlemanlike", "gentlemanly", "gentlewoman", "gilded", "glamorous", "glamour", "glamourous", "glib", "glib tongued", "glittering", "glossy", "gorgeous", "graceful", "handsome", "haute cotoure", "high born", "high brow", "high class", "high profile", "high status", "highbrowed", "in style", "in vogue", "indulgent", "irreplaceable", "lady", "lord", "lustrous", "luxurious", "magnanimousness", "magnificent", "matchless", "mellifluous", "mellisonant", "nobility", "noble", "noble minded", "nobleman", "nobleness", "noblesse", "noblewoman", "nice looking", "patrician", "photogenic", "picturesque", "pleasing", "polished", "posh", "precious", "preeminence", "prestigious", "pretty", "princely", "queenlike", "queenly", "refined", "renowned", "righteous", "royal", "satin", "satiny", "scintillant", "scintillating", "seductive", "sensational", "seraphic", "shining", "shiny", "silk", "silky", "silver tongued", "snobbish", "sophisticate", "sophisticated", "sophistication", "spectacular", "splendid", "striking", "stunning", "stylish", "suave", "sugariness", "superfine", "top notch", "upmarket", "upper class", "upperclasses", "velvet", "velvety", "voguish", "voluptuary", "voluptuous", "well bred", "womanlike", "womanly")
))

exceptions <- unique((unlist(dict_bp)))

# Create a corpus
corp <- corpus(df1$text)
tokens_clean <- tokens(corp, what="word") %>%
  tokens_tolower() %>%
  tokens(remove_punct = TRUE,
         remove_symbols = TRUE,
         remove_numbers = TRUE,
         remove_url = TRUE,
         split_hyphens = TRUE)

# Remove stopwords except for dictionary-related words
exceptions <- unique(unlist(dict_bp))
custom_stopwords <- setdiff(stopwords("en"), exceptions)
tokens_clean <- tokens_remove(tokens_clean, pattern = custom_stopwords)

# Build a document-feature matrix (DFM)
dfm_base <- dfm(tokens_clean)

# Apply Brand Personality dictionary to DFM
dfm_bp <- dfm_lookup(dfm_base, dictionary = dict_bp, exclusive = TRUE)

# Convert to data frame for analysis
feature_bp <- convert(dfm_bp, to = "data.frame")

# Calculate total word count per post
feature_bp$total_words <- ntoken(dfm_base)

# Calculate sincerity % = sincerity words / total words
feature_bp$sincerity_pct <- ifelse(feature_bp$total_words > 0,
                                   round(feature_bp$sincerity / feature_bp$total_words, 4),
                                   NA)



# Merge dictionary-based sincerity score into the main dataframe
df1 <- cbind(df1, feature_bp[, c("sincerity", "total_words", "sincerity_pct")])

# View summary of sincerity
summary(df1$sincerity_pct)
hist(df1$sincerity_pct, main = "Distribution of Sincerity %", col = "skyblue")

# add new column to a new data frame
df1 <- df1 %>% mutate(sincerity_pct, text_length)
names(df1)[names(df1) == "df$sincerity_pct"] <- "sincerity_pct"


num_vars <- c("eng_like", "eng_comment", "eng_share","perc_love","perc_haha","perc_wow","perc_sad","perc_angry", # select numeric variables
              "perc_care","hour_post","album_post", "link_post","photo_post","reshare_post",
              "status_post","video_post","text_length", "sincerity_pct")
describe(df1[num_vars])


# Compare the use of sincerity words by brand
df1 %>%
  group_by(post_ownername) %>%
  summarise(
    avg_sincerity = mean(sincerity_pct, na.rm = TRUE),
  )

##### Descriptive Statistics ###################################################

# Summary statistics for key numeric variables
describe(df1[, c("eng_like", "eng_comment", "eng_share", 
                 "hour_post", "text_length", "sincerity_pct")])

# Summary of sincerity variable
summary(df1$sincerity_pct)

# Type of post
## Count how many posts for each type
type_post <- group_by(df1, content_type) %>%
  summarise(
    count = n(),
  )
type_post

# Mean engagement by content type
engagement_by_type <- df1 %>%
  group_by(content_type) %>%
  summarise(
    mean_like = mean(eng_like, na.rm = TRUE),
    mean_comment = mean(eng_comment, na.rm = TRUE),
    mean_share = mean(eng_share, na.rm = TRUE),
    n = n()
  )
print(engagement_by_type)

# Correlation among engagement metrics
cor_matrix <- cor(df1[, c("eng_like", "eng_comment", "eng_share")], use = "complete.obs")
print(cor_matrix)

# spearman correlation matrix for numeric variables
numeric_df1 <- df1[sapply(df1, is.numeric)]

library(ggstatsplot)
library(ggplot2)

ggcorrmat_plot1 <- ggcorrmat(
  data = numeric_df1,
  type = "nonparametric",        
  sig.level = 0.05,             
  p.adjust.method = "BH",        
  matrix.type = "lower",        
  colors = c("red", "white", "skyblue"),  
  corrplot.args = list(
    insig = "blank",             
    order = "hclust",            
    number.cex = 0.5,           
    tl.srt = 45,                 
    tl.cex = 0.7                 
  )
) +
  theme(
    axis.text.x = element_text(size = 9, angle = 45, hjust = 1),
    axis.text.y = element_text(size = 9)
  )
ggcorrmat_plot1 # see the full correlation matrix

# Visualizations
## Engagement distributions
# Log-transform engagement variables to reduce right-skew
df1$log_like <- log(df1$eng_like + 1)
df1$log_comment <- log(df1$eng_comment + 1)
df1$log_share <- log(df1$eng_share + 1)

# Visualize raw and log-transformed engagement distributions
par(mfrow = c(2, 3))

# Raw
hist(df1$eng_like, main = "Likes", xlab = "Likes", col = "skyblue", breaks = 30)
hist(df1$eng_comment, main = "Comments", xlab = "Comments", col = "lightgreen", breaks = 30)
hist(df1$eng_share, main = "Shares", xlab = "Shares", col = "lightpink", breaks = 30)

# Log-transformed
hist(df1$log_like, main = "Log(Likes + 1)", xlab = "log_like", col = "skyblue", breaks = 30)
hist(df1$log_comment, main = "Log(Comments + 1)", xlab = "log_comment", col = "lightgreen", breaks = 30)
hist(df1$log_share, main = "Log(Shares + 1)", xlab = "log_share", col = "lightpink", breaks = 30)

par(mfrow = c(1,1))

# Prepare logit-transformed sincerity_pct (handle 0 and 1 with epsilon)
epsilon <- 0.001
df1$sincerity_pct_adj <- ifelse(is.na(df1$sincerity_pct), NA,
                                ifelse(df1$sincerity_pct == 0, epsilon,
                                       ifelse(df1$sincerity_pct == 1, 1 - epsilon, df1$sincerity_pct)))
# Apply logit transformation
df1$logit_sincerity <- log(df1$sincerity_pct_adj / (1 - df1$sincerity_pct_adj))

# Check distributions before and after transformation (histograms)
par(mfrow = c(1,2))
hist(df1$sincerity_pct_adj, main = "Sincerity % (adj)", xlab = "sincerity_pct_adj", col = "lightgray", breaks = 30)
hist(df1$logit_sincerity, main = "Logit(Sincerity)", xlab = "logit_sincerity", col = "lightgray", breaks = 30)
par(mfrow = c(1,1))

# Normality checks: Anderson-Darling (compare raw vs log-transformed)
ad_sincerity_raw <- ad.test(na.omit(df1$sincerity_pct_adj))
ad_sincerity_logit <- ad.test(na.omit(df1$logit_sincerity))
print(ad_sincerity_raw)
print(ad_sincerity_logit)

##### Regression Analysis ######################################################
# Likes as dependent variable
# Model 1: IV = sincerity 
m1_like <- lm(log_like ~ logit_sincerity, data = df1)
summary(m1_like)

# Model 2: IV = content type
m2_like <- lm(log_like ~ photo_post + video_post + album_post +
               link_post + reshare_post , data = df1) #status_post is base
summary(m2_like)

# Model 3: IV = sincerity & content type
m3_like <- lm(log_like ~ logit_sincerity + photo_post + video_post + album_post +
               link_post + reshare_post, data = df1)
summary(m3_like)

# Visualise content type on log_like
ggplot(df1, aes(x = content_type, y = log_like, fill = content_type)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Effect of Content Type on Likes",
       x = "Content Type",
       y = "Log(Likes + 1)") +
  theme_classic() +
  theme(legend.position = "none")


# Visualise marginal effect of sincerity
plot(effect("logit_sincerity", m3_like),
     main = "Marginal Effect of Sincerity on Engagement (Likes)",
     xlab = "Logit(Sincerity)",
     ylab = "Predicted log(Likes + 1)")

# Check Linearity
plot(m3_like$fitted.values, m3_like$residuals)
abline(h = 0, col = "red")
#no clear pattern; satisfied

# Check normality of residuals
hist(m3_like$residuals, breaks = 20, col = "skyblue")
qqnorm(m3_like$residuals)
qqline(m3_like$residuals, col = "red")
#bell-shaped with slight skewness and plot lie quite close to the line; satisfied

# Check homoscedasticity
plot(m3_like$fitted.values, abs(m3_like$residuals))
abline(h = 0, col = "red")
#homoscedasticity; satisfied

# Check independence
library(car)
durbinWatsonTest(m3_like)
#DW stat =  1.731805 (quite far from 2; positive autocorrelation); violated 

# Check Cook's distance
cooksd_m1 <- cooks.distance(m3_like)
plot(cooksd_m1, type = "h",
     main = "Cook's Distance for Model 3",
     ylab = "Cook's Distance")
abline(h = 4 / nrow(df1), col = "red", lty = 2)  

# Identify influential points above threshold
influential_points <- which(cooksd_m1 > (4 / nrow(df1)))
length(influential_points)           # number of influential posts = 285
influential_points                   # indices of influential posts
#few outliers

# Check multicollinearity
vif(m3_like)
#moderate multicollinearity (acceptable); satisfied


#-------------------------------------------------------------------------------
# Comments as dependent variable
# Model 1: IV = sincerity 
m1_comment <- lm(log_comment ~ logit_sincerity, data = df1)
summary(m1_comment)

# Model 2: IV = content type
m2_comment <- lm(log_comment ~ photo_post + video_post + album_post +
                   link_post + reshare_post, data = df1)
summary(m2_comment)

# Model 3: IV = sincerity & content type
m3_comment <- lm(log_comment ~ logit_sincerity + photo_post + video_post + album_post +
                   link_post + reshare_post, data = df1)
summary(m3_comment)

# Visualise content type on log_like
ggplot(df1, aes(x = content_type, y = log_comment, fill = content_type)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Effect of Content Type on Comments",
       x = "Content Type",
       y = "Log(Comments + 1)") +
  theme_classic() +
  theme(legend.position = "none")


# Visualise marginal effect of sincerity
plot(effect("logit_sincerity", m3_comment),
     main = "Marginal Effect of Sincerity on Engagement (Comments)",
     xlab = "Logit(Sincerity)",
     ylab = "Predicted log(Comments + 1)")


#-------------------------------------------------------------------------------
# Shares as dependent variable
# Model 1: IV = sincerity
m1_share <- lm(log_share ~ logit_sincerity, data = df1)
summary(m1_share)

# Model 2: IV = content type
m2_share <- lm(log_share ~ photo_post + video_post + album_post +
                 link_post + reshare_post, data = df1)
summary(m2_share)

# Model 3: IV = sincerity + content type
m3_share <- lm(log_share ~ logit_sincerity + photo_post + video_post + album_post +
                 link_post + reshare_post, data = df1)
summary(m3_share)


# Visualise content type on log_like
ggplot(df1, aes(x = content_type, y = log_share, fill = content_type)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Effect of Content Type on Shares",
       x = "Content Type",
       y = "Log(Shares + 1)") +
  theme_classic() +
  theme(legend.position = "none")


# Visualise marginal effect of sincerity
plot(effect("logit_sincerity", m3_share),
     main = "Marginal Effect of Sincerity on Engagement (Shares)",
     xlab = "Logit(Sincerity)",
     ylab = "Predicted log(Shares + 1)")


################################ END ###########################################

