
Research_students <- c("Richard","Caren","Theresa","Ronald","Emmanuel","Chibwaya")

Research_students

temprature <- c( 31,30,27,29,32,32,31 )

temprature

sqrt (5)
exp(0.152)
log(10)

temprature2 = c( 31,30,27,29,32,32,31 )
temprature2

2L
1:10
T
F
 mean(temprature2)
class(Research_students)

# Introduction to R objects
v <- c(10, 5, 25, 23, 7, 15, 73, 33, 3 )
v


length(v)


v[2]
Research_students[5]

v[3:9]

v[c(1,4,9)]

temprature2[temprature2 > 30]
#temprature2[temprature x >= 27 & x <= 31 ]
temprature2[between(temprature2, 27, 31)]
length(temprature2)
temprature2[-1]


#Matrices
 ID <- 1:9
 HEIGHT <- c(165, 160, 162, 164, 180, 175, 179, 152)
 m1 <-cbind(ID, HEIGHT)
 m1
 
 help ("matrix")
 
 m2 <- matrix(c(1, 165, 2, 169, 3, 162, 4, 184, 5,189, 6, 175, 7, 172, 8, 179, 9,152),
              ncol = 2,
              byrow = TRUE
              )

colnames(m2) <- c("ID", "Height")
m2
 
#Matrix indexing  uses objects 
# matrix [roman, catholic]

m2[1,]
m2[9,]
m2[6, 2]
m2[, "Height"]
m2[]

df <- data_frame(
  Country = c ("Zambia", "UK", "Brazil", "France", "Morocco", "Japan", "Mexico", "Denmark", "New Zealand", "Nigeria"),
  Mean_temperature = c(32, 8, 45, 24, 95, 10, 70, 17, 10, 11.2)
  
)
df

class(df)
str(df)
dim(df)
names(df)

df[1,]  
df[,1]  
df$Country
df[1:3, "Country"]
df

df[
  1:3, 
  c("Country", "Mean_temperature")
]


#Lists

#indexing

# C `onditions
df

# AND temperaure betweeen 10 and 20

df[df$Mean_temperature >= 10 & df$Mean_temperature <= 20,]


#OR temperature < 10 or > 25

df[df$Mean_temperature < 10 | df$Mean_temperature > 25,]

#Match several countries


df[df$Country %in% c(UK, Brazil, Nigera), ]


# mean temperature among values . 20

mean(df$Mean_temperature[df$Mean_temperature > 20])

  

  
 
  