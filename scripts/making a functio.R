

#make a function 
#area of a circle  (pi*r^2)
area_circle <- function(r){area = pi*(r^2)
return(area)}
area_circle(2)

circle1 <- c(radius = 1,
              circumference = 2*pi*1,
              area = pi*1^2)
circle6 <- c(radius = 6,
             circumference = 2*pi*6,
             area= pi*6^2)
circle1

area_circum_formula <- function(radius){
  circumference = 2*pi*radius
  area = pi*radius^2
  
  return(c(radius = radius, 
           circumference = circumference,
           area=area))
}

area_circum_formula(6)
area_circum_formula(c(1,2,3))

percent1 <- function(num, deno){
  100*num/deno
}

percent1(10, 100)

percent2 <- function(num, deno){
  paste0(num,
         " (",
         round(100*num/deno,1),
         "%)")
}
  
percent2(10,100)
  
percent2 <- function(num, deno){
  if_else(
    is.na(deno)| deno == 0,
    paste0(num, "(NA)"),
  paste0(num,
         " (",
         round(100*num/deno,1),
         "%)")
  )
  
  percent2(10,0)
  percen
  
  
  
  
  