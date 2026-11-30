# R course for beginners
# Week 6
# assignment by Linor Rubin - 301042024




files_names = list.files(path = "C:/R/stroop_data")
stroop_df = data.frame()

for (i in files_names) {
  temp_data = read.csv(file.path("C:/R/stroop_data/", i))
  stroop_df = rbind(stroop_df, temp_data)
}



#######1
length(stroop_df$subject)
n_distinct(stroop_df$condition)
n_distinct(stroop_df$subject)

table(stroop_df$condition)



rt_NA = mean(is.na(stroop_df$rt))  
print(rt_NA)
mean(rt_NA)*100#### not good

conditions = unique(stroop_df$condition)
for (i in conditions)
{
  temp_df = stroop_df %>% filter(condition == i)
  hist(temp_df$rt, main = i)
}

######ב1

rt_Outliers <- function(vec){
  mean_rt=mean(vec)
  sd_rt  =sd(vec)
  rt_calc = mean_rt+(2*sd_rt)
  new_vec = vec>rt_calc
  return(new_vec)
}




out_rt=rt_Outliers(stroop_df$rt)

table(out_rt)

######ב2

subj = unique(stroop_df$subject)
new_v = c()
for (i in subj){
  
  curr_rt = stroop_df$rt[stroop_df$subject == i]
  new_v = c(new_v,rt_Outliers(curr_rt))
  
}


stroop_df$outliers = new_v


##### ג

for (i in subj){
  
  outliers_sum = sum(stroop_df$outliers[stroop_df$subject == i])
  print(outliers_sum)
}


for (i in conditions)
{
  temp_df = stroop_df %>% filter(condition == i, outliers == FALSE)
  hist(temp_df$rt, main = paste( i , " withot outliers"))
}


