#1. Simulating a Population
blood_pressure <- rnorm(1000, mean = 120, sd = 10) ##rnorm() - generate random numbers from a normal distribution

hist(blood_pressure)

mean(blood_pressure)

#2. Sampling From Population
sample <- sample(blood_pressure, 20) #Randomly select 20 people.
mean(sample)

#3. Sampling Distribution & Central Limit Theorem
sample_means <- c()

for( i in 1:100){ #running 100 studies
  sample <- sample(blood_pressure, 100) #100 random patients.
  sample_means[i] <- mean(sample)
}
sample_means
hist(sample_means,
     main="Sampling Distribution of Means",
     xlab="Sample Mean")
mean(sample_means)



#Simulating Clinical Trial Groups

placebo_group <- rnorm(500, mean = 180, sd = 20)
treatment_group <- rnorm(500, mean = 170, sd = 20)
mean(placebo_group)
mean(treatment_group)


#Clinical Trial Sample

placebo_group_sample <- sample(placebo_group, 10)
treatment_group_sample <- sample(treatment_group, 10)
mean(placebo_group_sample)
mean(treatment_group_sample)

#Hypothesis Testing
t.test(placebo_group_sample, treatment_group_sample)$p.value

#Power Simulation - You increase sample size.

sample_size <- 63

p_values <- c()
for(i in 1:100){
  
  placebo_group_sample <- sample(placebo_group, sample_size) + 
    rnorm(sample_size, mean = 0, sd = 3)
  treatment_group_sample <- sample(treatment_group, sample_size)+ 
    rnorm(sample_size, mean = 0, sd = 3)
  mean(placebo_group_sample)
  mean(treatment_group_sample)
  p_values[i] <- t.test(placebo_group_sample, treatment_group_sample)$p.value
  
}

#Final Interpretation
sum(p_values > 0.05)












