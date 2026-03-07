#Calculate weighted power spectral density for different marine mammal
#hearing groups based on NMFS 2018 weighting functions
#Anne Simonis 30 Nov 2021
#Updated: hearing groups based on NMFS 2024 weighting functions 


WeightedSpec<-function(f,PSD){

#NMFS 2024 auditory weighting and exposure function parameters
a_lf<-.99
b_lf<-5
f1_lf<-0.168
f2_lf<-26.6
C_lf<-0.12

a_mf<-1.55
b_mf<-5
f1_mf<-1.73
f2_mf<-129
C_mf<-0.32

a_hf<-2.23
b_hf<-5
f1_hf<-5.93
f2_hf<-186
C_hf<-0.91

# #NMFS 2018 auditory weighting and exposure function parameters
# a_lf<-1
# b_lf<-2
# f1_lf<-0.2
# f2_lf<-19
# C_lf<-0.13
# 
# a_mf<-1.6
# b_mf<-2
# f1_mf<-8.8
# f2_mf<-110
# C_mf<-1.2
# 
# a_hf<-1.8
# b_hf<-2
# f1_hf<-12
# f2_hf<-140
# C_hf<-1.36

Weight_lf = C_lf+10*log10(((f/f1_lf)^(2*a_lf))/(((1+(f/f1_lf)^2)^a_lf)*((1+(f/f2_lf)^2)^b_lf)))
Weight_mf = C_mf+10*log10(((f/f1_mf)^(2*a_mf))/(((1+(f/f1_mf)^2)^a_mf)*((1+(f/f2_mf)^2)^b_mf)))
Weight_hf = C_hf+10*log10(((f/f1_hf)^(2*a_hf))/(((1+(f/f1_hf)^2)^a_hf)*((1+(f/f2_hf)^2)^b_hf)))

#Unweighted PSD
PSDdB<-10*log10(PSD) 

#Add the weights
PSDlf<- PSDdB + Weight_lf
PSDmf<- PSDdB + Weight_mf
PSDhf<- PSDdB + Weight_hf

PSDw<-data.frame(PSDlf,PSDmf,PSDhf,PSDdB)

return(PSDw)
}