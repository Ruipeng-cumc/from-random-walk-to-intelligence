library(jsonlite)
a=readRDS("study_1000.rds")
d=subset(a$training,model=="Heading")
stopifnot(a$train_epsilon==1,is.null(a$train_temperature),nrow(d)==1000)
# Recreate R's interleaved runif and sample.int(3,1) stream.
actions=function(seed,n){
 set.seed(seed)
 u=as.integer(runif(5*n)*65536)%%4L
 i=2L
 out=integer(n)
 for(j in seq_len(n)){
   while(u[i]==3L)i=i+1L
   out[j]=u[i]
   i=i+2L
 }
 as.raw(out)
}
f=file("turns.bin","wb")
for(i in 1:1000)writeBin(actions(d$action_seed[i],d$steps[i]),f)
close(f)
write_json(list(episodes=d[,c("heading","steps","success","first_entry","unique_ring_positions")],ref=lapply(a$agents,function(z)z$Q)), "reference.json",digits=NA,na="null")
