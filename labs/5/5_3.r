m <- as.integer(readline(prompt = "m: "))
n <- as.integer(readline(prompt = "n: "))
count <- 0

for (i in m:n)
{
    print(i)
    count <- count + 1
}

count
