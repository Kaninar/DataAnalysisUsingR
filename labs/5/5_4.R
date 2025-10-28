sum <- 0
for (i in -60:60)
{
    if (i > 0 && (i %% 6) == 0) {
        sum <- sum + i
    }
}

sum
