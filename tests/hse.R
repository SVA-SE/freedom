library(freedom)

## Tolerance of the agreement between observed and expected
tol <- 1e-7

## Expect the Herd sensitivity to be 1 if you test all animals with a
## perfect test.
stopifnot(hse(1, 100, 100, 1, 0.05)$HSe == 1)
stopifnot(hse(1, 100, 100, 1, 0.05)$method == "finite")

## Expect the infinite method to be used with a smal fraction tested
stopifnot(hse(1, 1, 100, 1, 0.05)$method == "infinite")

## And the opposite
stopifnot(hse(1, 90, 100, 1, 0.05)$method == "finite")

## Makesure we get an error when oversampling
res <- tools::assertError(hse(1, 100, 90, 0.9, dp = 0.1))
problem <- 1
ex <- paste("Greater than 100% of animals cannot be tested.",
            "This occurs in the following ids:",
            paste(problem, collapse = ", "),
            "To ignore this and default to infinite population",
            "for these herds, set force = TRUE", sep = "\n")
ob <- length(grep(ex, res[[1]]$message)) == 1L
stopifnot(ob)

## and allow the same with force
hse(1, 100, 90, 0.9, dp = 0.1, force = TRUE)

## finite with multiple dps an Se
ob <- nrow(hse(c(1, 2, 3),
               c(10, 10, 10),
               c(20, 20, 20),
               c(0.8, 0.7, 0.8),
               c(0.1))) == 3L
stopifnot(ob)

ob <- nrow(hse(c(1, 2, 3),
               c(10, 10, 10),
               c(20, 20, 20),
               c(0.8),
               c(0.1, 0.4, 0.3))) == 3L
stopifnot(ob)

ob <- nrow(hse(c(1, 2, 3),
               c(2, 2, 2),
               c(50, 50, 50),
               c(0.8, 0.7, 0.8),
               c(0.1))) == 3L
stopifnot(ob)

ob <- nrow(hse(c(1, 2, 3),
               c(2, 2, 2),
               c(50, 50, 50),
               c(0.8),
               c(0.1, 0.4, 0.3))) == 3L
stopifnot(ob)

## A herd with URG on both sides of the threshold is still one herd. The
## method is chosen from the herd's own ratio, (30 + 2) / (50 + 50) = 0.32,
## so both URG go into the finite calculation and are multiplied together.
ob <- hse(c("A", "A"), c(30, 2), c(50, 50), 0.6, 0.1)
stopifnot(nrow(ob) == 1L)
stopifnot(ob$id == "A")
stopifnot(ob$method == "finite")
stopifnot(abs(ob$HSe - (1 - (1 - 30 * 0.6 / 50) ^ (0.1 * 50) *
                            (1 - 2 * 0.6 / 50) ^ (0.1 * 50))) < tol)

## A herd whose ratio is under the threshold stays on the infinite method
## for all of its URG, even the one that is over the threshold on its own.
ob <- hse(c("A", "A"), c(9, 1), c(500, 2), 0.6, 0.1)
stopifnot(nrow(ob) == 1L)
stopifnot(ob$method == "infinite")

## A herd holding an oversampled URG keeps using the infinite method
ob <- hse(c("A", "A"), c(60, 5), c(50, 50), 0.6, 0.1, force = TRUE)
stopifnot(nrow(ob) == 1L)
stopifnot(ob$method == "infinite")
