# gen_synth_closed_d using real item bank parameters, and combine with synth essays

library(mirt)
library(catR)

args <- commandArgs(TRUE)
if (length(args) != 2L) stop("Usage: Rscript gen_synth_closed.R AUTHORISED_ANCHOR_RDATA NEW_EXTERNAL_DIR")
repo <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
destination <- file.path(normalizePath(dirname(args[2]), mustWork = TRUE), basename(args[2]))
stopifnot(!file.exists(destination), !startsWith(paste0(destination, "/"), paste0(repo, "/")))
load(args[1]) # supplies fitc
# Historical generator drew this vector before fixing a seed.
true_theta <- sort(rnorm(3000, 0, 1))
itemBank <- data.frame(coef(fitc, IRTpar=TRUE, simplify=TRUE)$items)
names(itemBank) = c('a', 'b', 'c', 'd')

resps = data.frame(genPattern(th=true_theta, it=itemBank, seed=1))
names(resps) = itemBank$item
resps$ID = c(1:nrow(resps))
resps$true_theta = true_theta
names(resps) = c(row.names(itemBank), 'ID', 'true_theta')


# sample 2000 resps for train, 1000 for test
set.seed(1)
sampled_IDs <- sample(resps$ID, 2000, replace = FALSE)
resps_train = resps[resps$ID %in% sampled_IDs, ]
resps_test = resps[!resps$ID %in% sampled_IDs, ]


# train fitc_synth model on train set closed items, saving est thetas
fitc_synth = mirt(resps_train[c(row.names(itemBank))], model = 1, technical=list(NCYCLES=3000))
resps_train$theta_hat = c(fscores(fitc_synth, "EAP"))


stopifnot(dir.create(destination, mode = "0700"))
write.csv(resps_train, file.path(destination, "synth_resps_train_d2UPDATED.csv"), row.names = FALSE)
write.csv(resps_test, file.path(destination, "synth_resps_test_d2UPDATED.csv"), row.names = FALSE)
