###################################################################################
#EXPLORING THE NN AND COS.SIM RATIOS FOR ALC EMBEDDINGS OF - REGULATION - RISK####
##################################################################################

#Adding 2 periods variable to toks_nostop_feats based on 'Date' 

clean_data_complete$Group <- ifelse(clean_data_complete$Date < as.Date("2022-12-01"), 
                                    "Before_dec2022", "After_dec2022")
docvars(toks_nostop_feats) <- clean_data_complete[, c("Author", "Newspaper", "Period", "Newspaper_Period", "Group")]
head(docvars(toks_nostop_feats))

#Filtering for contexts containing AI related terms
ai_toks <- tokens_context(x = toks_nostop_feats, pattern = c("Artificial Intelligence", "AI", "chatgpt", "artificial-intelligence", "gpt"), window = 10L)
docvars(ai_toks) <- docvars(ai_toks)[, !names(docvars(ai_toks)) %in% "pattern"]
names(docvars(ai_toks))

#Filtering AI contexts for contexts around keywords pertaining to 'risk' and 'regulation'
regulation_toks <- tokens_context(x = ai_toks, pattern = c('regulat*', 'risk*', 'government*', 'legal*', 'law*', 'rule*', 'danger*', 'threat*', 'guideline*', 'framework*'), window = 4L, verbose = TRUE)
head(docvars(regulation_toks))

#Filtering AI contexts for contexts around keywords pertaining to 'risk' 
risk_toks <- tokens_context(x = ai_toks, pattern = c('risk*'), window = 4L, verbose = TRUE)
head(docvars(risk_toks))

#Filtering AI contexts for contexts around keywords pertaining to 'regulation'
regu_toks <- tokens_context(x = ai_toks, pattern = c('regulat*'), window = 4L, verbose = TRUE)
head(docvars(regu_toks))

############################################
#Exploratory Analysis - Regulation + Risk ##
############################################

#Creating embeddings for the contexts according to 'Group' and finding nearest neigbors and cos.sim ratio with reference group "After_dec2022"

nnsratio_regulation_group <-get_nns_ratio(regulation_toks, groups=docvars(regulation_toks, 'Group'), numerator = "After_dec2022", N=20, pre_trained = glove_filtered, candidates = feats, stem = F, transform_matrix = local_transform)
plot_nns_ratio(nnsratio_regulation_group, alpha = 0.05, horizontal = F)
print(nnsratio_regulation_group, n=Inf)

#Creating embeddings for the contexts according to 'Newspaper' and finding nearest neigbors and cos.sim ratio with reference group "Times

nnsratio_regulation_paper<-get_nns_ratio(regulation_toks, groups=docvars(regulation_toks, 'Newspaper'), numerator = "Times", N=20, pre_trained = glove_filtered, candidates = feats, stem = F, transform_matrix = local_transform)
plot_nns_ratio(nnsratio_regulation_paper, alpha = 0.05, horizontal = F)
print(nnsratio_regulation_paper, n=Inf)

################################
#Exploratory Analysis - Risk ##
###############################

#Creating embeddings for the contexts according to 'Group' and finding nearest neigbors and cos.sim ratio with reference group "After_dec2022"

nnsratio_risk_group <-get_nns_ratio(risk_toks, groups=docvars(risk_toks, 'Group'), numerator = "After_dec2022", N=20, pre_trained = glove_filtered, candidates = feats, stem = F, transform_matrix = local_transform)
plot_nns_ratio(nnsratio_risk_group, alpha = 0.05, horizontal = F)
print(nnsratio_risk_group, n=Inf)

#Creating embeddings for the contexts according to 'Newspaper' and finding nearest neigbors and cos.sim ratio with reference group "Times

nnsratio_risk_paper<-get_nns_ratio(risk_toks, groups=docvars(risk_toks, 'Newspaper'), numerator = "Times", N=20, pre_trained = glove_filtered, candidates = feats, stem = F, transform_matrix = local_transform)
plot_nns_ratio(nnsratio_risk_paper, alpha = 0.05, horizontal = F)
print(nnsratio_risk_paper, n=Inf)

######################################
#Exploratory Analysis - Regulation ##
#####################################

#Creating embeddings for the contexts according to 'Group' and finding nearest neigbors and cos.sim ratio with reference group "After_dec2022"


nnsratio_regu_group <-get_nns_ratio(regu_toks, groups=docvars(regu_toks, 'Group'), numerator = "After_dec2022", N=20, pre_trained = glove_filtered, candidates = feats, stem = F, transform_matrix = local_transform)
plot_nns_ratio(nnsratio_regu_group, alpha = 0.05, horizontal = F)
print(nnsratio_regu_group, n=Inf)

#Creating embeddings for the contexts according to 'Newspaper' and finding nearest neigbors and cos.sim ratio with reference group "Times

nnsratio_regu_paper<-get_nns_ratio(regu_toks, groups=docvars(regu_toks, 'Newspaper'), numerator = "Times", N=20, pre_trained = glove_filtered, candidates = feats, stem = F, transform_matrix = local_transform)
plot_nns_ratio(nnsratio_regu_paper, alpha = 0.05, horizontal = F)
print(nnsratio_regu_paper, n=Inf)








