context("[Quality Control] DoE Analysis")

# Basic tests

## Factorial designs

### Two factors full factorial (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("A", "B")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = c("A", "B"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/2level2facFull.csv", options)

test_that("1.1 Two factors full factorial ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(53.6626325023352, 160.987897507006, 3, "", "", "Model", 74.345641630763,
                                      148.691283261526, 2, "", "", "<unicode> Linear terms", 62.0097134571341,
                                      62.0097134571341, 1, "", "", "<unicode> <unicode> A", 86.6815698043919,
                                      86.6815698043919, 1, "", "", "<unicode> <unicode> B", 12.2966142454797,
                                      12.2966142454797, 1, "", "", "<unicode> Interaction terms",
                                      12.2966142454797, 12.2966142454797, 1, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      0, 0, 0, "", "", "Error", "", 160.987897507006, 3, "", "", "Total"
                                 ))
})

test_that("1.2 Two factors full factorial Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 99.3133959225, "", "", "", "(Intercept)", "", "",
                                      "A", 3.93731232750001, 7.87462465500001, "", "", "A", "", 1,
                                      "B", 4.6551468775, 9.31029375499999, "", "", "B", "", 1,
                                      "AB", -1.7533264275, -3.50665285500001, "", "", "A<unicode>B",
                                      "", 1))
})

test_that("1.3 Two factors full factorial Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 99.31 + 3.94 A + 4.66 B - 1.75 AB"))
})

test_that("1.4 Two factors full factorial Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", "", 1, ""))
})

### Five factors full factorial (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("A", "B", "C", "D", "E")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = "D"),
  list(components = "E"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("A", "D")),
  list(components = c("A", "E")),
  list(components = c("B", "C")),
  list(components = c("B", "D")),
  list(components = c("B", "E")),
  list(components = c("C", "D")),
  list(components = c("C", "E")),
  list(components = c("D", "E"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/2level5facFull.csv", options)


test_that("2.1 Five factors full factorial ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(118.542221893211, 1778.13332839817, 15, 2.63173059967985, 0.0318832484215916,
                                      "Model", 181.259263350419, 906.296316752094, 5, 4.02409826824787,
                                      0.014823105297933, "<unicode> Linear terms", 162.13896103187,
                                      162.13896103187, 1, 3.59961251217536, 0.0759912026029758, "<unicode> <unicode> A",
                                      243.097271810399, 243.097271810399, 1, 5.39695071261994, 0.0336761387549081,
                                      "<unicode> <unicode> B", 0.437571792073527, 0.437571792073527,
                                      1, 0.0097144380826103, 0.922710410988326, "<unicode> <unicode> C",
                                      64.4409045780405, 64.4409045780405, 1, 1.43063878625335, 0.249085400175541,
                                      "<unicode> <unicode> D", 436.181607539712, 436.181607539712,
                                      1, 9.6835748921081, 0.00671125493403692, "<unicode> <unicode> E",
                                      87.183701164607, 871.83701164607, 10, 1.93554676539584, 0.115224763791522,
                                      "<unicode> Interaction terms", 67.4016021614681, 67.4016021614681,
                                      1, 1.49636860219795, 0.238942285824101, "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      47.6509408633182, 47.6509408633182, 1, 1.05788838078723, 0.318996088964146,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>C", 18.5769765311749,
                                      18.5769765311749, 1, 0.412423496082852, 0.529836840772662, "<unicode> <unicode> A<unicode><unicode><unicode>D",
                                      59.1507367552761, 59.1507367552761, 1, 1.31319289807729, 0.268668089382453,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>E", 134.516684996498,
                                      134.516684996498, 1, 2.98637624990437, 0.103214709350105, "<unicode> <unicode> B<unicode><unicode><unicode>C",
                                      84.5899429388888, 84.5899429388888, 1, 1.8779632919146, 0.189487611022758,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>D", 1.79916468907356,
                                      1.79916468907356, 1, 0.0399428717504877, 0.844110325478546,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>E", 51.6884900877185,
                                      51.6884900877185, 1, 1.14752515047036, 0.299961265674163, "<unicode> <unicode> C<unicode><unicode><unicode>D",
                                      210.572179125343, 210.572179125343, 1, 4.67486806299832, 0.0461007806065772,
                                      "<unicode> <unicode> C<unicode><unicode><unicode>E", 195.890293497311,
                                      195.890293497311, 1, 4.34891864977489, 0.0534069008645126, "<unicode> <unicode> D<unicode><unicode><unicode>E",
                                      45.0434485610464, 720.695176976742, 16, "", "", "Error", "",
                                      2498.82850537491, 31, "", "", "Total"))
})

test_that("2.2 Five factors full factorial Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 101.699596592187, "", 9.7648722242665e-23, 1.18642646950104,
                                      "(Intercept)", 85.71925796207, "", "A", 2.25096480031251, 4.50192960062502,
                                      0.0759912026029757, 1.18642646950104, "A", 1.89726448134554,
                                      1, "B", -2.75622744781249, -5.51245489562499, 0.0336761387549081,
                                      1.18642646950104, "B", -2.32313381289583, 1, "C", 0.116936386562506,
                                      0.233872773125013, 0.922710410988331, 1.18642646950104, "C",
                                      0.0985618490218655, 1, "D", 1.41907655468751, 2.83815310937502,
                                      0.249085400175541, 1.18642646950104, "D", 1.19609313443952,
                                      1, "E", -3.69197443593749, -7.38394887187498, 0.00671125493403696,
                                      1.18642646950104, "E", -3.11184429110907, 1, "AB", 1.45130977656249,
                                      2.90261955312499, 0.2389422858241, 1.18642646950104, "A<unicode>B",
                                      1.22326146109405, 1, "AC", 1.22028353343749, 2.44056706687498,
                                      0.318996088964146, 1.18642646950104, "A<unicode>C", 1.02853700992586,
                                      1, "AD", -0.761925532187506, -1.52385106437501, 0.529836840772662,
                                      1.18642646950104, "A<unicode>D", -0.6422020679528, 1, "AE",
                                      -1.35958101031251, -2.71916202062502, 0.268668089382452, 1.18642646950104,
                                      "A<unicode>E", -1.14594628935099, 1, "BC", -2.05027959218751,
                                      -4.10055918437501, 0.103214709350105, 1.18642646950104, "B<unicode>C",
                                      -1.72811349450908, 1, "BD", 1.6258646059375, 3.25172921187499,
                                      0.189487611022757, 1.18642646950104, "B<unicode>D", 1.37038800779729,
                                      1, "BE", -0.237115787187507, -0.474231574375015, 0.844110325478542,
                                      1.18642646950104, "B<unicode>E", -0.199857128345449, 1, "CD",
                                      1.27093088531249, 2.54186177062499, 0.299961265674163, 1.18642646950104,
                                      "C<unicode>D", 1.07122600345135, 1, "CE", -2.5652252528125,
                                      -5.13045050562501, 0.0461007806065773, 1.18642646950104, "C<unicode>E",
                                      -2.16214432057583, 1, "DE", 2.4741810103125, 4.94836202062499,
                                      0.0534069008645126, 1.18642646950104, "D<unicode>E", 2.08540611147443,
                                      1))
})

test_that("2.3 Five factors full factorial Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 101.7 + 2.25 A - 2.76 B + 0.12 C + 1.42 D - 3.69 E + 1.45 AB + 1.22 AC - 0.76 AD - 1.36 AE - 2.05 BC + 1.63 BD - 0.24 BE + 1.27 CD - 2.57 CE + 2.47 DE"
                                 ))
})

test_that("2.4 Five factors full factorial Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.441199385076272, 0, 0.711586779394205, 6.71144161570719))
})

### Five factors full factorial with covariates (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("A", "B", "C", "D", "E")
options$covariates <- "Covariate"
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = "D"),
  list(components = "E"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("A", "D")),
  list(components = c("A", "E")),
  list(components = c("B", "C")),
  list(components = c("B", "D")),
  list(components = c("B", "E")),
  list(components = c("C", "D")),
  list(components = c("C", "E")),
  list(components = c("D", "E"))
)
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/2level5facFullCovariate.csv", options)

test_that("3.1 Five factors full factorial with covariates ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(111.807904590882, 1788.92647345411, 16, 2.36246480986316, 0.0518145188625504,
                                      "Model", 10.793145055947, 10.793145055947, 1, 0.228055659174769,
                                      0.639853403417295, "<unicode> Covariates", 10.7931450559471,
                                      10.7931450559471, 1, 0.228055659174771, 0.639853403417293, "<unicode> <unicode> Covariate",
                                      182.891766427154, 914.458832135772, 5, 3.86444378667929, 0.018894887783111,
                                      "<unicode> Linear terms", 141.030657480367, 141.030657480367,
                                      1, 2.97993211328283, 0.104834657354436, "<unicode> <unicode> A",
                                      247.027120947493, 247.027120947493, 1, 5.21960305450401, 0.0373144413753068,
                                      "<unicode> <unicode> B", 0.0101186920035161, 0.0101186920035161,
                                      1, 0.000213804684629606, 0.988526411897268, "<unicode> <unicode> C",
                                      74.9247545321396, 74.9247545321396, 1, 1.58313579542971, 0.227543055508508,
                                      "<unicode> <unicode> D", 418.117638546344, 418.117638546344,
                                      1, 8.8346902758195, 0.00949269699438965, "<unicode> <unicode> E",
                                      87.7870411603743, 877.870411603743, 10, 1.85491174584007, 0.135438049797822,
                                      "<unicode> Interaction terms", 78.0592348587656, 78.0592348587656,
                                      1, 1.64936634948542, 0.218527053935102, "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      49.406764069753, 49.406764069753, 1, 1.0439489221366, 0.323101766517526,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>C", 15.9960197378871,
                                      15.9960197378871, 1, 0.337990716013441, 0.569625231928613, "<unicode> <unicode> A<unicode><unicode><unicode>D",
                                      68.404454566491, 68.404454566491, 1, 1.44536396905516, 0.247909307290874,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>E", 110.976222237363,
                                      110.976222237363, 1, 2.34489163111195, 0.146509749204623, "<unicode> <unicode> B<unicode><unicode><unicode>C",
                                      84.3268156217385, 84.3268156217385, 1, 1.78179830096219, 0.201836398006106,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>D", 3.87968368382451,
                                      3.87968368382451, 1, 0.0819764596248692, 0.77855316699243, "<unicode> <unicode> B<unicode><unicode><unicode>E",
                                      34.4857874083677, 34.4857874083677, 1, 0.728673518127401, 0.406739278085949,
                                      "<unicode> <unicode> C<unicode><unicode><unicode>D", 201.73385056334,
                                      201.73385056334, 1, 4.26257092159967, 0.0566992364049146, "<unicode> <unicode> C<unicode><unicode><unicode>E",
                                      201.328537676563, 201.328537676563, 1, 4.25400679158132, 0.0569197989649348,
                                      "<unicode> <unicode> D<unicode><unicode><unicode>E", 47.326802128053,
                                      709.902031920795, 15, "", "", "Error", "", 2498.82850537491,
                                      31, "", "", "Total"))
})

test_that("3.2 Five factors full factorial with covariates Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 109.731825415679, "", 9.90816291567143e-06, 16.8635074468689,
                                  "(Intercept)", 6.50705825946392, "", "A", 2.13840267682821,
                                  4.27680535365642, 0.104834657354436, 1.23875752075877, "A",
                                  1.72624798719154, 1.03756527040855, "B", -2.98338174503944,
                                  -5.96676349007888, 0.0373144413753065, 1.30584036708283, "B",
                                  -2.2846450609458, 1.1529832484784, "C", -0.0182577225440942,
                                  -0.0365154450881883, 0.98852641189724, 1.24864215989919, "C",
                                  -0.014622061572523, 1.05418979411064, "D", 1.70149654086625,
                                  3.4029930817325, 0.227543055508507, 1.35229669371421, "D", 1.25822724315988,
                                  1.23647913020274, "E", -3.63318781224342, -7.26637562448684,
                                  0.0094926969943897, 1.22234045141578, "E", -2.97232068858989,
                                  1.01024610967775, "COV1", -0.170265654150517, "", 0.639853403417289,
                                  0.356538657135893, "Covariate", -0.477551734553207, 1.97797930981596,
                                  "AB", 1.71225939719856, 3.42451879439712, 0.218527053935101,
                                  1.33324816148842, "A<unicode>B", 1.28427658605358, 1.20189023060731,
                                  "AC", 1.24356000989087, 2.48712001978175, 0.323101766517528,
                                  1.21710241047352, "A<unicode>C", 1.02173818668805, 1.00160633617957,
                                  "AD", -0.7098549031372, -1.4197098062744, 0.569625231928613,
                                  1.22100432101365, "A<unicode>D", -0.581369689623943, 1.00803873316447,
                                  "AE", -1.510844791645, -3.02168958329001, 0.247909307290872,
                                  1.2566989137569, "A<unicode>E", -1.20223290965402, 1.06783781794656,
                                  "BC", -1.9133327168253, -3.82666543365061, 0.146509749204623,
                                  1.24947942604136, "B<unicode>C", -1.53130389900632, 1.05560402369987,
                                  "BD", 1.6233491385151, 3.2466982770302, 0.201836398006105, 1.21613745615216,
                                  "B<unicode>D", 1.3348401780596, 1.00001876028185, "BE", -0.355336376717944,
                                  -0.710672753435889, 0.778553166992427, 1.24106660753279, "B<unicode>E",
                                  -0.286315315037235, 1.041436990509, "CD", 1.08825673873087,
                                  2.17651347746173, 0.406739278085951, 1.27486697751332, "C<unicode>D",
                                  0.853623756773084, 1.09893640797035, "CE", -2.51881683426932,
                                  -5.03763366853864, 0.0566992364049144, 1.22000266183344, "C<unicode>E",
                                  -2.06459945790937, 1.00638550872952, "DE", 2.51425344501745,
                                  5.02850689003489, 0.0569197989649348, 1.21901756761415, "D<unicode>E",
                                  2.06252437357267, 1.00476094784935))
})

test_that("3.3 Five factors full factorial with covariates Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 109.73 + 2.14 A - 2.98 B - 0.02 C + 1.7 D - 3.63 E - 0.17 COV1 + 1.71 AB + 1.24 AC - 0.71 AD - 1.51 AE - 1.91 BC + 1.62 BD - 0.36 BE + 1.09 CD - 2.52 CE + 2.51 DE"
                                 ))
})

test_that("3.4 Five factors full factorial with covariates Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.41287252694057, 0, 0.715906061422857, 6.87944780691394))
})

### Five factors fractional factorial (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("A", "B", "C", "D", "E")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = "D"),
  list(components = "E"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("A", "D")),
  list(components = c("A", "E")),
  list(components = c("B", "C")),
  list(components = c("B", "D")),
  list(components = c("B", "E")),
  list(components = c("C", "D")),
  list(components = c("C", "E")),
  list(components = c("D", "E"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/2level5facPart.csv", options)

test_that("4.1 Five factors fractional factorial ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(80.1546981866672, 561.08288730667, 7, "", "", "Model", 84.9372995504556,
                                      424.686497752278, 5, "", "", "<unicode> Linear terms", 50.7650166276942,
                                      50.7650166276942, 1, "", "", "<unicode> <unicode> A", 26.1413998561852,
                                      26.1413998561852, 1, "", "", "<unicode> <unicode> B", 73.6306217983596,
                                      73.6306217983596, 1, "", "", "<unicode> <unicode> C", 57.9093886693108,
                                      57.9093886693108, 1, "", "", "<unicode> <unicode> D", 216.240070800728,
                                      216.240070800728, 1, "", "", "<unicode> <unicode> E", 68.1981947771963,
                                      136.396389554393, 2, "", "", "<unicode> Interaction terms",
                                      77.6251988684635, 77.6251988684635, 1, "", "", "<unicode> <unicode> B<unicode><unicode><unicode>C",
                                      58.7711906859291, 58.7711906859291, 1, "", "", "<unicode> <unicode> B<unicode><unicode><unicode>E",
                                      0, 0, 0, "", "", "Error", "", 561.08288730667, 7, "", "", "Total"
                                 ))
})

test_that("4.2 Five factors fractional factorial Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 102.53699416875, "", "", "", "(Intercept)", "",
                                      "", "A", -2.51905281375, -5.03810562749999, "", "", "A", "",
                                      1, "B", -1.80767114875, -3.6153422975, "", "", "B", "",
                                      1, "C", -3.03378109375, -6.0675621875, "", "", "C", "",
                                      1, "D", 2.69047831875, 5.3809566375, "", "", "D", "", 1,
                                      "E", 5.19903922375, 10.3980784475, "", "", "E", "", 1, "BC",
                                      3.11498793874999, 6.22997587749999, "", "", "B<unicode>C", "",
                                      1, "BE", 2.71042410625, 5.42084821250001, "", "", "B<unicode>E",
                                      "", 1))
})

test_that("4.3 Five factors fractional factorial Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 102.54 - 2.52 A - 1.81 B - 3.03 C + 2.69 D + 5.2 E + 3.11 BC + 2.71 BE"
                                 ))
})

test_that("4.4 Five factors fractional factorial Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", "", 1, ""))
})

### Nine factors highest factorial ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("A", "B", "C", "D", "E", "F", "G", "H", "J")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = "D"),
  list(components = "E"),
  list(components = "F"),
  list(components = "G"),
  list(components = "H"),
  list(components = "J"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("A", "D")),
  list(components = c("A", "E")),
  list(components = c("A", "F")),
  list(components = c("A", "G")),
  list(components = c("A", "H")),
  list(components = c("A", "J")),
  list(components = c("B", "C")),
  list(components = c("B", "D")),
  list(components = c("B", "E")),
  list(components = c("B", "F")),
  list(components = c("B", "G")),
  list(components = c("B", "H")),
  list(components = c("B", "J")),
  list(components = c("C", "D")),
  list(components = c("C", "E")),
  list(components = c("C", "F")),
  list(components = c("C", "G")),
  list(components = c("C", "H")),
  list(components = c("C", "J")),
  list(components = c("D", "E")),
  list(components = c("D", "F")),
  list(components = c("D", "G")),
  list(components = c("D", "H")),
  list(components = c("D", "J")),
  list(components = c("E", "F")),
  list(components = c("E", "G")),
  list(components = c("E", "H")),
  list(components = c("E", "J")),
  list(components = c("F", "G")),
  list(components = c("F", "H")),
  list(components = c("F", "J")),
  list(components = c("G", "H")),
  list(components = c("G", "J")),
  list(components = c("H", "J"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/2level9facFull.csv", options)

test_that("5.1 Nine factors highest factorial ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(75.5535356760648, 3399.90910542292, 45, 0.602413101972686, 0.967387168558947,
                                      "Model", 116.161269887467, 1045.45142898721, 9, 0.92619187567901,
                                      0.507062818053137, "<unicode> Linear terms", 30.8204833710261,
                                      30.8204833710261, 1, 0.245741815067951, 0.621415495032237, "<unicode> <unicode> A",
                                      4.96595226817408, 4.96595226817408, 1, 0.039595164982686, 0.842766776754448,
                                      "<unicode> <unicode> B", 55.5556881194261, 55.5556881194261,
                                      1, 0.442963709279498, 0.507563306486719, "<unicode> <unicode> C",
                                      354.524564444884, 354.524564444884, 1, 2.82674054472366, 0.0965115801168661,
                                      "<unicode> <unicode> D", 9.75443046735563, 9.75443046735563,
                                      1, 0.077775271047681, 0.781037368149799, "<unicode> <unicode> E",
                                      101.788197823913, 101.788197823913, 1, 0.811590661464415, 0.370288714827774,
                                      "<unicode> <unicode> F", 16.9830667330298, 16.9830667330298,
                                      1, 0.135411557117832, 0.713834030384068, "<unicode> <unicode> G",
                                      57.4807438322387, 57.4807438322387, 1, 0.458312809398356, 0.500318955258729,
                                      "<unicode> <unicode> H", 413.578301927173, 413.578301927173,
                                      1, 3.29759534802913, 0.0730363575287115, "<unicode> <unicode> J",
                                      65.4016021232131, 2354.45767643567, 36, 0.521468408546096, 0.984155047151561,
                                      "<unicode> Interaction terms", 9.32952478999323, 9.32952478999323,
                                      1, 0.0743873588228561, 0.785738397452057, "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      89.8767841531353, 89.8767841531353, 1, 0.716617056402989, 0.399719587411985,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>C", 3.30384365240207,
                                      3.30384365240207, 1, 0.0263426282472021, 0.871465653397687,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>D", 93.7580820583753,
                                      93.7580820583753, 1, 0.747563916663778, 0.38977092292774, "<unicode> <unicode> A<unicode><unicode><unicode>E",
                                      2.39883481785182, 2.39883481785182, 1, 0.0191266962004003, 0.890342941728586,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>F", 21.3054337592348,
                                      21.3054337592348, 1, 0.16987520603672, 0.681298243583708, "<unicode> <unicode> A<unicode><unicode><unicode>G",
                                      12.0575085574474, 12.0575085574474, 1, 0.0961384674741987, 0.757300428570357,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>H", 12.2344995710173,
                                      12.2344995710173, 1, 0.0975496748326881, 0.755583033929782,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>J", 10.4978399080392,
                                      10.4978399080392, 1, 0.0837027181643594, 0.773071152537467,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>C", 30.6076244702708,
                                      30.6076244702708, 1, 0.244044621289539, 0.622620763165018, "<unicode> <unicode> B<unicode><unicode><unicode>D",
                                      11.1894201996074, 11.1894201996074, 1, 0.0892169144885797, 0.765930691875554,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>E", 374.067255529071,
                                      374.067255529071, 1, 2.98256082568834, 0.0879312888335773, "<unicode> <unicode> B<unicode><unicode><unicode>F",
                                      409.675212987153, 409.675212987153, 1, 3.26647474070621, 0.0743768268842424,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>G", 2.62960706148078,
                                      2.62960706148078, 1, 0.0209667189324901, 0.885224968044368,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>H", 73.2168714282507,
                                      73.2168714282507, 1, 0.58378211210307, 0.447026664986005, "<unicode> <unicode> B<unicode><unicode><unicode>J",
                                      44.9261072677291, 44.9261072677291, 1, 0.358210577394383, 0.551151429297806,
                                      "<unicode> <unicode> C<unicode><unicode><unicode>D", 112.128221749561,
                                      112.128221749561, 1, 0.894035061078327, 0.347164081950862, "<unicode> <unicode> C<unicode><unicode><unicode>E",
                                      38.3039240158414, 38.3039240158414, 1, 0.305409739962959, 0.582014077789976,
                                      "<unicode> <unicode> C<unicode><unicode><unicode>F", 15.5338549516,
                                      15.5338549516, 1, 0.123856516617682, 0.72579167055046, "<unicode> <unicode> C<unicode><unicode><unicode>G",
                                      114.694808045684, 114.694808045684, 1, 0.914499294794102, 0.341734325116039,
                                      "<unicode> <unicode> C<unicode><unicode><unicode>H", 13.0063127731282,
                                      13.0063127731282, 1, 0.103703594448318, 0.74824918322858, "<unicode> <unicode> C<unicode><unicode><unicode>J",
                                      3.15071025244288, 3.15071025244288, 1, 0.0251216454611607, 0.874454019681298,
                                      "<unicode> <unicode> D<unicode><unicode><unicode>E", 52.3254569274613,
                                      52.3254569274613, 1, 0.417208017305219, 0.520137023544091, "<unicode> <unicode> D<unicode><unicode><unicode>F",
                                      10.5218911236825, 10.5218911236825, 1, 0.0838944863892647, 0.77281860960123,
                                      "<unicode> <unicode> D<unicode><unicode><unicode>G", 50.2470011968016,
                                      50.2470011968016, 1, 0.400635808568517, 0.528522353503045, "<unicode> <unicode> D<unicode><unicode><unicode>H",
                                      0.0801623713050503, 0.0801623713050503, 1, 0.000639160858949186,
                                      0.979891749560344, "<unicode> <unicode> D<unicode><unicode><unicode>J",
                                      60.9726212121022, 60.9726212121022, 1, 0.486154692181061, 0.48761979996699,
                                      "<unicode> <unicode> E<unicode><unicode><unicode>F", 66.8500537309446,
                                      66.8500537309446, 1, 0.53301738793221, 0.467421683226517, "<unicode> <unicode> E<unicode><unicode><unicode>G",
                                      32.3136561311949, 32.3136561311949, 1, 0.257647370859424, 0.613103632224309,
                                      "<unicode> <unicode> E<unicode><unicode><unicode>H", 7.63092299646814,
                                      7.63092299646814, 1, 0.0608438500208189, 0.805783607203107,
                                      "<unicode> <unicode> E<unicode><unicode><unicode>J", 138.431956921864,
                                      138.431956921864, 1, 1.10376336243213, 0.296528087166271, "<unicode> <unicode> F<unicode><unicode><unicode>G",
                                      28.2072330589035, 28.2072330589035, 1, 0.22490551385888, 0.636587754513344,
                                      "<unicode> <unicode> F<unicode><unicode><unicode>H", 135.647572134721,
                                      135.647572134721, 1, 1.08156254996586, 0.301405028207973, "<unicode> <unicode> F<unicode><unicode><unicode>J",
                                      242.50706773453, 242.50706773453, 1, 1.93358833067212, 0.168128897239097,
                                      "<unicode> <unicode> G<unicode><unicode><unicode>H", 30.75253213426,
                                      30.75253213426, 1, 0.245200017586777, 0.621799688777868, "<unicode> <unicode> G<unicode><unicode><unicode>J",
                                      0.0772667621222354, 0.0772667621222354, 1, 0.00061607321792337,
                                      0.980258186002336, "<unicode> <unicode> H<unicode><unicode><unicode>J",
                                      125.418148158887, 10284.2881490287, 82, "", "", "Error", "",
                                      13684.1972544516, 127, "", "", "Total"))
})

test_that("5.2 Nine factors highest factorial Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 101.837859991875, "", 1.83191023845293e-88, 0.989863264542786,
                                      "(Intercept)", 102.880734784024, "", "A", 0.490698508593758,
                                      0.981397017187515, 0.621415495032238, 0.989863264542786, "A",
                                      0.495723526845306, 1, "B", 0.196968276874991, 0.393936553749982,
                                      0.842766776754461, 0.989863264542786, "B", 0.198985338612369,
                                      1, "C", -0.658808631875008, -1.31761726375002, 0.507563306486717,
                                      0.989863264542786, "C", -0.6655551887556, 1, "D", -1.66424852703124,
                                      -3.32849705406248, 0.096511580116866, 0.989863264542786, "D",
                                      -1.68129133249525, 1, "E", -0.276055226406257, -0.552110452812514,
                                      0.781037368149807, 0.989863264542786, "E", -0.278882181301845,
                                      1, "F", 0.891751252031259, 1.78350250406252, 0.370288714827774,
                                      0.989863264542786, "F", 0.900883267390629, 1, "G", -0.364252946249994,
                                      -0.728505892499988, 0.713834030384062, 0.989863264542786, "G",
                                      -0.367983093521751, 1, "H", 0.670125593593742, 1.34025118718748,
                                      0.500318955258728, 0.989863264542786, "H", 0.676988042286094,
                                      1, "J", 1.79752064906249, 3.59504129812498, 0.0730363575287111,
                                      0.989863264542786, "J", 1.81592823317144, 1, "AB", -0.269975762656241,
                                      -0.539951525312482, 0.785738397452062, 0.989863264542786, "A<unicode>B",
                                      -0.272740460553349, 1, "AC", 0.837951297031258, 1.67590259406252,
                                      0.399719587411985, 0.989863264542786, "A<unicode>C", 0.846532371739551,
                                      1, "AD", -0.160658888750007, -0.321317777500014, 0.871465653397697,
                                      0.989863264542786, "A<unicode>D", -0.162304122705488, 1, "AE",
                                      0.855853384687508, 1.71170676937502, 0.389770922927737, 0.989863264542786,
                                      "A<unicode>E", 0.86461778646046, 1, "AF", 0.136897395937491,
                                      0.273794791874982, 0.89034294172859, 0.989863264542786, "A<unicode>F",
                                      0.138299299348909, 1, "AG", -0.407981251093758, -0.815962502187516,
                                      0.681298243583702, 0.989863264542786, "A<unicode>G", -0.412159199869088,
                                      1, "AH", 0.306919021250009, 0.613838042500018, 0.75730042857035,
                                      0.989863264542786, "A<unicode>H", 0.31006203810561, 1, "AJ",
                                      0.309163432343758, 0.618326864687516, 0.75558303392978, 0.989863264542786,
                                      "A<unicode>J", 0.31232943318344, 1, "BC", -0.286381518750009,
                                      -0.572763037500017, 0.773071152537459, 0.989863264542786, "B<unicode>C",
                                      -0.289314220466892, 1, "BD", -0.489001090156241, -0.978002180312482,
                                      0.622620763165017, 0.989863264542786, "B<unicode>D", -0.494008725924493,
                                      1, "BE", 0.295664244218742, 0.591328488437484, 0.765930691875545,
                                      0.989863264542786, "B<unicode>E", 0.298692006067432, 1, "BF",
                                      -1.70950297859374, -3.41900595718748, 0.0879312888335769, 0.989863264542786,
                                      "B<unicode>F", -1.72700921412954, 1, "BG", 1.78901861406251,
                                      3.57803722812501, 0.0743768268842421, 0.989863264542786, "B<unicode>G",
                                      1.80733913273249, 1, "BH", 0.143331103281242, 0.286662206562485,
                                      0.885224968044369, 0.989863264542786, "B<unicode>H", 0.144798891337226,
                                      1, "BJ", -0.756311316875008, -1.51262263375002, 0.447026664986005,
                                      0.989863264542786, "B<unicode>J", -0.764056354010011, 1, "CD",
                                      -0.592440050156239, -1.18488010031248, 0.551151429297809, 0.989863264542786,
                                      "C<unicode>D", -0.598506956847101, 1, "CE", -0.935949642031259,
                                      -1.87189928406252, 0.347164081950862, 0.989863264542786, "C<unicode>E",
                                      -0.94553427282057, 1, "CF", 0.54703693328126, 1.09407386656252,
                                      0.582014077789973, 0.989863264542786, "C<unicode>F", 0.552638887487086,
                                      1, "CG", 0.348365098437508, 0.696730196875016, 0.72579167055046,
                                      0.989863264542786, "C<unicode>G", 0.351932545550538, 1, "CH",
                                      0.946600859843742, 1.89320171968748, 0.341734325116037, 0.989863264542786,
                                      "C<unicode>H", 0.95629456486697, 1, "CJ", -0.318766087500008,
                                      -0.637532175000015, 0.748249183228581, 0.989863264542786, "C<unicode>J",
                                      -0.322030424724616, 1, "DE", -0.156891439687492, -0.313782879374984,
                                      0.874454019681288, 0.989863264542785, "D<unicode>E", -0.158498092925956,
                                      1, "DF", 0.639368932812492, 1.27873786562498, 0.520137023544094,
                                      0.989863264542786, "D<unicode>F", 0.645916416655602, 1, "DG",
                                      -0.286709390156259, -0.573418780312517, 0.772818609601225, 0.989863264542786,
                                      "D<unicode>G", -0.289645449453757, 1, "DH", -0.626541855624991,
                                      -1.25308371124998, 0.528522353503047, 0.989863264542786, "D<unicode>H",
                                      -0.632957983256797, 1, "DJ", -0.02502535765624, -0.05005071531248,
                                      0.979891749560312, 0.989863264542786, "D<unicode>J", -0.0252816308601968,
                                      1, "EF", -0.690180123749991, -1.38036024749998, 0.487619799966988,
                                      0.989863264542786, "E<unicode>F", -0.697247941682918, 1, "EG",
                                      0.722679766406257, 1.44535953281251, 0.467421683226517, 0.989863264542786,
                                      "E<unicode>G", 0.730080398265977, 1, "EH", 0.502444463124992,
                                      1.00488892624998, 0.613103632224308, 0.989863264542786, "E<unicode>H",
                                      0.507589766306834, 1, "EJ", -0.244165079218758, -0.488330158437515,
                                      0.805783607203115, 0.989863264542786, "E<unicode>J", -0.246665461750959,
                                      1, "FG", 1.03995176015624, 2.07990352031248, 0.29652808716627,
                                      0.989863264542786, "F<unicode>G", 1.0506014289121, 1, "FH",
                                      -0.469434775312494, -0.938869550624988, 0.636587754513338, 0.989863264542786,
                                      "F<unicode>H", -0.47424204142915, 1, "FJ", 1.02943997265626,
                                      2.05887994531252, 0.301405028207971, 0.989863264542786, "F<unicode>J",
                                      1.03998199502004, 1, "GH", -1.37643977953124, -2.75287955906248,
                                      0.168128897239097, 0.989863264542786, "G<unicode>H", -1.39053526768368,
                                      1, "GJ", -0.490157278124991, -0.980314556249982, 0.621799688777872,
                                      0.989863264542786, "G<unicode>J", -0.495176753883672, 1, "HJ",
                                      -0.0245692201562575, -0.0491384403125149, 0.980258186002227,
                                      0.989863264542786, "H<unicode>J", -0.0248208222653923, 1))
})

test_that("5.3 Nine factors highest factorial Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 101.84 + 0.49 A + 0.2 B - 0.66 C - 1.66 D - 0.28 E + 0.89 F - 0.36 G + 0.67 H + 1.8 I - 0.27 AB + 0.84 AC - 0.16 AD + 0.86 AE + 0.14 AF - 0.41 AG + 0.31 AH + 0.31 AI - 0.29 BC - 0.49 BD + 0.3 BE - 1.71 BF + 1.79 BG + 0.14 BH - 0.76 BI - 0.59 CD - 0.94 CE + 0.55 CF + 0.35 CG + 0.95 CH - 0.32 CI - 0.16 DE + 0.64 DF - 0.29 DG - 0.63 DH - 0.03 DI - 0.69 EF + 0.72 EG + 0.5 EH - 0.24 EI + 1.04 FG - 0.47 FH + 1.03 FI - 1.38 GH - 0.49 GI - 0.02 HI"
                                 ))
})

test_that("5.4 Nine factors highest factorial Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.248455137133958, 11.1990244288905))
})

### Nine factors smallest fractional factorial ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("A", "B", "C", "D", "E", "F", "G", "H", "J")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = "D"),
  list(components = "E"),
  list(components = "F"),
  list(components = "G"),
  list(components = "H"),
  list(components = "J"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("A", "D")),
  list(components = c("A", "E")),
  list(components = c("A", "F")),
  list(components = c("A", "G")),
  list(components = c("A", "H")),
  list(components = c("A", "J")),
  list(components = c("B", "C")),
  list(components = c("B", "D")),
  list(components = c("B", "E")),
  list(components = c("B", "F")),
  list(components = c("B", "G")),
  list(components = c("B", "H")),
  list(components = c("B", "J")),
  list(components = c("C", "D")),
  list(components = c("C", "E")),
  list(components = c("C", "F")),
  list(components = c("C", "G")),
  list(components = c("C", "H")),
  list(components = c("C", "J")),
  list(components = c("D", "E")),
  list(components = c("D", "F")),
  list(components = c("D", "G")),
  list(components = c("D", "H")),
  list(components = c("D", "J")),
  list(components = c("E", "F")),
  list(components = c("E", "G")),
  list(components = c("E", "H")),
  list(components = c("E", "J")),
  list(components = c("F", "G")),
  list(components = c("F", "H")),
  list(components = c("F", "J")),
  list(components = c("G", "H")),
  list(components = c("G", "J")),
  list(components = c("H", "J"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/2level9facPart.csv", options)

test_that("6.1 Nine factors smallest fractional ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(90.1796309137531, 1352.6944637063, 15, "", "", "Model", 129.961465540798,
                                      1169.65318986718, 9, "", "", "<unicode> Linear terms", 0.969245325104176,
                                      0.969245325104176, 1, "", "", "<unicode> <unicode> A", 168.83127061084,
                                      168.83127061084, 1, "", "", "<unicode> <unicode> B", 285.153858355603,
                                      285.153858355603, 1, "", "", "<unicode> <unicode> C", 82.9727915216316,
                                      82.9727915216316, 1, "", "", "<unicode> <unicode> D", 5.71766473688408,
                                      5.71766473688408, 1, "", "", "<unicode> <unicode> E", 0.00593949473499283,
                                      0.00593949473499283, 1, "", "", "<unicode> <unicode> F", 208.446004546923,
                                      208.446004546923, 1, "", "", "<unicode> <unicode> G", 318.373969472585,
                                      318.373969472585, 1, "", "", "<unicode> <unicode> H", 99.1824458028797,
                                      99.1824458028797, 1, "", "", "<unicode> <unicode> J", 30.5068789731853,
                                      183.041273839112, 6, "", "", "<unicode> Interaction terms",
                                      3.46722538910247, 3.46722538910247, 1, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      4.07408948725782, 4.07408948725782, 1, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>C",
                                      12.4472474600343, 12.4472474600343, 1, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>D",
                                      5.0281447678916, 5.0281447678916, 1, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>E",
                                      150.051089770656, 150.051089770656, 1, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>G",
                                      7.97347696416915, 7.97347696416915, 1, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>H",
                                      0, 0, 0, "", "", "Error", "", 1352.6944637063, 15, "", "", "Total"
                                 ))
})

test_that("6.2 Nine factors smallest fractional Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 99.366952810625, "", "", "", "(Intercept)", "",
                                      "", "A", -0.246125644375004, -0.492251288750007, "", "", "A",
                                      "", 1, "B", -3.248377196875, -6.49675439374999, "", "",
                                      "B", "", 1, "C", -4.221624823125, -8.44324964625, "", "",
                                      "C", "", 1, "D", 2.277235049375, 4.55447009875001, "", "",
                                      "D", "", 1, "E", 0.597790971874999, 1.19558194375, "", "",
                                      "E", "", 1, "F", -0.0192670293749972, -0.0385340587499944,
                                      "", "", "F", "", 1, "G", -3.609414811875, -7.21882962375001,
                                      "", "", "G", "", 1, "H", -4.460759250625, -8.92151850125001,
                                      "", "", "H", "", 1, "J", -2.489759599375, -4.97951919875,
                                      "", "", "J", "", 1, "AB", -0.465512176875002, -0.931024353750003,
                                      "", "", "A<unicode>B", "", 1, "AC", 0.504609346874998, 1.00921869375,
                                      "", "", "A<unicode>C", "", 1, "AD", -0.882016420625006,
                                      -1.76403284125001, "", "", "A<unicode>D", "", 1, "AE", 0.560588126875003,
                                      1.12117625375001, "", "", "A<unicode>E", "", 1, "AG", -3.062383566875,
                                      -6.12476713374999, "", "", "A<unicode>G", "", 1, "AH", 0.705933644375001,
                                      1.41186728875, "", "", "A<unicode>H", "", 1))
})

test_that("6.3 Nine factors smallest fractional Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 99.37 - 0.25 A - 3.25 B - 4.22 C + 2.28 D + 0.6 E - 0.02 F - 3.61 G - 4.46 H - 2.49 I - 0.47 AB + 0.5 AC - 0.88 AD + 0.56 AE - 3.06 AG + 0.71 AH"
                                 ))
})

test_that("6.4 Nine factors smallest fractional Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", "", 1, ""))
})

### One center point (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$continuousFactorsFactorial <- c("A", "B", "C")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/oneCenterPointFactorial.csv", options)

test_that("7.1 One center point ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(122.7259174713, 859.081422299103, 7, 1.11103241899578, 0.62564091323329,
                                      "Model", 109.767918799326, 329.30375639798, 3, 0.993724217871648,
                                      0.610299373880363, "<unicode> Linear terms", 20.4988060432463,
                                      20.4988060432463, 1, 0.185574803872045, 0.741048872740815, "<unicode> <unicode> A",
                                      153.781480665113, 153.781480665113, 1, 1.39217708843015, 0.447579170584851,
                                      "<unicode> <unicode> B", 155.02346968962, 155.02346968962, 1,
                                      1.40342076131275, 0.446316687483796, "<unicode> <unicode> C",
                                      132.444416475281, 529.777665901123, 4, 1.19901356983888, 0.587221041575636,
                                      "<unicode> Interaction terms", 2.1703394490781, 2.1703394490781,
                                      1, 0.0196479890950101, 0.911341828758053, "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      518.237753393667, 518.237753393667, 1, 4.69158395090061, 0.275353167962136,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>C", 3.35598604530331,
                                      3.35598604530331, 1, 0.0303815964130101, 0.890138865476035,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>C", 6.0135870130739,
                                      6.0135870130739, 1, 0.0544407429468967, 0.854071207712092, "<unicode> <unicode> A<unicode><unicode><unicode>B<unicode><unicode><unicode>C",
                                      110.461148903492, 110.461148903492, 1, "", "", "Error", "",
                                      969.542571202595, 8, "", "", "Total"))
})

test_that("7.2 One center point Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 100.148696226667, "", 0.022260826815119, 3.50334996671428,
                                      "(Intercept)", 28.5865520653634, "", "A", 1.60073444250001,
                                      3.20146888500001, 0.741048872740814, 3.7158637775, "A", 0.430783941056356,
                                      1, "B", 4.38436826500001, 8.76873653000001, 0.447579170584851,
                                      3.7158637775, "B", 1.17990554216435, 1, "C", 4.40203744999999,
                                      8.80407489999998, 0.446316687483796, 3.7158637775, "C", 1.18466061018029,
                                      1, "AB", 0.520857400000005, 1.04171480000001, 0.911341828758052,
                                      3.7158637775, "A<unicode>B", 0.140171284844687, 1, "BC", 8.04858491749999,
                                      16.097169835, 0.275353167962136, 3.7158637775, "B<unicode>C",
                                      2.16600645218351, 1, "AC", 0.647686849999992, 1.29537369999998,
                                      0.890138865476036, 3.7158637775, "A<unicode>C", 0.174303173846634,
                                      1, "ABC", 0.867005407499994, 1.73401081499999, 0.854071207712093,
                                      3.7158637775, "A<unicode>B<unicode>C", 0.233325401418054, 1
                                 ))
})

test_that("7.3 One center point Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 100.149 + 1.601 A + 4.384 B + 4.402 C + 0.521 AB + 8.049 BC + 0.648 AC + 0.867 ABC"))
})

test_that("7.4 One center point Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.0885503973984001, 0, 0.8860687996748, 10.5100499001428))
})


### Two center points (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$continuousFactorsFactorial <- c("A", "B", "C")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/twoCenterPointFactorial.csv", options)

test_that("8.1 Two center points ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(131.789445221657, 922.5261165516, 7, 0.609062731722388, 0.73979525078774,
                                      "Model", 81.7249364625893, 245.174809387768, 3, 0.377690436195595,
                                      0.782514431289559, "<unicode> Linear terms", 5.6107787151463,
                                      5.6107787151463, 1, 0.0259301206222489, 0.88686680875245, "<unicode> <unicode> A",
                                      67.1096301575726, 67.1096301575726, 1, 0.31014604090566, 0.63359330289465,
                                      "<unicode> <unicode> B", 172.454400515049, 172.454400515049,
                                      1, 0.796995147058878, 0.466195805480085, "<unicode> <unicode> C",
                                      169.337826790958, 677.351307163831, 4, 0.78259195336748, 0.627699401455887,
                                      "<unicode> Interaction terms", 5.5607992978849, 5.5607992978849,
                                      1, 0.025699141575665, 0.887365396018913, "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      581.89138353693, 581.89138353693, 1, 2.68920136226874, 0.242710003420074,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>C", 79.8250414862997,
                                      79.8250414862997, 1, 0.368910103124928, 0.605373737327509, "<unicode> <unicode> A<unicode><unicode><unicode>C",
                                      10.0740828427166, 10.0740828427166, 1, 0.0465572065005877, 0.849172159620473,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>B<unicode><unicode><unicode>C",
                                      216.380741026406, 432.761482052811, 2, "", "", "Error",
                                      321.4372104348, 321.4372104348, 1, 2.88739558555347, 0.338631485697663, "<unicode> Lack of fit",
                                      111.324271618011, 111.324271618011, 1, "", "", "<unicode> Pure error", "",
                                      1355.28759860441, 9, "", "", "Total"))
})

test_that("8.2 Two center points Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 102.596932367, "", 0.00204933629173055, 4.65167433325255,
                                      "(Intercept)", 22.0559147130281, "", "A", 0.837464828750004,
                                      1.67492965750001, 0.886866808752451, 5.20073000917185, "A",
                                      0.161028322422636, 1, "B", -2.89632590875, -5.7926518175, 0.633593302894651,
                                      5.20073000917185, "B", -0.556907569445468, 1, "C", -4.64293011625,
                                      -9.2858602325, 0.466195805480084, 5.20073000917185, "C", -0.892745846844936,
                                      1, "AB", 0.833726521249994, 1.66745304249999, 0.887365396018913,
                                      5.20073000917185, "A<unicode>B", 0.160309518044517, 1, "BC",
                                      8.52856511625, 17.0571302325, 0.242710003420074, 5.20073000917185,
                                      "B<unicode>C", 1.63987845960265, 1, "AC", -3.15881784625, -6.3176356925,
                                      0.605373737327508, 5.20073000917185, "A<unicode>C", -0.607379702595444,
                                      1, "ABC", -1.12216770375, -2.24433540750001, 0.849172159620473,
                                      5.20073000917185, "A<unicode>B<unicode>C", -0.215771190154263,
                                      1))
})

test_that("8.3 Two center points Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 102.6 + 0.84 A - 2.9 B - 4.64 C + 0.83 AB + 8.53 BC - 3.16 AC - 1.12 ABC"
                                 ))
})

test_that("8.4 Two center points Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.680686606666776, 14.7098858264232))
})

### Four center points (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$continuousFactorsFactorial <- c("A", "B", "C")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/fourCenterPointFactorial.csv", options)

test_that("9.1 Four center points ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(290.51551762095, 2033.60862334665, 7, 3.57535197416145, 0.117806649515407,
                                      "Model", 243.604556599671, 730.813669799013, 3, 2.99802241025127,
                                      0.158237854013724, "<unicode> Linear terms", 345.519281926251,
                                      345.519281926251, 1, 4.25227904127893, 0.108193899336995, "<unicode> <unicode> A",
                                      143.670027399833, 143.670027399833, 1, 1.76813589958397, 0.254373371146824,
                                      "<unicode> <unicode> B", 241.624360472928, 241.624360472928,
                                      1, 2.97365228989091, 0.15972025324452, "<unicode> <unicode> C",
                                      325.69873838691, 1302.79495354764, 4, 4.00834914709407, 0.103680127383646,
                                      "<unicode> Interaction terms", 22.9131620981901, 22.9131620981901,
                                      1, 0.281990511257074, 0.623516478002213, "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      844.764628228121, 844.764628228121, 1, 10.396452850336, 0.0321473359349366,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>C", 80.029040114527,
                                      80.029040114527, 1, 0.984911198227457, 0.377164601363556, "<unicode> <unicode> A<unicode><unicode><unicode>C",
                                      355.088123106801, 355.088123106801, 1, 4.37004202855576, 0.104775693491955,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>B<unicode><unicode><unicode>C",
                                      81.2550819389151, 325.02032775566, 4, "", "", "Error",
                                      7.74439016872452, 7.74439016872452, 1, 0.0732270170970892, 0.804244438916616, "<unicode> Lack of fit",
                                      105.758645862312, 317.275937586936, 3, "", "", "<unicode> Pure error", "", 2358.62895110231,
                                      11, "", "", "Total"))
})

test_that("9.2 Four center points Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 103.146956850833, "", 2.42004650296181e-06, 2.60216387420987,
                                      "(Intercept)", 39.6389166236324, "", "A", 6.57190309125001,
                                      13.1438061825, 0.108193899336995, 3.18698685945901, "A", 2.06210548742758,
                                      1, "B", -4.23777694375, -8.47555388750001, 0.254373371146824,
                                      3.18698685945901, "B", -1.32971271317679, 1, "C", 5.49572971125001,
                                      10.9914594225, 0.159720253244519, 3.18698685945901, "C", 1.72442810516731,
                                      1, "AB", -1.69237858125, -3.38475716250001, 0.623516478002212,
                                      3.18698685945901, "A<unicode>B", -0.531027787650586, 1, "BC",
                                      10.27597092875, 20.5519418575, 0.0321473359349366, 3.18698685945901,
                                      "B<unicode>C", 3.22435309020833, 1, "AC", 3.16285156375001,
                                      6.32570312750002, 0.377164601363556, 3.18698685945901, "A<unicode>C",
                                      0.992426923368898, 1, "ABC", 6.66228304624999, 13.3245660925,
                                      0.104775693491955, 3.18698685945901, "A<unicode>B<unicode>C",
                                      2.09046454850489, 1))
})

test_that("9.3 Four center points Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 103.15 + 6.57 A - 4.24 B + 5.5 C - 1.69 AB + 10.28 BC + 3.16 AC + 6.66 ABC"
                                 ))
})

test_that("9.4 Four center points Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.621048532915556, 0.206890168987148, 0.862199466514747, 9.01416007950353
                                 ))
})

### Two blocks (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$continuousFactorsFactorial <- c("A", "B", "C")
options$blocksFactorial <- "Blocks"
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/twoBlocksFactorial.csv", options)

test_that("10.1 Two blocks ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(38.3143421461033, 268.200395022723, 7, "", "", "Model", 57.2971559169045,
                                      57.2971559169045, 1, "", "", "<unicode> Block", 15.3452940320307,
                                      46.035882096092, 3, "", "", "<unicode> Linear terms", 7.05073541235603,
                                      7.05073541235603, 1, "", "", "<unicode> <unicode> A", 3.58135310939012,
                                      3.58135310939012, 1, "", "", "<unicode> <unicode> B", 35.4037935743458,
                                      35.4037935743458, 1, "", "", "<unicode> <unicode> C", 54.9557856699087,
                                      164.867357009726, 3, "", "", "<unicode> Interaction terms",
                                      0.313793656145351, 0.313793656145351, 1, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      0.732622024251363, 0.732622024251363, 1, "", "", "<unicode> <unicode> B<unicode><unicode><unicode>C",
                                      163.820941329329, 163.820941329329, 1, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>C",
                                      0, 0, 0, "", "", "Error", "", 268.200395022723, 7, "", "", "Total"
                                 ))
})

test_that("10.2 Two blocks Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 99.75068923625, "", "", "", "(Intercept)", "",
                                      "", "A", 0.93879812875, 1.8775962575, "", "", "A", "", 1,
                                      "B", 0.669080816249997, 1.33816163249999, "", "", "B", "", 1,
                                      "C", -2.10368110625, -4.2073622125, "", "", "C", "", 1,
                                      "BLK1", 2.67621831875, "", "", "", "Block1", "", 1, "AB",
                                      -0.198051021250002, -0.396102042500004, "", "", "A<unicode>B",
                                      "", 1, "BC", 0.302618163749995, 0.605236327499991, "", "",
                                      "B<unicode>C", "", 1, "AC", -4.52522017875, -9.0504403575,
                                      "", "", "A<unicode>C", "", 1))
})

test_that("10.3 Two blocks Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 99.75 + 0.94 A + 0.67 B - 2.1 C + 2.68 BLK1 - 0.2 AB + 0.3 BC - 4.53 AC"
                                 ))
})

test_that("10.4 Two blocks Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", "", 1, ""))
})

### Four blocks (verified with Minitab) ####
#
# options <- analysisOptions("doeAnalysis")
# options$dependentFactorial <- "Result"
# options$continuousFactorsFactorial <- c("A", "B", "C")
# options$blocksFactorial <- "Blocks"
# options$codeFactors <- TRUE
# options$codeFactorsMethod <- "automatic"
# options$tableEquation <- TRUE
# options$tableAlias <- TRUE
# options$highestOrder <- FALSE
# options$histogramBinWidthType <- "doane"
# options$modelTerms <- list(
#   list(components = "A"),
#   list(components = "B"),
#   list(components = "C"),
#   list(components = c("A", "B")),
#   list(components = c("B", "C")),
#   list(components = c("A", "C")),
#   list(components = c("A", "B", "C"))
# )
# set.seed(123)
# results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/fourBlocksFactorial.csv", options, makeTests = T)

### Eight blocks (verified with Minitab) ####
#
# options <- analysisOptions("doeAnalysis")
# options$dependentFactorial <- "Result"
# options$continuousFactorsFactorial <- c("A", "B", "C", "D")
# options$blocksFactorial <- "Blocks"
# options$codeFactors <- TRUE
# options$codeFactorsMethod <- "automatic"
# options$tableEquation <- TRUE
# options$tableAlias <- TRUE
# options$highestOrder <- FALSE
# options$histogramBinWidthType <- "doane"
# options$modelTerms <- list(
#   list(components = "A"),
#   list(components = "B"),
#   list(components = "C"),
#   list(components = "D"),
#   list(components = c("A", "B")),
#   list(components = c("A", "C")),
#   list(components = c("A", "D")),
#   list(components = c("B", "C")),
#   list(components = c("B", "D")),
#   list(components = c("D", "C"))
# )
# set.seed(123)
# results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/eightBlocksFactorial.csv", options)


### Two factor one HTC (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("AHTC", "B")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "AHTC"),
  list(components = "B"),
  list(components = c("AHTC", "B"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/2fac1htc.csv", options)

test_that("13.1 Two factor one HTC ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(107.302682689122, 321.908048067365, 3, "", "", "Model", 138.316017074753,
                                      276.632034149505, 2, "", "", "<unicode> Linear terms", 2.95020693918108,
                                      2.95020693918108, 1, "", "", "<unicode> <unicode> AHTC", 273.681827210324,
                                      273.681827210324, 1, "", "", "<unicode> <unicode> B", 45.2760139178593,
                                      45.2760139178593, 1, "", "", "<unicode> Interaction terms",
                                      45.2760139178593, 45.2760139178593, 1, "", "", "<unicode> <unicode> AHTC<unicode><unicode><unicode>B",
                                      0, 0, 0, "", "", "Error", "", 321.908048067365, 3, "", "", "Total"
                                 ))
})

test_that("13.2 Two factor one HTC Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 101.7083684475, "", "", "", "(Intercept)", "",
                                      "", "A", -0.858808322500003, -1.71761664500001, "", "", "AHTC",
                                      "", 1, "B", 8.2716659025, 16.543331805, "", "", "B", "",
                                      1, "AB", 3.3643726725, 6.72874534500001, "", "", "AHTC<unicode>B",
                                      "", 1))
})

test_that("13.3 Two factor one HTC Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 101.71 - 0.86 A + 8.27 B + 3.36 AB"))
})

test_that("13.4 Two factor one HTC Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", "", 1, ""))
})

### Five factor two HTC (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("AHTC", "BHTC", "C", "D", "E")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "AHTC"),
  list(components = "BHTC"),
  list(components = "C"),
  list(components = "D"),
  list(components = "E"),
  list(components = c("AHTC", "BHTC")),
  list(components = c("AHTC", "C")),
  list(components = c("AHTC", "D")),
  list(components = c("AHTC", "E")),
  list(components = c("BHTC", "C")),
  list(components = c("BHTC", "D")),
  list(components = c("BHTC", "E")),
  list(components = c("C", "D")),
  list(components = c("C", "E")),
  list(components = c("D", "E"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/5fac2htc.csv", options)


test_that("14.1 Five factor two HTC ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(174.318753634873, 2614.78130452309, 15, 2.61163525622296, 0.0329124356311262,
                                      "Model", 80.0518790870364, 400.259395435182, 5, 1.19933343596817,
                                      0.353394075145446, "<unicode> Linear terms", 140.575248415804,
                                      140.575248415804, 1, 2.10609166976954, 0.166037988636009, "<unicode> <unicode> AHTC",
                                      59.7059800632578, 59.7059800632578, 1, 0.894512146794945, 0.358322866809718,
                                      "<unicode> <unicode> BHTC", 9.20223619766693, 9.20223619766693,
                                      1, 0.137867463992183, 0.71528114679988, "<unicode> <unicode> C",
                                      142.93863872133, 142.93863872133, 1, 2.1414998706511, 0.162729783343211,
                                      "<unicode> <unicode> D", 47.8372920371248, 47.8372920371248,
                                      1, 0.716696028633122, 0.409713838637602, "<unicode> <unicode> E",
                                      221.452190908791, 2214.52190908791, 10, 3.31778616635035, 0.0160692863144543,
                                      "<unicode> Interaction terms", 226.33735659049, 226.33735659049,
                                      1, 3.39097548569083, 0.0841703641003198, "<unicode> <unicode> AHTC<unicode><unicode><unicode>BHTC",
                                      400.163215336673, 400.163215336673, 1, 5.99522621419044, 0.0262506427209201,
                                      "<unicode> <unicode> AHTC<unicode><unicode><unicode>C", 47.8156888202632,
                                      47.8156888202632, 1, 0.716372370268045, 0.409817322777283, "<unicode> <unicode> AHTC<unicode><unicode><unicode>D",
                                      1205.68940827039, 1205.68940827039, 1, 18.0635812328549, 0.00061102945015951,
                                      "<unicode> <unicode> AHTC<unicode><unicode><unicode>E", 40.6674201825131,
                                      40.6674201825131, 1, 0.609277350334594, 0.446455218618592, "<unicode> <unicode> BHTC<unicode><unicode><unicode>C",
                                      162.054036140274, 162.054036140274, 1, 2.42788584344549, 0.138751650475218,
                                      "<unicode> <unicode> BHTC<unicode><unicode><unicode>D", 7.32398807648292,
                                      7.32398807648292, 1, 0.109727640187033, 0.744753292512758, "<unicode> <unicode> BHTC<unicode><unicode><unicode>E",
                                      78.8170157159964, 78.8170157159964, 1, 1.18083277181599, 0.293286875775024,
                                      "<unicode> <unicode> C<unicode><unicode><unicode>D", 9.34031650760153,
                                      9.34031650760153, 1, 0.139936176612575, 0.713255474631007, "<unicode> <unicode> C<unicode><unicode><unicode>E",
                                      36.3134634472265, 36.3134634472265, 1, 0.544046578103619, 0.471440264802728,
                                      "<unicode> <unicode> D<unicode><unicode><unicode>E", 66.7469751832723,
                                      1067.95160293236, 16, "", "", "Error", "", 3682.73290745545,
                                      31, "", "", "Total"))
})

test_that("14.2 Five factor two HTC Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 100.472419629687, "", 2.73357601650784e-21, 1.44424477651029,
                                      "(Intercept)", 69.5674453969345, "", "A", -2.0959428696875,
                                      -4.19188573937499, 0.16603798863601, 1.44424477651029, "AHTC",
                                      -1.45123797833765, 1, "B", -1.3659472453125, -2.73189449062499,
                                      0.358322866809719, 1.44424477651029, "BHTC", -0.945786522844844,
                                      1, "C", -0.536255425312495, -1.07251085062499, 0.715281146799883,
                                      1.44424477651029, "C", -0.371305082098509, 1, "D", -2.11348822093749,
                                      -4.22697644187499, 0.162729783343212, 1.44424477651029, "D",
                                      -1.46338643927402, 1, "E", -1.2226673203125, -2.445334640625,
                                      0.409713838637603, 1.44424477651029, "E", -0.846579014996899,
                                      1, "AB", -2.6595192034375, -5.31903840687501, 0.084170364100319,
                                      1.44424477651029, "AHTC<unicode>BHTC", -1.84146015044878, 1,
                                      "AC", 3.53625514906249, 7.07251029812499, 0.0262506427209202,
                                      1.44424477651029, "AHTC<unicode>C", 2.44851510393349, 1, "AD",
                                      1.2223912121875, 2.44478242437499, 0.409817322777284, 1.44424477651029,
                                      "AHTC<unicode>D", 0.846387836791174, 1, "AE", -6.1382240109375,
                                      -12.276448021875, 0.000611029450159505, 1.44424477651029, "AHTC<unicode>E",
                                      -4.25012720196172, 1, "BC", 1.12732288218749, 2.25464576437499,
                                      0.446455218618594, 1.44424477651029, "BHTC<unicode>C", 0.780562201451357,
                                      1, "BD", -2.25037521968751, -4.50075043937501, 0.138751650475217,
                                      1.44424477651029, "BHTC<unicode>D", -1.55816746322258, 1, "BE",
                                      -0.478408431562504, -0.956816863125009, 0.744753292512756, 1.44424477651029,
                                      "BHTC<unicode>E", -0.331251626693417, 1, "CD", 1.5694049003125,
                                      3.13880980062499, 0.293286875775025, 1.44424477651029, "C<unicode>D",
                                      1.08666129581208, 1, "CE", 0.540263723437495, 1.08052744687499,
                                      0.713255474631007, 1.44424477651029, "C<unicode>E", 0.37408044136599,
                                      1, "DE", -1.0652679159375, -2.13053583187501, 0.471440264802726,
                                      1.44424477651029, "D<unicode>E", -0.737595131561769, 1))
})

test_that("14.3 Five factor two HTC Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 100.47 - 2.1 A - 1.37 B - 0.54 C - 2.11 D - 1.22 E - 2.66 AB + 3.54 AC + 1.22 AD - 6.14 AE + 1.13 BC - 2.25 BD - 0.48 BE + 1.57 CD + 0.54 CE - 1.07 DE"
                                 ))
})

test_that("14.4 Five factor two HTC Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.43814653881291, 0, 0.710011116806663, 8.1698822013094))
})

### Seven factor three HTC (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("AHTC", "BHTC", "CHTC", "D", "E", "F", "G")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "AHTC"),
  list(components = "BHTC"),
  list(components = "CHTC"),
  list(components = "D"),
  list(components = "E"),
  list(components = "F"),
  list(components = "G"),
  list(components = c("AHTC", "BHTC")),
  list(components = c("AHTC", "CHTC")),
  list(components = c("AHTC", "D")),
  list(components = c("AHTC", "E")),
  list(components = c("AHTC", "F")),
  list(components = c("AHTC", "G")),
  list(components = c("BHTC", "CHTC")),
  list(components = c("BHTC", "D")),
  list(components = c("BHTC", "E")),
  list(components = c("BHTC", "F")),
  list(components = c("BHTC", "G")),
  list(components = c("CHTC", "D")),
  list(components = c("CHTC", "E")),
  list(components = c("CHTC", "F")),
  list(components = c("CHTC", "G")),
  list(components = c("D", "E")),
  list(components = c("D", "F")),
  list(components = c("D", "G")),
  list(components = c("E", "F")),
  list(components = c("E", "G")),
  list(components = c("G", "F"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/7fac3htc.csv", options)

test_that("15.1 Seven factor three HTC ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(119.557000580297, 3347.59601624831, 28, 1.37785805113187, 0.126907369221793,
                                      "Model", 161.952250069397, 1133.66575048578, 7, 1.866450400846,
                                      0.0831240385862701, "<unicode> Linear terms", 43.2280629758079,
                                      43.2280629758079, 1, 0.498190271727746, 0.481954010338246, "<unicode> <unicode> AHTC",
                                      645.182487456781, 645.182487456781, 1, 7.435531842358, 0.00756508861305576,
                                      "<unicode> <unicode> BHTC", 13.9958546745165, 13.9958546745165,
                                      1, 0.161297966260056, 0.688829967480027, "<unicode> <unicode> CHTC",
                                      156.603169263384, 156.603169263384, 1, 1.80480387225339, 0.182204168026775,
                                      "<unicode> <unicode> D", 78.6259842597319, 78.6259842597319,
                                      1, 0.906140543126782, 0.343458820294831, "<unicode> <unicode> E",
                                      99.5231643487423, 99.5231643487423, 1, 1.14697418475245, 0.286787456196657,
                                      "<unicode> <unicode> F", 96.5070275068138, 96.5070275068138,
                                      1, 1.11221412544354, 0.294168158465975, "<unicode> <unicode> G",
                                      105.425250750597, 2213.93026576254, 21, 1.2149939345605, 0.25595399544926,
                                      "<unicode> Interaction terms", 60.9543768511048, 60.9543768511048,
                                      1, 0.702480645118006, 0.403970431247995, "<unicode> <unicode> AHTC<unicode><unicode><unicode>BHTC",
                                      19.5366623670943, 19.5366623670943, 1, 0.225154088878858, 0.636185509275199,
                                      "<unicode> <unicode> AHTC<unicode><unicode><unicode>CHTC", 54.6018887973059,
                                      54.6018887973059, 1, 0.629270153326124, 0.429520256557514, "<unicode> <unicode> AHTC<unicode><unicode><unicode>D",
                                      237.930922582267, 237.930922582267, 1, 2.74208148165301, 0.100903870838271,
                                      "<unicode> <unicode> AHTC<unicode><unicode><unicode>E", 76.8698345525536,
                                      76.8698345525536, 1, 0.885901452138518, 0.348881431660964, "<unicode> <unicode> AHTC<unicode><unicode><unicode>F",
                                      72.2742046291169, 72.2742046291169, 1, 0.832938215696524, 0.363641458096223,
                                      "<unicode> <unicode> AHTC<unicode><unicode><unicode>G", 143.384124940381,
                                      143.384124940381, 1, 1.65245840891529, 0.201623601342145, "<unicode> <unicode> BHTC<unicode><unicode><unicode>CHTC",
                                      164.07745002545, 164.07745002545, 1, 1.89094268365253, 0.172199610620702,
                                      "<unicode> <unicode> BHTC<unicode><unicode><unicode>D", 117.764742574936,
                                      117.764742574936, 1, 1.35720282299462, 0.246822287959285, "<unicode> <unicode> BHTC<unicode><unicode><unicode>E",
                                      77.3576531789622, 77.3576531789622, 1, 0.891523413367277, 0.347363470758474,
                                      "<unicode> <unicode> BHTC<unicode><unicode><unicode>F", 67.628015809185,
                                      67.628015809185, 1, 0.779392303357226, 0.379465752347437, "<unicode> <unicode> BHTC<unicode><unicode><unicode>G",
                                      63.8321524757666, 63.8321524757666, 1, 0.735646133500497, 0.393130806567667,
                                      "<unicode> <unicode> CHTC<unicode><unicode><unicode>D", 64.9335315793323,
                                      64.9335315793323, 1, 0.748339192525319, 0.389093941112954, "<unicode> <unicode> CHTC<unicode><unicode><unicode>E",
                                      128.810834736743, 128.810834736743, 1, 1.48450567389266, 0.2259664858836,
                                      "<unicode> <unicode> CHTC<unicode><unicode><unicode>F", 37.9690246270166,
                                      37.9690246270166, 1, 0.437581455055177, 0.509828780952428, "<unicode> <unicode> CHTC<unicode><unicode><unicode>G",
                                      38.6528283427324, 38.6528283427324, 1, 0.445462084800987, 0.506050660681576,
                                      "<unicode> <unicode> D<unicode><unicode><unicode>E", 141.901609729595,
                                      141.901609729595, 1, 1.63537287223244, 0.203951103609661, "<unicode> <unicode> D<unicode><unicode><unicode>F",
                                      20.2719126550819, 20.2719126550819, 1, 0.233627624715184, 0.629914243961655,
                                      "<unicode> <unicode> D<unicode><unicode><unicode>G", 27.6806780963416,
                                      27.6806780963416, 1, 0.319011391977989, 0.573479972639345, "<unicode> <unicode> E<unicode><unicode><unicode>F",
                                      369.15956704774, 369.15956704774, 1, 4.2544516769427, 0.0417659917866407,
                                      "<unicode> <unicode> E<unicode><unicode><unicode>G", 228.338250163832,
                                      228.338250163832, 1, 2.63152885102947, 0.107941266462288, "<unicode> <unicode> F<unicode><unicode><unicode>G",
                                      86.7701868723592, 8590.24850036356, 99, "", "", "Error", "",
                                      11937.8445166119, 127, "", "", "Total"))
})

test_that("15.2 Seven factor three HTC Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 98.6847437647656, "", 5.65573938672141e-109, 0.823342021847729,
                                      "(Intercept)", 119.85874781819, "", "A", 0.581136164765628,
                                      1.16227232953126, 0.481954010338243, 0.823342021847729, "AHTC",
                                      0.705825950024333, 1, "B", 2.24510315648437, 4.49020631296875,
                                      0.00756508861305579, 0.823342021847729, "BHTC", 2.72681716335327,
                                      1, "C", 0.330669948203123, 0.661339896406246, 0.688829967480033,
                                      0.823342021847729, "CHTC", 0.40161918064262, 1, "D", 1.10610228273437,
                                      2.21220456546875, 0.182204168026775, 0.823342021847729, "D",
                                      1.3434298910823, 1, "E", 0.783750918359373, 1.56750183671875,
                                      0.343458820294829, 0.823342021847729, "E", 0.951914146930693,
                                      1, "F", -0.881773622578122, -1.76354724515624, 0.286787456196658,
                                      0.823342021847729, "F", -1.07096880661971, 1, "G", -0.868309364453123,
                                      -1.73661872890625, 0.294168158465974, 0.823342021847729, "G",
                                      -1.05461562924297, 1, "AB", 0.690076857421878, 1.38015371484376,
                                      0.403970431247996, 0.823342021847729, "AHTC<unicode>BHTC", 0.838141184477891,
                                      1, "AC", -0.390679119921874, -0.781358239843747, 0.636185509275193,
                                      0.823342021847729, "AHTC<unicode>CHTC", -0.474504045165967,
                                      1, "AD", 0.653128820546878, 1.30625764109376, 0.429520256557512,
                                      0.823342021847729, "AHTC<unicode>D", 0.793265499896554, 1, "AE",
                                      -1.36339111507812, -2.72678223015625, 0.10090387083827, 0.823342021847729,
                                      "AHTC<unicode>E", -1.65592315088986, 1, "AF", 0.774948761171871,
                                      1.54989752234374, 0.348881431660967, 0.823342021847729, "AHTC<unicode>F",
                                      0.941223380573659, 1, "AG", -0.751426791953129, -1.50285358390626,
                                      0.363641458096224, 0.823342021847729, "AHTC<unicode>G", -0.912654488673845,
                                      1, "BC", -1.05838956726563, -2.11677913453125, 0.201623601342147,
                                      0.823342021847729, "BHTC<unicode>CHTC", -1.28547983605939, 1,
                                      "BD", -1.13219038960938, -2.26438077921875, 0.172199610620701,
                                      0.823342021847729, "BHTC<unicode>D", -1.37511551647581, 1, "BE",
                                      0.959185618828122, 1.91837123765624, 0.246822287959286, 0.823342021847729,
                                      "BHTC<unicode>E", 1.16499048193306, 1, "BF", 0.777403798203127,
                                      1.55480759640625, 0.347363470758471, 0.823342021847729, "BHTC<unicode>F",
                                      0.944205175460973, 1, "BG", 0.726872666640628, 1.45374533328126,
                                      0.379465752347437, 0.823342021847729, "BHTC<unicode>G", 0.882831979120164,
                                      1, "CD", 0.706178937109373, 1.41235787421875, 0.393130806567668,
                                      0.823342021847729, "CHTC<unicode>D", 0.857698159902709, 1, "CE",
                                      0.712245193359374, 1.42449038671875, 0.389093941112955, 0.823342021847729,
                                      "CHTC<unicode>E", 0.865066004721787, 1, "CF", 1.00316232304688,
                                      2.00632464609375, 0.2259664858836, 0.823342021847729, "CHTC<unicode>F",
                                      1.21840291935495, 1, "CG", 0.544640252734377, 1.08928050546875,
                                      0.509828780952428, 0.823342021847729, "CHTC<unicode>G", 0.661499399134403,
                                      1, "DE", -0.549522721484377, -1.09904544296875, 0.506050660681577,
                                      0.823342021847729, "D<unicode>E", -0.6674294605432, 1, "DF",
                                      1.05290375914063, 2.10580751828125, 0.203951103609661, 0.823342021847729,
                                      "D<unicode>F", 1.27881698152333, 1, "DG", 0.397962708828127,
                                      0.795925417656253, 0.629914243961662, 0.823342021847729, "D<unicode>G",
                                      0.483350416070136, 1, "EF", 0.465032576953128, 0.930065153906256,
                                      0.573479972639346, 0.823342021847729, "E<unicode>F", 0.564810934718855,
                                      1, "EG", -1.69825178273437, -3.39650356546874, 0.0417659917866405,
                                      0.823342021847729, "E<unicode>G", -2.06263222047526, 1, "FG",
                                      -1.33562441554688, -2.67124883109375, 0.107941266462288, 0.823342021847729,
                                      "F<unicode>G", -1.62219877050547, 1))
})

test_that("15.3 Seven factor three HTC Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 98.68 + 0.58 A + 2.25 B + 0.33 C + 1.11 D + 0.78 E - 0.88 F - 0.87 G + 0.69 AB - 0.39 AC + 0.65 AD - 1.36 AE + 0.77 AF - 0.75 AG - 1.06 BC - 1.13 BD + 0.96 BE + 0.78 BF + 0.73 BG + 0.71 CD + 0.71 CE + 1 CF + 0.54 CG - 0.55 DE + 1.05 DF + 0.4 DG + 0.47 EF - 1.7 EG - 1.34 FG"
                                 ))
})

test_that("15.4 Seven factor three HTC Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.076900882947905, 0, 0.280418798518446, 9.31505163014995))
})

### Three factors three levels (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("A", "B", "C")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/3level3facFull.csv", options)

test_that("16.1 Three factors three levels ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(103.872530627319, 2700.68579631029, 26, "", "", "Model", 58.429711265264,
                                      350.578267591584, 6, "", "", "<unicode> Linear terms", 132.136684132621,
                                      264.273368265242, 2, "", "", "<unicode> <unicode> A", 5.81490099225337,
                                      11.6298019845067, 2, "", "", "<unicode> <unicode> B", 37.3375486709174,
                                      74.6750973418349, 2, "", "", "<unicode> <unicode> C", 117.505376435935,
                                      2350.1075287187, 20, "", "", "<unicode> Interaction terms",
                                      61.0648620616049, 244.25944824642, 4, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      89.7949908715027, 359.179963486011, 4, "", "", "<unicode> <unicode> B<unicode><unicode><unicode>C",
                                      151.309870553013, 605.239482212051, 4, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>C",
                                      142.678579346778, 1141.42863477422, 8, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>B<unicode><unicode><unicode>C",
                                      0, 0, 0, "", "", "Error", "", 2700.68579631029, 26, "", "",
                                      "Total"))
})

test_that("16.2 Three factors three levels Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 99.4256253577778, "", "", "", "(Intercept)", "", "", "A1",
                                      -2.08298983111111, "", "", "", "A1", "", 1.33333333333333,
                                      "A2", -2.33899599777778, "", "", "", "A2", "",
                                      1.33333333333333, "B1", 0.896028588888884, "", "", "", "B1",
                                      "", 1.33333333333333, "B2", -0.657656098888886, "", "",
                                      "", "B2", "", 1.33333333333333, "C1", -1.62829194888889, "",
                                      "", "", "C1", "", 1.33333333333333, "C2", 2.28387911888889, "",
                                      "", "", "C2", "", 1.33333333333333, "A1B1", 5.98538610111111, "",
                                      "", "", "A1<unicode>B1", "", 1.77777777777778, "A2B1", -3.02668897888889,
                                      "", "", "", "A2<unicode>B1", "", 1.77777777777778, "A1B2",
                                      -3.18827553444444, "", "", "", "A1<unicode>B2",
                                      "", 1.77777777777778, "A2B2", 2.02817473888889, "", "", "",
                                      "A2<unicode>B2", "", 1.77777777777778, "B1C1", -3.47706119777778, "",
                                      "", "", "B1<unicode>C1", "", 1.77777777777778, "B2C1", -1.85954645333333,
                                      "", "", "", "B2<unicode>C1", "", 1.77777777777778, "B1C2",
                                      -2.47341247888889, "", "", "", "B1<unicode>C2",
                                      "", 1.77777777777778, "B2C2", 2.69501473555556, "", "", "",
                                      "B2<unicode>C2", "", 1.77777777777778, "A1C1", -4.79232923777778, "",
                                      "", "", "A1<unicode>C1", "", 1.77777777777778, "A2C1", -2.59365589111111,
                                      "", "", "", "A2<unicode>C1", "", 1.77777777777778, "A1C2",
                                      6.32266759111111, "", "", "", "A1<unicode>C2",
                                      "", 1.77777777777778, "A2C2", -3.36479560555556, "", "",
                                      "", "A2<unicode>C2", "", 1.77777777777778, "A1B1C1", -2.43673828222222,
                                      "", "", "", "A1<unicode>B1<unicode>C1", "", 2.37037037037037,
                                      "A2B1C1", 4.19618861777778, "", "", "", "A2<unicode>B1<unicode>C1",
                                      "", 2.37037037037037, "A1B2C1", -3.80741124333334, "", "", "",
                                      "A1<unicode>B2<unicode>C1", "", 2.37037037037037, "A2B2C1", -2.03393254666666,
                                      "", "", "", "A2<unicode>B2<unicode>C1", "", 2.37037037037037,
                                      "A1B1C2", -3.62274334777778, "", "", "", "A1<unicode>B1<unicode>C2",
                                      "", 2.37037037037037, "A2B1C2", 7.78068559555556, "", "",
                                      "", "A2<unicode>B1<unicode>C2", "", 2.37037037037037, "A1B2C2", 13.3645392611111,
                                      "", "", "", "A1<unicode>B2<unicode>C2", "", 2.37037037037037,
                                      "A2B2C2", -7.90977640888889, "", "", "", "A2<unicode>B2<unicode>C2",
                                      "", 2.37037037037037))
})

test_that("16.3 Three factors three levels Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1, "A1", 2, "A2", 1, "B1", 2, "B2", 1, "C1", 2, "C2"))
})

test_that("16.4 Three factors three levels Regression Equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 99.43  - 2.08 A1 - 2.34 A2 + 0.9 B1 - 0.66 B2 - 1.63 C1 + 2.28 C2 + 5.99 A1B1 - 3.03 A2B1 - 3.19 A1B2 + 2.03 A2B2 - 3.48 B1C1 - 1.86 B2C1 - 2.47 B1C2 + 2.7 B2C2 - 4.79 A1C1 - 2.59 A2C1 + 6.32 A1C2 - 3.36 A2C2 - 2.44 A1B1C1 + 4.2 A2B1C1 - 3.81 A1B2C1 - 2.03 A2B2C1 - 3.62 A1B1C2 + 7.78 A2B1C2 + 13.36 A1B2C2 - 7.91 A2B2C2"
                                 ))
})

test_that("16.5 Three factors three levelsModel Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", "", 1, ""))
})

### Three factors 2*three and 1*four levels (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("A", "B", "C")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/4level3facFull.csv", options)

test_that("17.1 Three factors 2*three and 1*four levels ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(131.504590854318, 4602.66067990112, 35, "", "", "Model", 39.5799621408838,
                                      277.059734986187, 7, "", "", "<unicode> Linear terms", 61.7886687517632,
                                      185.366006255289, 3, "", "", "<unicode> <unicode> A", 18.1794771188364,
                                      36.3589542376728, 2, "", "", "<unicode> <unicode> B", 27.6673872466122,
                                      55.3347744932243, 2, "", "", "<unicode> <unicode> C", 154.485748032676,
                                      4325.60094491493, 28, "", "", "<unicode> Interaction terms",
                                      43.3401743664158, 260.041046198495, 6, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      115.90088619687, 463.603544787479, 4, "", "", "<unicode> <unicode> B<unicode><unicode><unicode>C",
                                      112.319199183442, 673.915195100651, 6, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>C",
                                      244.003429902359, 2928.04115882831, 12, "", "", "<unicode> <unicode> A<unicode><unicode><unicode>B<unicode><unicode><unicode>C",
                                      0, 0, 0, "", "", "Error", "", 4602.66067990112, 35, "", "",
                                      "Total"))
})

test_that("17.2 Three factors 2*three and 1*four levels Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 102.659950219167, "", "", "", "(Intercept)", "", "", "A1",
                                      0.608225378611117, "", "", "", "A1", "", 1.5,
                                      "A2", -2.10790445361111, "", "", "", "A2", "",
                                      1.5, "A3", 3.45709875638889, "", "", "", "A3",
                                      "", 1.5, "B1", 1.05405196000001, "", "", "",
                                      "B1", "", 1.33333333333333, "B2", 0.298617572499999, "",
                                      "", "", "B2", "", 1.33333333333333, "C1", -1.74051705666666, "",
                                      "", "", "C1", "", 1.33333333333333, "C2", 1.0534684775, "", "",
                                      "", "C2", "", 1.33333333333333, "A1B1", -2.44136849444444, "",
                                      "", "", "A1<unicode>B1", "", 2, "A2B1", -3.17944767222222,
                                      "", "", "", "A2<unicode>B1", "", 2, "A3B1",
                                      0.814238331111104, "", "", "", "A3<unicode>B1",
                                      "", 2, "A1B2", 0.0214516297222197, "", "",
                                      "", "A1<unicode>B2", "", 2, "A2B2", 4.01435786194444, "",
                                      "", "", "A2<unicode>B2", "", 2, "A3B2", -2.66235668805555,
                                      "", "", "", "A3<unicode>B2", "", 2, "B1C1",
                                      1.2290394675, "", "", "", "B1<unicode>C1", "",
                                      1.77777777777778, "B2C1", 0.807115629999998, "", "", "",
                                      "B2<unicode>C1", "", 1.77777777777778, "B1C2", -5.46931025916667, "",
                                      "", "", "B1<unicode>C2", "", 1.77777777777778, "B2C2", 5.01265248083334,
                                      "", "", "", "B2<unicode>C2", "", 1.77777777777778, "A1C1", -0.263536797777762,
                                      "", "", "", "A1<unicode>C1", "", 2, "A2C1",
                                      -3.91930759888889, "", "", "", "A2<unicode>C1",
                                      "", 2, "A3C1", 2.95523971111111, "", "", "",
                                      "A3<unicode>C1", "", 2, "A1C2", 7.54829102138888, "",
                                      "", "", "A1<unicode>C2", "", 2, "A2C2", -2.35092072305555,
                                      "", "", "", "A2<unicode>C2", "", 2, "A3C2",
                                      -5.73768854972222, "", "", "", "A3<unicode>C2",
                                      "", 2, "A1B1C1", 12.7148384236111, "", "",
                                      "", "A1<unicode>B1<unicode>C1", "", 2.66666666666667, "A2B1C1", -13.8793367052778,
                                      "", "", "", "A2<unicode>B1<unicode>C1", "", 2.66666666666667,
                                      "A3B1C1", -2.95340518861112, "", "", "", "A3<unicode>B1<unicode>C1",
                                      "", 2.66666666666667, "A1B2C1", -17.5550878455556, "", "",
                                      "", "A1<unicode>B2<unicode>C1", "", 2.66666666666667, "A2B2C1", 6.87543332555556,
                                      "", "", "", "A2<unicode>B2<unicode>C1", "", 2.66666666666667,
                                      "A3B2C1", 14.5556210555556, "", "", "", "A3<unicode>B2<unicode>C1",
                                      "", 2.66666666666667, "A1B1C2", -20.5366983130556, "", "",
                                      "", "A1<unicode>B1<unicode>C2", "", 2.66666666666667, "A2B1C2", 8.9325174513889,
                                      "", "", "", "A2<unicode>B1<unicode>C2", "", 2.66666666666667,
                                      "A3B1C2", 11.5863058647222, "", "", "", "A3<unicode>B1<unicode>C2",
                                      "", 2.66666666666667, "A1B2C2", 13.1013852202778, "", "",
                                      "", "A1<unicode>B2<unicode>C2", "", 2.66666666666667, "A2B2C2", -8.36482153527778,
                                      "", "", "", "A2<unicode>B2<unicode>C2", "", 2.66666666666667,
                                      "A3B2C2", -6.31234586861112, "", "", "", "A3<unicode>B2<unicode>C2",
                                      "", 2.66666666666667))
})

test_that("17.3 Three factors 2*three and 1*four levels Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1, "A1", 2, "A2", 3, "A3", 1, "B1", 2, "B2", 1, "C1", 2, "C2"
                                 ))
})

test_that("17.4 Three factors 2*three and 1*four levels Regression Equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 102.66  + 0.61 A1 - 2.11 A2 + 3.46 A3 + 1.05 B1 + 0.3 B2 - 1.74 C1 + 1.05 C2 - 2.44 A1B1 - 3.18 A2B1 + 0.81 A3B1 + 0.02 A1B2 + 4.01 A2B2 - 2.66 A3B2 + 1.23 B1C1 + 0.81 B2C1 - 5.47 B1C2 + 5.01 B2C2 - 0.26 A1C1 - 3.92 A2C1 + 2.96 A3C1 + 7.55 A1C2 - 2.35 A2C2 - 5.74 A3C2 + 12.71 A1B1C1 - 13.88 A2B1C1 - 2.95 A3B1C1 - 17.56 A1B2C1 + 6.88 A2B2C1 + 14.56 A3B2C1 - 20.54 A1B1C2 + 8.93 A2B1C2 + 11.59 A3B1C2 + 13.1 A1B2C2 - 8.36 A2B2C2 - 6.31 A3B2C2"
                                 ))
})

test_that("17.5 Three factors 2*three and 1*four levels Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", "", 1, ""))
})

### Four factors 1x three, 1*two, 1*five and 1*six levels  (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("A", "B", "C", "D")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = "D"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("A", "D")),
  list(components = c("B", "C")),
  list(components = c("B", "D")),
  list(components = c("D", "C"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/6level4facFull.csv", options)

test_that("18.1 Four factors 1x three, 1*two, 1*five and 1*six levels ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(95.0212460548811, 6841.52971595144, 72, 1.09008572906614, 0.322574585190681,
                                      "Model", 93.7255451327958, 1218.43208672635, 13, 1.07522142089355,
                                      0.383808668799461, "<unicode> Linear terms", 186.160268039525,
                                      930.801340197624, 5, 2.13563450211763, 0.0636169442854499, "<unicode> <unicode> A",
                                      11.9937577468595, 47.975030987438, 4, 0.137592640599311, 0.968167231270774,
                                      "<unicode> <unicode> B", 71.0125895072415, 213.037768521725,
                                      3, 0.814657917253226, 0.48742898722362, "<unicode> <unicode> C",
                                      26.6179470195548, 26.6179470195548, 1, 0.305361646871023, 0.581279381167575,
                                      "<unicode> <unicode> D", 95.3067394783917, 5623.09762922511,
                                      59, 1.09336091561264, 0.325354329324674, "<unicode> Interaction terms",
                                      99.8983176712079, 1997.96635342416, 20, 1.14603559700957, 0.308276136943844,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>B", 47.1534853116117,
                                      707.302279674175, 15, 0.540945773161404, 0.914322220822236,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>C", 156.718073736802,
                                      783.590368684008, 5, 1.79787303113825, 0.115879874736062, "<unicode> <unicode> A<unicode><unicode><unicode>D",
                                      109.921618241654, 1319.05941889984, 12, 1.26102311152473, 0.246223149804816,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>C", 158.459000089108,
                                      633.836000356432, 4, 1.81784497479081, 0.12767721362142, "<unicode> <unicode> B<unicode><unicode><unicode>D",
                                      60.4477360621653, 181.343208186496, 3, 0.693457696794096, 0.557253731576649,
                                      "<unicode> <unicode> C<unicode><unicode><unicode>D", 87.1685992406162,
                                      14557.1560731829, 167, "", "", "Error", "", 21398.6857891343,
                                      239, "", "", "Total"))
})

test_that("18.2 Four factors 1x three, 1*two, 1*five and 1*six levels Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 100.622776305583, "", 9.85349697235174e-188, 0.602662838439455,
                                      "(Intercept)", 166.963631881033, "", "A1", 1.83923588891664,
                                      "", 0.174143056318661, 1.34759507426359, "A1",
                                      1.36482829600851, 1.66666666666667, "A2", -0.835238451083331,
                                      "", 0.53623469143814, 1.34759507426359, "A2",
                                      -0.619799275787465, 1.66666666666667, "A3", -3.86264354008332,
                                      "", 0.00468748678333847, 1.34759507426359, "A3",
                                      -2.86632358180302, 1.66666666666667, "A4", 0.0555922019166662,
                                      "", 0.967143561833919, 1.3475950742636, "A4",
                                      0.0412528978313794, 1.66666666666667, "A5", 1.81259895416668,
                                      "", 0.180428941403236, 1.3475950742636, "A5",
                                      1.34506202106533, 1.66666666666667, "B1", 0.0523020939999818,
                                      "", 0.965440495697373, 1.20532567687891, "B1",
                                      0.0433924996399428, 1.6, "B2", 0.382013101083338, "",
                                      0.751686764211576, 1.20532567687891, "B2", 0.31693766125727,
                                      1.6, "B3", -0.579240674333329, "", 0.631452667303152,
                                      1.20532567687891, "B3", -0.480567771387086, 1.6, "B4", -0.429925973291664,
                                      "", 0.721775184931635, 1.20532567687891, "B4",
                                      -0.356688637385475, 1.6, "C1", -1.16728803675001, "",
                                      0.265061764145456, 1.04384265601081, "C1", -1.11826052521264,
                                      1.5, "C2", -0.623949337416665, "", 0.550821319164731,
                                      1.04384265601081, "C2", -0.597742709424402, 1.5, "C3", 0.583777642916669,
                                      "", 0.576734705262861, 1.04384265601081, "C3",
                                      0.55925827475537, 1.5, "D1", -0.333028696333336, -0.666057392666672,
                                      0.58127938116757, 0.602662838439455, "D1", -0.552595373551962,
                                      1, "A1B1", 2.16192807399993, "", 0.423610190595182,
                                      2.69519014852719, "A1<unicode>B1", 0.802143060363045, 2.66666666666667,
                                      "A2B1", 2.48019585275001, "", 0.358779736176767,
                                      2.69519014852719, "A2<unicode>B1", 0.920230379331617, 2.66666666666667,
                                      "A3B1", -0.619076316999986, "", 0.818608543080568,
                                      2.69519014852719, "A3<unicode>B1", -0.229696712619065, 2.66666666666667,
                                      "A4B1", -0.0905169177499928, "", 0.973248499548591,
                                      2.69519014852719, "A4<unicode>B1", -0.0335846128702484, 2.66666666666667,
                                      "A5B1", 1.74193691500002, "", 0.518963756911622,
                                      2.69519014852719, "A5<unicode>B1", 0.646313179777656, 2.66666666666667,
                                      "A1B2", 0.29149603316668, "", 0.914003238284294,
                                      2.69519014852719, "A1<unicode>B2", 0.108154162453425, 2.66666666666667,
                                      "A2B2", -5.95875060058333, "", 0.0284025191983166,
                                      2.69519014852719, "A2<unicode>B2", -2.21088319272744, 2.66666666666667,
                                      "A3B2", 3.29672514216666, "", 0.222981792767448, 2.69519014852719,
                                      "A3<unicode>B2", 1.2231883319877, 2.66666666666667, "A4B2",
                                      1.48394661391667, "", 0.582650047089169, 2.69519014852719,
                                      "A4<unicode>B2", 0.550590693843097, 2.66666666666667, "A5B2",
                                      -1.88382994333334, "", 0.485549360509785, 2.69519014852719,
                                      "A5<unicode>B2", -0.698959939565961, 2.66666666666667, "A1B3",
                                      0.754560273583341, "", 0.779850444881491, 2.69519014852719,
                                      "A1<unicode>B3", 0.279965505957224, 2.66666666666667, "A2B3",
                                      5.56682459233334, "", 0.0404238914274163, 2.69519014852719,
                                      "A2<unicode>B3", 2.06546636250336, 2.66666666666667, "A3B3",
                                      -2.97992420741667, "", 0.270470365476904, 2.69519014852719,
                                      "A3<unicode>B3", -1.10564525810733, 2.66666666666667, "A4B3",
                                      -2.99322356066667, "", 0.268345762199821, 2.69519014852719,
                                      "A4<unicode>B3", -1.1105797349038, 2.66666666666667, "A5B3",
                                      -0.334861699166667, "", 0.901271360152021, 2.69519014852719,
                                      "A5<unicode>B3", -0.124244183420474, 2.66666666666667, "A1B4",
                                      1.23777494254168, "", 0.646649513420164, 2.69519014852719,
                                      "A1<unicode>B4", 0.459253289871988, 2.66666666666667, "A2B4",
                                      1.78441243504166, "", 0.508837065305229, 2.69519014852719,
                                      "A2<unicode>B4", 0.662072928701066, 2.66666666666667, "A3B4",
                                      -4.62143769970833, "", 0.0882556056894754, 2.69519014852719,
                                      "A3<unicode>B4", -1.71469820125076, 2.66666666666667, "A4B4",
                                      1.22935048954167, "", 0.648890866417959, 2.69519014852719,
                                      "A4<unicode>B4", 0.45612755382527, 2.66666666666667, "A5B4",
                                      -0.93506725895834, "", 0.729073753100948, 2.69519014852719,
                                      "A5<unicode>B4", -0.346939253792285, 2.66666666666667, "A1C1",
                                      -0.99604273775004, "", 0.67012220159439, 2.3341031366541,
                                      "A1<unicode>C1", -0.42673467256372, 2.5, "A2C1",
                                      -0.823248210749993, "", 0.724754891069772, 2.3341031366541,
                                      "A2<unicode>C1", -0.35270429906114, 2.5, "A3C1",
                                      -1.14437378974999, "", 0.624576363679346, 2.3341031366541,
                                      "A3<unicode>C1", -0.490284157447485, 2.5, "A4C1",
                                      1.14819040025, "", 0.623422378263534, 2.3341031366541,
                                      "A4<unicode>C1", 0.491919308199857, 2.5, "A5C1",
                                      1.38763077800001, "", 0.552980461517495, 2.3341031366541,
                                      "A5<unicode>C1", 0.594502769054651, 2.5, "A1C2",
                                      3.48527190391667, "", 0.137272948327096, 2.3341031366541,
                                      "A1<unicode>C2", 1.49319533022553, 2.5, "A2C2",
                                      0.572154478916669, "", 0.806658135402696, 2.3341031366541,
                                      "A2<unicode>C2", 0.245128190752035, 2.5, "A3C2",
                                      -1.82219269308334, "", 0.43609464383128, 2.3341031366541,
                                      "A3<unicode>C2", -0.780682166296826, 2.5, "A4C2",
                                      -4.03342838808333, "", 0.0858291754359795, 2.3341031366541,
                                      "A4<unicode>C2", -1.72804205810082, 2.5, "A5C2",
                                      1.54020670166667, "", 0.510245719182309, 2.3341031366541,
                                      "A5<unicode>C2", 0.659870884657877, 2.5, "A1C3",
                                      -2.36475511441665, "", 0.312462614462435, 2.3341031366541,
                                      "A1<unicode>C3", -1.01313222936948, 2.5, "A2C3",
                                      -0.354738748416669, "", 0.879385568836887, 2.3341031366541,
                                      "A2<unicode>C3", -0.151980751341255, 2.5, "A3C3",
                                      1.86947458958332, "", 0.424304905531446, 2.3341031366541,
                                      "A3<unicode>C3", 0.800939153127222, 2.5, "A4C3",
                                      0.386364076583335, "", 0.868727058993398, 2.3341031366541,
                                      "A4<unicode>C3", 0.165529993304915, 2.5, "A5C3",
                                      0.530487328333333, "", 0.820486560190045, 2.3341031366541,
                                      "A5<unicode>C3", 0.227276729979369, 2.5, "A1D1",
                                      -0.456940892666681, "", 0.734976379107704, 1.34759507426359,
                                      "A1<unicode>D1", -0.339078779221852, 1.66666666666667, "A2D1",
                                      -3.80250040316667, "", 0.00535694096718883, 1.34759507426359,
                                      "A2<unicode>D1", -2.82169360499079, 1.66666666666667, "A3D1",
                                      0.623309711333337, "", 0.644299887079111, 1.34759507426359,
                                      "A3<unicode>D1", 0.462534869143797, 1.66666666666667, "A4D1",
                                      1.34357639133334, "", 0.320198267338514, 1.34759507426359,
                                      "A4<unicode>D1", 0.997017885411571, 1.66666666666667, "A5D1",
                                      0.922293502083337, "", 0.494671561078099, 1.34759507426359,
                                      "A5<unicode>D1", 0.684399579441423, 1.66666666666667, "B1C1",
                                      0.611882882999964, "", 0.769816067486868, 2.08768531202162,
                                      "B1<unicode>C1", 0.293091530354948, 2.4, "B2C1", -0.958982909916653,
                                      "", 0.646578617499653, 2.08768531202162, "B2<unicode>C1",
                                      -0.459352233018308, 2.4, "B3C1", 0.234758471333341, "",
                                      0.910602325919279, 2.08768531202162, "B3<unicode>C1", 0.112449165581383,
                                      2.4, "B4C1", 0.960032864458338, "", 0.646218303899364,
                                      2.08768531202162, "B4<unicode>C1", 0.459855160607844, 2.4, "B1C2",
                                      0.258035162833336, "", 0.901781664781973, 2.08768531202162,
                                      "B1<unicode>C2", 0.123598686711776, 2.4, "B2C2", -2.56563291925,
                                      "", 0.220824442094974, 2.08768531202162, "B2<unicode>C2",
                                      -1.22893661438158, 2.4, "B3C2", 5.10555194116667, "",
                                      0.0155008840162766, 2.08768531202162, "B3<unicode>C2", 2.44555628751475,
                                      2.4, "B4C2", -3.13673013654166, "", 0.134858712443026,
                                      2.08768531202162, "B4<unicode>C2", -1.5024918355651, 2.4, "B1C3",
                                      -1.65977939249999, "", 0.42772258769392, 2.08768531202162,
                                      "B1<unicode>C3", -0.795033323720964, 2.4, "B2C3", -0.781744359583339,
                                      "", 0.708540821625709, 2.08768531202162, "B2<unicode>C3",
                                      -0.374455074757571, 2.4, "B3C3", 0.273118703333332, "",
                                      0.896072240065414, 2.08768531202162, "B3<unicode>C3", 0.130823693475553,
                                      2.4, "B4C3", 2.82049885312499, "", 0.178517471806308,
                                      2.08768531202162, "B4<unicode>C3", 1.35101724234183, 2.4, "B1D1",
                                      2.18756558174999, "", 0.0713310151267161, 1.20532567687891,
                                      "B1<unicode>D1", 1.81491660197143, 1.6, "B2D1", 1.76306185508334,
                                      "", 0.145421659921488, 1.20532567687891, "B2<unicode>D1",
                                      1.46272653848098, 1.6, "B3D1", -1.5651846845, "", 0.195886117667914,
                                      1.20532567687891, "B3<unicode>D1", -1.29855748908703, 1.6, "B4D1",
                                      -1.28248421887499, "", 0.288858114606009, 1.20532567687891,
                                      "B4<unicode>D1", -1.0640146837292, 1.6, "C1D1", 1.23298579583333,
                                      "", 0.23920315428995, 1.04384265601081, "C1<unicode>D1",
                                      1.18119889883151, 1.5, "C2D1", 0.373515440166671, "",
                                      0.720924381169575, 1.04384265601081, "C2<unicode>D1", 0.357827339221902,
                                      1.5, "C3D1", -0.613255965833333, "", 0.557662487616341,
                                      1.04384265601081, "C3<unicode>D1", -0.587498472400981, 1.5))
})

test_that("18.3 Four factors 1x three, 1*two, 1*five and 1*six levels Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1, "A1", 2, "A2", 3, "A3", 4, "A4", 5, "A5", 1, "B1", 2, "B2",
                                      3, "B3", 4, "B4", 1, "C1", 2, "C2", 3, "C3", 1, "D1"))
})

test_that("18.4 Four factors 1x three, 1*two, 1*five and 1*six levels Regression Equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 100.62  + 1.84 A1 - 0.84 A2 - 3.86 A3 + 0.06 A4 + 1.81 A5 + 0.05 B1 + 0.38 B2 - 0.58 B3 - 0.43 B4 - 1.17 C1 - 0.62 C2 + 0.58 C3 - 0.33 D1 + 2.16 A1B1 + 2.48 A2B1 - 0.62 A3B1 - 0.09 A4B1 + 1.74 A5B1 + 0.29 A1B2 - 5.96 A2B2 + 3.3 A3B2 + 1.48 A4B2 - 1.88 A5B2 + 0.75 A1B3 + 5.57 A2B3 - 2.98 A3B3 - 2.99 A4B3 - 0.33 A5B3 + 1.24 A1B4 + 1.78 A2B4 - 4.62 A3B4 + 1.23 A4B4 - 0.94 A5B4 - 1 A1C1 - 0.82 A2C1 - 1.14 A3C1 + 1.15 A4C1 + 1.39 A5C1 + 3.49 A1C2 + 0.57 A2C2 - 1.82 A3C2 - 4.03 A4C2 + 1.54 A5C2 - 2.36 A1C3 - 0.35 A2C3 + 1.87 A3C3 + 0.39 A4C3 + 0.53 A5C3 - 0.46 A1D1 - 3.8 A2D1 + 0.62 A3D1 + 1.34 A4D1 + 0.92 A5D1 + 0.61 B1C1 - 0.96 B2C1 + 0.23 B3C1 + 0.96 B4C1 + 0.26 B1C2 - 2.57 B2C2 + 5.11 B3C2 - 3.14 B4C2 - 1.66 B1C3 - 0.78 B2C3 + 0.27 B3C3 + 2.82 B4C3 + 2.19 B1D1 + 1.76 B2D1 - 1.57 B3D1 - 1.28 B4D1 + 1.23 C1D1 + 0.37 C2D1 - 0.61 C3D1"
                                 ))
})

test_that("18.5 Four factors 1x three, 1*two, 1*five and 1*six levels Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.0264217427274993, 0, 0.319717284667332, 9.3364125466164))
})

## RSM designs ####

### Three continuous predictors CCD (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- c("A", "B", "C")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/RSM3contCCD.csv", options)

test_that("19.1 Three continuous predictors CCD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(34.1178565694694, 307.060709125225, 9, 0.616408066834059, 0.760335807140908,
                                      "Model", 45.4136740271184, 136.241022081355, 3, 0.820489849879321,
                                      0.511712392048982, "<unicode> Linear terms", 0.647624788809821,
                                      0.647624788809821, 1, 0.0117006513375552, 0.91600080679181,
                                      "<unicode> <unicode> A", 110.228628924466, 110.228628924466,
                                      1, 1.99150306897945, 0.188530129971547, "<unicode> <unicode> B",
                                      25.3647683680789, 25.3647683680789, 1, 0.458265829320952, 0.513789823406216,
                                      "<unicode> <unicode> C", 33.5109524966996, 100.532857490099,
                                      3, 0.605443117570964, 0.62632461187679, "<unicode> Squared terms",
                                      23.0209343677797, 23.0209343677797, 1, 0.415919728763239, 0.533495302320221,
                                      "<unicode> <unicode> A^2", 71.1884410693395, 71.1884410693395,
                                      1, 1.28616313428521, 0.283211015769789, "<unicode> <unicode> B^2",
                                      0.0062058757947625, 0.0062058757947625, 1, 0.000112121694804385,
                                      0.991759824072754, "<unicode> <unicode> C^2", 23.4289431845907,
                                      70.2868295537722, 3, 0.4232912330519, 0.740491769215094, "<unicode> Interaction terms",
                                      24.8333207140014, 24.8333207140014, 1, 0.448664152837953, 0.518137155944881,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>B", 0.010619694879324,
                                      0.010619694879324, 1, 0.000191866261516248, 0.989220847538756,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>C", 45.4428891448914,
                                      45.4428891448914, 1, 0.821017680056229, 0.386194705961586, "<unicode> <unicode> B<unicode><unicode><unicode>C",
                                      55.3494647542537, 553.494647542537, 10, "", "", "Error",
                                      48.8613807093688, 244.306903546844, 5, 0.79015714009106, 0.598817547391391, "<unicode> Lack of fit",
                                      61.8375487991387, 309.187743995693, 5, "", "", "<unicode> Pure error", "",
                                      860.555356667762, 19, "", "", "Total"))
})

test_that("19.2 Three continuous predictors CCD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 101.126534122288, "", 1.35754827517153e-11, 3.02555115875388,
                                  "(Intercept)", 33.4241692888572, "", "A", -0.220389873736422,
                                  -0.440779747472844, 0.916000806791808, 2.03744839199981, "A",
                                  -0.108169549030935, 1, "B", 2.87525989685885, 5.75051979371769,
                                  0.188530129971547, 2.03744839199981, "B", 1.4112062460815, 1,
                                  "C", -1.37925750124087, -2.75851500248174, 0.513789823406216,
                                  2.03744839199981, "C", -0.676953343533327, 1, "A^2", 1.32028414200427,
                                  "", 0.53349530232022, 2.04721118835923, "A^2", 0.644918389227071,
                                  1.00961646248264, "B^2", -2.32172444992377, "", 0.283211015769789,
                                  2.04721118835923, "B^2", -1.13409132537252, 1.00961646248264,
                                  "C^2", -0.0216774140676994, "", 0.991759824072725, 2.04721118835923,
                                  "C^2", -0.0105887532224133, 1.00961646248264, "AB", -1.761864095,
                                  -3.52372819, 0.518137155944881, 2.63033896946415, "A<unicode>B",
                                  -0.669823971531291, 1, "AC", 0.0364343500000011, 0.0728687000000022,
                                  0.989220847538727, 2.63033896946415, "A<unicode>C", 0.0138515797480746,
                                  1, "BC", -2.3833508225, -4.766701645, 0.386194705961586, 2.63033896946415,
                                  "B<unicode>C", -0.906100259384263, 1))
})

test_that("19.3 Three continuous predictors CCD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 101.13 - 0.22 A + 2.88 B - 1.38 C + 1.32 A^2 - 2.32 B^2 - 0.02 C^2 - 1.76 AB + 0.04 AC - 2.38 BC"
                                 ))
})

test_that("19.4 Three continuous predictors CCD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.356816916827087, 7.43972208850934))
})


### Five continuous predictors CCD (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- c("A", "B", "C", "D", "E")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1"),
  list(predictors = "E", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
set.seed(123)
options$sumOfSquaresType <- "type3"
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/RSM5contCCD.csv", options)

test_that("20.1 Five continuous predictors CCD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(51.2266236551181, 1024.53247310236, 20, 0.418703250053446, 0.978214310267207,
                                      "Model", 68.2371595992377, 341.185797996188, 5, 0.557739676363815,
                                      0.731413705793992, "<unicode> Linear terms", 43.5159978609831,
                                      43.5159978609831, 1, 0.355680082614464, 0.554984654836325, "<unicode> <unicode> A",
                                      167.725674152279, 167.725674152279, 1, 1.37091379197208, 0.250040619119986,
                                      "<unicode> <unicode> B", 17.7431526190489, 17.7431526190489,
                                      1, 0.145024503621524, 0.705776826305417, "<unicode> <unicode> C",
                                      54.1622602726811, 54.1622602726811, 1, 0.442697815867989, 0.510447146810385,
                                      "<unicode> <unicode> D", 58.0387130911945, 58.0387130911945,
                                      1, 0.474382187743008, 0.495792171556951, "<unicode> <unicode> E",
                                      21.9537013544465, 109.768506772233, 5, 0.179439624397169, 0.968408887970918,
                                      "<unicode> Squared terms", 27.2974186686115, 27.2974186686115,
                                      1, 0.223116752561445, 0.639784215001193, "<unicode> <unicode> A^2",
                                      8.80938068797559, 8.80938068797559, 1, 0.0720038929336097, 0.790111496726485,
                                      "<unicode> <unicode> B^2", 13.8759183253928, 13.8759183253928,
                                      1, 0.113415479798807, 0.738421088882711, "<unicode> <unicode> C^2",
                                      19.7879088296081, 19.7879088296081, 1, 0.161737415967496, 0.690155047932803,
                                      "<unicode> <unicode> D^2", 42.6396333147809, 42.6396333147809,
                                      1, 0.348517075226023, 0.558975217166694, "<unicode> <unicode> E^2",
                                      57.3578168333943, 573.578168333943, 10, 0.468816849726402, 0.898097792725981,
                                      "<unicode> Interaction terms", 1.3469787771719, 1.3469787771719,
                                      1, 0.0110095952361003, 0.917069213512083, "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      6.16225756654512, 6.16225756654512, 1, 0.0503675059310901, 0.823808823720829,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>C", 23.1841269930401,
                                      23.1841269930401, 1, 0.189496566999841, 0.666169937690087, "<unicode> <unicode> A<unicode><unicode><unicode>D",
                                      9.31816109574629, 9.31816109574629, 1, 0.0761624338464623, 0.784287905909558,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>E", 57.1418482201193,
                                      57.1418482201193, 1, 0.467051619972113, 0.499117346598992, "<unicode> <unicode> B<unicode><unicode><unicode>C",
                                      1.710927412204, 1.710927412204, 1, 0.0139843467513747, 0.906582167574387,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>D", 156.341909645397,
                                      156.341909645397, 1, 1.27786805019209, 0.266445152501293, "<unicode> <unicode> B<unicode><unicode><unicode>E",
                                      284.888898875528, 284.888898875528, 1, 2.32855299358409, 0.136548146962589,
                                      "<unicode> <unicode> C<unicode><unicode><unicode>D", 19.0204310412573,
                                      19.0204310412573, 1, 0.15546439968421, 0.695903744576438, "<unicode> <unicode> C<unicode><unicode><unicode>E",
                                      14.4626287069341, 14.4626287069341, 1, 0.11821098506664, 0.733164116033324,
                                      "<unicode> <unicode> D<unicode><unicode><unicode>E", 122.345894493485,
                                      4037.414518285, 33, "", "", "Error",
                                      157.915713961015, 3474.14570714232, 22, 3.08391449909547, 0.0285138595953329, "<unicode> Lack of fit",
                                      51.2062555584249, 563.268811142674, 11, "", "", "<unicode> Pure error", "", 5061.94699138736, 53,
                                      "", "", "Total"))
})

test_that("20.2 Five continuous predictors CCD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 95.7137721498586, "", 1.41697458968158e-25, 3.17945282904517,
                                  "(Intercept)", 30.1038503466657, "", "A", 1.00369820969494,
                                  2.00739641938988, 0.554984654836324, 1.68295838189235, "A",
                                  0.596389203972093, 1, "B", 1.97050911987227, 3.94101823974453,
                                  0.250040619119986, 1.68295838189235, "B", 1.17086027858668,
                                  1, "C", 0.640905605769826, 1.28181121153965, 0.705776826305417,
                                  1.68295838189235, "C", 0.380820828765344, 1, "D", -1.11976545692704,
                                  -2.23953091385407, 0.510447146810384, 1.68295838189235, "D",
                                  -0.665355405680295, 1, "E", 1.15914445813947, 2.31828891627893,
                                  0.49579217155695, 1.68295838189235, "E", 0.68875408364888, 1,
                                  "A^2", 0.676630609752464, "", 0.639784215001194, 1.4324700503189,
                                  "A^2", 0.472352360596879, 1.00833812059514, "B^2", 0.384382440063385,
                                  "", 0.790111496726482, 1.4324700503189, "B^2", 0.268335411255413,
                                  1.00833812059514, "C^2", 0.482416016068628, "", 0.73842108888271,
                                  1.4324700503189, "C^2", 0.336772148193415, 1.00833812059514,
                                  "D^2", -0.57609061563766, "", 0.690155047932804, 1.43247005031891,
                                  "D^2", -0.402165906023241, 1.00833812059514, "E^2", 0.845663489789393,
                                  "", 0.558975217166694, 1.4324700503189, "E^2", 0.590353347772351,
                                  1.00833812059514, "AB", 0.205165998124996, 0.410331996249991,
                                  0.917069213512079, 1.95532841306042, "A<unicode>B", 0.104926618339206,
                                  1, "AC", -0.438828609999998, -0.877657219999997, 0.823808823720831,
                                  1.95532841306042, "A<unicode>C", -0.224427061494573, 1, "AD",
                                  -0.851177988750004, -1.70235597750001, 0.666169937690088, 1.95532841306042,
                                  "A<unicode>D", -0.43531203406274, 1, "AE", -0.539622584999997,
                                  -1.07924516999999, 0.784287905909556, 1.95532841306042, "A<unicode>E",
                                  -0.275975422540603, 1, "BC", -1.3362944125, -2.672588825, 0.499117346598993,
                                  1.95532841306042, "B<unicode>C", -0.683411749951749, 1, "BD",
                                  -0.231228202499996, -0.462456404999993, 0.906582167574383, 1.95532841306042,
                                  "B<unicode>D", -0.118255430113699, 1, "BE", 2.210358495, 4.42071699,
                                  0.266445152501293, 1.95532841306042, "B<unicode>E", 1.13042825963972,
                                  1, "CD", -2.983752350625, -5.96750470125, 0.136548146962589,
                                  1.95532841306042, "C<unicode>D", -1.52595969592388, 1, "CE",
                                  -0.770965933124993, -1.54193186624999, 0.695903744576438, 1.95532841306042,
                                  "C<unicode>E", -0.394289740779811, 1, "DE", 0.672277581874996,
                                  1.34455516374999, 0.733164116033323, 1.95532841306042, "D<unicode>E",
                                  0.343818244231805, 1))
})

test_that("20.3 Five continuous predictors CCD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 95.71 + 1 A + 1.97 B + 0.64 C - 1.12 D + 1.16 E + 0.68 A^2 + 0.38 B^2 + 0.48 C^2 - 0.58 D^2 + 0.85 E^2 + 0.21 AB - 0.44 AC - 0.85 AD - 0.54 AE - 1.34 BC - 0.23 BD + 2.21 BE - 2.98 CD - 0.77 CE + 0.67 DE"
                                 ))
})

test_that("20.4 Five continuous predictors CCD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.202398894110419, 11.0610078425741))
})


### Three continuous and two categorical predictors CCD (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- c("A", "B", "C")
options$fixedFactorsResponseSurface <- c("D", "E")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "1", highValue = "2"),
  list(predictors = "E", lowValue = "1", highValue = "2")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/RSM3cont2discCCD.csv", options)

test_that("21.1 Three continuous and two categorical predictors CCD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(73.948307450481, 1331.06953410866, 18, 0.864187587343274, 0.620840625690328,
                                      "Model", 25.8078754136362, 129.039377068181, 5, 0.301600487652825,
                                      0.910064235208645, "<unicode> Linear terms", 1.03353865663394,
                                      1.03353865663394, 1, 0.0120783194219908, 0.912848334563602,
                                      "<unicode> <unicode> A", 28.7652355681139, 28.7652355681139,
                                      1, 0.336161304863071, 0.564188827319796, "<unicode> <unicode> B",
                                      2.50518730405929, 2.50518730405929, 1, 0.0292765561076262, 0.86470835745907,
                                      "<unicode> <unicode> C", 25.8844577816353, 25.8844577816353,
                                      1, 0.302495457857227, 0.58433051029605, "<unicode> <unicode> D",
                                      70.8509577577415, 70.8509577577415, 1, 0.827990800014241, 0.366435695900971,
                                      "<unicode> <unicode> E", 102.426712769601, 307.280138308804,
                                      3, 1.19699688660404, 0.318494879401378, "<unicode> Squared terms",
                                      120.841719383847, 120.841719383847, 1, 1.41220154355352, 0.239297377175187,
                                      "<unicode> <unicode> A^2", 10.2525983748001, 10.2525983748001,
                                      1, 0.119815700439813, 0.730425539896361, "<unicode> <unicode> B^2",
                                      154.431293403586, 154.431293403586, 1, 1.80474187250486, 0.184116818332041,
                                      "<unicode> <unicode> C^2", 89.4750018731667, 894.750018731667,
                                      10, 1.04563834741026, 0.417493076683069, "<unicode> Interaction terms",
                                      164.019124783417, 164.019124783417, 1, 1.91678885713042, 0.171254881209314,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>B", 2.14773960622188,
                                      2.14773960622188, 1, 0.0250992885778402, 0.874643231973497,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>C", 68.6740245803558,
                                      68.6740245803558, 1, 0.802550344441512, 0.373853640532772, "<unicode> <unicode> A<unicode><unicode><unicode>D",
                                      39.9032899147651, 39.9032899147651, 1, 0.466324775067935, 0.497268202585991,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>E", 81.4255399388621,
                                      81.4255399388621, 1, 0.951569323679374, 0.333172860185823, "<unicode> <unicode> B<unicode><unicode><unicode>C",
                                      30.9515833689429, 30.9515833689429, 1, 0.361711783247677, 0.54978573411972,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>D", 2.77314757882505,
                                      2.77314757882505, 1, 0.0324080401312291, 0.857731743254824,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>E", 415.582646863043,
                                      415.582646863043, 1, 4.85665429428255, 0.0313242695622218, "<unicode> <unicode> C<unicode><unicode><unicode>D",
                                      0.000585072983085411, 0.000585072983085411, 1, 6.83738177524744e-06,
                                      0.997922195618352, "<unicode> <unicode> C<unicode><unicode><unicode>E",
                                      89.272337024252, 89.272337024252, 1, 1.0432699301623, 0.311096028475122,
                                      "<unicode> <unicode> D<unicode><unicode><unicode>E", 85.5697403359106,
                                      5219.75416049055, 61, "", "", "Error",
                                      94.2142915480024, 3862.7859534681, 41, 1.38859983690751, 0.217045590170124, "<unicode> Lack of fit",
                                      67.8484103511223, 1356.96820702245, 20, "", "", "<unicode> Pure error", "", 6550.82369459921,
                                      79, "", "", "Total"))
})

test_that("21.2 Three continuous and two categorical predictors CCD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 99.3627387297987, "", 1.21502530331299e-52, 1.88095280770782,
                                  "(Intercept)", 52.8257478457873, "", "A", -0.139207704143692,
                                  -0.278415408287385, 0.9128483345636, 1.26665988192056, "A",
                                  -0.109901407734348, 1, "B", 0.734402042543345, 1.46880408508669,
                                  0.564188827319793, 1.26665988192056, "B", 0.579794191815575,
                                  1, "C", 0.216730488382614, 0.433460976765229, 0.864708357459063,
                                  1.26665988192056, "C", 0.171103933641601, 1, "D", 0.568819586750001,
                                  1.1376391735, 0.58433051029605, 1.03422519510931, "D", 0.549995870763797,
                                  1, "E", -0.941082872000001, -1.882165744, 0.366435695900971,
                                  1.03422519510931, "E", -0.909939998029674, 1, "A^2", -1.51246170038837,
                                  "", 0.239297377175186, 1.27272930803825, "A^2", -1.18836086419636,
                                  1.00961646248264, "B^2", -0.440547671887108, "", 0.730425539896366,
                                  1.27272930803825, "B^2", -0.34614404579569, 1.00961646248264,
                                  "C^2", 1.70979322697661, "", 0.184116818332041, 1.27272930803825,
                                  "C^2", 1.34340681571327, 1.00961646248264, "AB", 2.263978279375,
                                  4.52795655875, 0.171254881209314, 1.63525361503872, "A<unicode>B",
                                  1.38448143979268, 1, "AC", 0.259069223750001, 0.518138447500003,
                                  0.874643231973502, 1.63525361503872, "A<unicode>C", 0.158427549933205,
                                  1, "AD", -1.13473946230355, -2.26947892460711, 0.373853640532771,
                                  1.26665988192056, "A<unicode>D", -0.895851742444872, 1, "AE",
                                  0.864976404004672, 1.72995280800934, 0.497268202585988, 1.26665988192056,
                                  "A<unicode>E", 0.682879766187241, 1, "BC", 1.59516398, 3.19032796,
                                  0.333172860185824, 1.63525361503872, "B<unicode>C", 0.975484148348589,
                                  1, "BD", 0.761800658983606, 1.52360131796721, 0.549785734119722,
                                  1.26665988192056, "B<unicode>D", 0.601424794340634, 1, "BE",
                                  -0.228027066190016, -0.456054132380032, 0.857731743254818, 1.26665988192056,
                                  "B<unicode>E", -0.1800223323125, 1, "CD", 2.79144201533625,
                                  5.5828840306725, 0.0313242695622218, 1.26665988192056, "C<unicode>D",
                                  2.20378181639711, 1, "CE", 0.00331211136367841, 0.00662422272735682,
                                  0.997922195618131, 1.26665988192056, "C<unicode>E", 0.00261483876686491,
                                  1, "DE", 1.0563636745, 2.112727349, 0.311096028475123, 1.03422519510931,
                                  "D<unicode>E", 1.02140585966711, 1))
})

test_that("21.3 Three continuous and two categorical predictors CCD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 99.36 - 0.14 A + 0.73 B + 0.22 C + 0.57 D - 0.94 E - 1.51 A^2 - 0.44 B^2 + 1.71 C^2 + 2.26 AB + 0.26 AC - 1.13 AD + 0.86 AE + 1.6 BC + 0.76 BD - 0.23 BE + 2.79 CD - 0 CE + 1.06 DE"
                                 ))
})

test_that("21.4 Three continuous and two categorical predictors CCD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.203191170479226, 9.25039136122957))
})

### Four continuous and one categorical predictor CCD (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- c("A", "B", "C", "D")
options$fixedFactorsResponseSurface <- c("E")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1"),
  list(predictors = "E", lowValue = "1", highValue = "2")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/RSM4cont1discCCD.csv", options)

test_that("22.1 Four continuous and one categorical predictor CCD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(112.92241532438, 2145.52589116322, 19, 1.73665297221493, 0.0703038111396155,
                                      "Model", 161.397792541408, 806.988962707039, 5, 2.48216401784181,
                                      0.0475578933956085, "<unicode> Linear terms", 376.76714524218,
                                      376.76714524218, 1, 5.79436581070454, 0.0207840043184291, "<unicode> <unicode> A",
                                      69.4774594300852, 69.4774594300852, 1, 1.06850562906043, 0.307492657895273,
                                      "<unicode> <unicode> B", 168.13355100747, 168.13355100747, 1,
                                      2.58575438939564, 0.115694828056361, "<unicode> <unicode> C",
                                      57.115010048984, 57.115010048984, 1, 0.87838142387164, 0.354270007041142,
                                      "<unicode> <unicode> D", 135.495796978318, 135.495796978318,
                                      1, 2.08381283617676, 0.156654702711686, "<unicode> <unicode> E",
                                      30.7005603500291, 122.802241400117, 4, 0.472149123160235, 0.755841970405402,
                                      "<unicode> Squared terms", 6.93860397448543, 6.93860397448543,
                                      1, 0.106709967022029, 0.745624547672554, "<unicode> <unicode> A^2",
                                      96.8797300099845, 96.8797300099845, 1, 1.48992979459318, 0.229374281402984,
                                      "<unicode> <unicode> B^2", 15.1202574310955, 15.1202574310955,
                                      1, 0.232537002799104, 0.632277359946838, "<unicode> <unicode> C^2",
                                      1.67406019349573, 1.67406019349573, 1, 0.0257456555666976, 0.873330637626099,
                                      "<unicode> <unicode> D^2", 121.573468705607, 1215.73468705607,
                                      10, 1.86969898902337, 0.0791297942950198, "<unicode> Interaction terms",
                                      304.703219754008, 304.703219754008, 1, 4.68608248157981, 0.0364318452393385,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>B", 111.675477411698,
                                      111.675477411698, 1, 1.71747610262703, 0.197493536979093, "<unicode> <unicode> A<unicode><unicode><unicode>C",
                                      38.1410888614778, 38.1410888614778, 1, 0.58657827274173, 0.448241439165348,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>D", 229.653138285243,
                                      229.653138285243, 1, 3.53187455330178, 0.0674989393565676, "<unicode> <unicode> A<unicode><unicode><unicode>E",
                                      11.5900152530921, 11.5900152530921, 1, 0.178244809761461, 0.675146700686413,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>C", 60.9783696093709,
                                      60.9783696093709, 1, 0.937796685615801, 0.33866437428897, "<unicode> <unicode> B<unicode><unicode><unicode>D",
                                      145.83351421438, 145.83351421438, 1, 2.2427983423967, 0.142088256074661,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>E", 0.305054234760973,
                                      0.305054234760973, 1, 0.00469148080088946, 0.945733347959428,
                                      "<unicode> <unicode> C<unicode><unicode><unicode>D", 25.2672062937827,
                                      25.2672062937827, 1, 0.388588649858534, 0.53658076120345, "<unicode> <unicode> C<unicode><unicode><unicode>E",
                                      287.587603138256, 287.587603138256, 1, 4.42285851155001, 0.0417985945131366,
                                      "<unicode> <unicode> D<unicode><unicode><unicode>E", 65.023016763308,
                                      2600.92067053232, 40, "", "", "Error",
                                      73.5787031530137, 2207.36109459041, 30, 1.86956963191446, 0.148447596110743, "<unicode> Lack of fit",
                                      39.3559575941915, 393.559575941915, 10, "", "", "<unicode> Pure error", "", 4746.44656169555,
                                      59, "", "", "Total"))
})

test_that("22.2 Four continuous and one categorical predictor CCD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 97.9076142108333, "", 9.88257161322062e-35, 2.32778537031997,
                                  "(Intercept)", 42.0604130686565, "", "A", -2.80166299291666,
                                  -5.60332598583333, 0.020784004318429, 1.16389268515998, "A",
                                  -2.40714889666272, 1, "B", 1.203098945, 2.40619788999999, 0.307492657895274,
                                  1.16389268515998, "B", 1.03368545944133, 1, "C", 1.87157215,
                                  3.7431443, 0.115694828056362, 1.16389268515998, "C", 1.60802810590973,
                                  1, "D", 1.09082356166667, 2.18164712333334, 0.354270007041142,
                                  1.16389268515998, "D", 0.937220050933417, 1, "E", 1.50275190333333,
                                  3.00550380666667, 0.156654702711686, 1.04101726501299, "E",
                                  1.44354176807488, 1, "A^2", -0.355647252604167, "", 0.745624547672552,
                                  1.08872191571025, "A^2", -0.326664915505216, 1.05, "B^2", 1.32892315239583,
                                  "", 0.229374281402984, 1.08872191571025, "B^2", 1.22062680397949,
                                  1.05, "C^2", 0.525004469270834, "", 0.632277359946836, 1.08872191571025,
                                  "C^2", 0.482220906638345, 1.05, "D^2", 0.174690361145833, "",
                                  0.873330637626108, 1.08872191571025, "D^2", 0.16045452803425,
                                  1.05, "AB", -3.085769858125, -6.17153971625, 0.0364318452393384,
                                  1.42547159699988, "A<unicode>B", -2.16473612285189, 1, "AC",
                                  1.8681163425, 3.73623268499999, 0.197493536979093, 1.42547159699988,
                                  "A<unicode>C", 1.31052512475993, 1, "AD", 1.091745861875, 2.18349172375,
                                  0.448241439165348, 1.42547159699988, "A<unicode>D", 0.765883981254166,
                                  1, "AE", -2.18733636666667, -4.37467273333334, 0.0674989393565679,
                                  1.16389268515998, "A<unicode>E", -1.87932821862009, 1, "BC",
                                  -0.601820551874999, -1.20364110375, 0.675146700686413, 1.42547159699988,
                                  "B<unicode>C", -0.422190489899359, 1, "BD", -1.380425315, -2.76085063,
                                  0.33866437428897, 1.42547159699988, "B<unicode>D", -0.968399032225768,
                                  1, "BE", -1.74304280291666, -3.48608560583333, 0.142088256074661,
                                  1.16389268515998, "B<unicode>E", -1.49759752350112, 1, "CD",
                                  0.097636800624997, 0.195273601249994, 0.945733347959414, 1.42547159699988,
                                  "C<unicode>D", 0.0684943851778517, 1, "CE", 0.72553437625, 1.4510687525,
                                  0.536580761203449, 1.16389268515998, "C<unicode>E", 0.623368791213144,
                                  1, "DE", -2.44773536125, -4.8954707225, 0.0417985945131366,
                                  1.16389268515998, "D<unicode>E", -2.10305932192842, 1))
})

test_that("22.3 Four continuous and one categorical predictor CCD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 97.91 - 2.8 A + 1.2 B + 1.87 C + 1.09 D + 1.5 E - 0.36 A^2 + 1.33 B^2 + 0.53 C^2 + 0.17 D^2 - 3.09 AB + 1.87 AC + 1.09 AD - 2.19 AE - 0.6 BC - 1.38 BD - 1.74 BE + 0.1 CD + 0.73 CE - 2.45 DE"
                                 ))
})

test_that("22.4 Four continuous and one categorical predictor CCD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.191741034230725, 0, 0.452027819817441, 8.06368506101944))
})

### Three continuous predictors BBD (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- c("A", "B", "C")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/RSM3contBBD.csv", options)

test_that("23.1 Three continuous predictors BBD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(111.926210923268, 1007.33589830942, 9, 2.0081737461687, 0.22902270827203,
                                      "Model", 92.982235243, 278.946705729, 3, 1.66828200592875, 0.287485126258666,
                                      "<unicode> Linear terms", 161.292756283381, 161.292756283381,
                                      1, 2.89390551099354, 0.14965508320902, "<unicode> <unicode> A",
                                      114.132490343793, 114.132490343793, 1, 2.04775868675108, 0.211839968723496,
                                      "<unicode> <unicode> B", 3.52145910182577, 3.52145910182577,
                                      1, 0.0631818200416107, 0.811539615969981, "<unicode> <unicode> C",
                                      178.524788483414, 535.574365450243, 3, 3.20308165813359, 0.121205430425785,
                                      "<unicode> Squared terms", 407.920784372129, 407.920784372129,
                                      1, 7.31889164240753, 0.0425117691577854, "<unicode> <unicode> A^2",
                                      161.545782081756, 161.545782081756, 1, 2.8984452855576, 0.149397975249734,
                                      "<unicode> <unicode> B^2", 15.256739989772, 15.256739989772,
                                      1, 0.273735566020244, 0.623186909931675, "<unicode> <unicode> C^2",
                                      64.2716090433905, 192.814827130172, 3, 1.15315757444375, 0.413550242404294,
                                      "<unicode> Interaction terms", 138.590143539917, 138.590143539917,
                                      1, 2.48657651714316, 0.175646568137584, "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      1.37244973825602, 1.37244973825602, 1, 0.0246244155820777, 0.8814462450247,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>C", 52.852233851999,
                                      52.852233851999, 1, 0.948271790606002, 0.374883301192008, "<unicode> <unicode> B<unicode><unicode><unicode>C",
                                      55.7353222731884, 278.676611365942, 5, "", "", "Error",
                                      58.3840378701924, 175.152113610577, 3, 1.12792699575627, 0.501721335031091, "<unicode> Lack of fit",
                                      51.7622488776824, 103.524497755365, 2, "", "", "<unicode> Pure error", "",
                                      1286.01250967536, 14, "", "", "Total"))
})

test_that("23.2 Three continuous predictors BBD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 90.170651, "", 4.6230339293677e-06, 4.31027154106669,
                                  "(Intercept)", 20.9199467228194, "", "A", -4.49016642624999,
                                  -8.98033285249999, 0.14965508320902, 2.63949148211328, "A",
                                  -1.70114829188802, 1, "B", 3.7771101775, 7.55422035499999, 0.211839968723496,
                                  2.63949148211328, "B", 1.4309991917367, 1, "C", 0.663462423749997,
                                  1.32692484749999, 0.811539615969981, 2.63949148211328, "C",
                                  0.25135994120307, 1, "A^2", 10.5108774975, "", 0.0425117691577854,
                                  3.88522626312229, "A^2", 2.70534501356251, 1.01111111111111,
                                  "B^2", 6.61452814999999, "", 0.149397975249734, 3.88522626312229,
                                  "B^2", 1.70248209551748, 1.01111111111111, "C^2", 2.0327404525,
                                  "", 0.623186909931675, 3.88522626312229, "C^2", 0.523197444584971,
                                  1.01111111111111, "AB", -5.8862157525, -11.772431505, 0.175646568137584,
                                  3.73280465177286, "A<unicode>B", -1.57688823863429, 1, "AC",
                                  -0.585758000000002, -1.171516, 0.881446245024701, 3.73280465177286,
                                  "A<unicode>C", -0.156921686143367, 1, "BC", 3.6349770925, 7.269954185,
                                  0.374883301192008, 3.73280465177286, "B<unicode>C", 0.973792478203648,
                                  1))
})

test_that("23.3 Three continuous predictors BBD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 90.17 - 4.49 A + 3.78 B + 0.66 C + 10.51 A^2 + 6.61 B^2 + 2.03 C^2 - 5.89 AB - 0.59 AC + 3.63 BC"
                                 ))
})

test_that("23.4 Three continuous predictors BBD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.393245006596696, 0, 0.783301788070249, 7.46560930354572))
})

### Four continuous predictors BBD (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- c("A", "B", "C", "D")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/RSM4contBBD.csv", options)

test_that("24.1 Four continuous predictors BBD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(85.6422295895229, 1198.99121425332, 14, 1.28476946363585, 0.335258891930066,
                                      "Model", 96.6227660374422, 386.491064149769, 4, 1.44949495000214,
                                      0.277562939942223, "<unicode> Linear terms", 158.15740784502,
                                      158.15740784502, 1, 2.37261230844861, 0.149425279207314, "<unicode> <unicode> A",
                                      141.429572917864, 141.429572917864, 1, 2.12166821684615, 0.170891581643576,
                                      "<unicode> <unicode> B", 0.310224212911066, 0.310224212911066,
                                      1, 0.00465385590191786, 0.946734703534669, "<unicode> <unicode> C",
                                      86.5938591739733, 86.5938591739733, 1, 1.29904541881187, 0.276627249732825,
                                      "<unicode> <unicode> D", 84.8911814030518, 339.564725612207,
                                      4, 1.27350254799947, 0.333669283994054, "<unicode> Squared terms",
                                      127.346622042302, 127.346622042302, 1, 1.91040158670907, 0.192104702264582,
                                      "<unicode> <unicode> A^2", 36.6285498239364, 36.6285498239364,
                                      1, 0.549486422021116, 0.472785445212419, "<unicode> <unicode> B^2",
                                      58.4510180703604, 58.4510180703604, 1, 0.876858104876026, 0.367527083778928,
                                      "<unicode> <unicode> C^2", 8.76109469016683, 8.76109469016683,
                                      1, 0.131430335009933, 0.723258299307617, "<unicode> <unicode> D^2",
                                      78.8225707485573, 472.935424491344, 6, 1.18246374981592, 0.377529731024294,
                                      "<unicode> Interaction terms", 19.3381716403283, 19.3381716403283,
                                      1, 0.290103288122266, 0.600003542981557, "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      191.360390164568, 191.360390164568, 1, 2.87070977730543, 0.115976802494062,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>C", 66.826037105242,
                                      66.826037105242, 1, 1.00249669187868, 0.336469973222274, "<unicode> <unicode> A<unicode><unicode><unicode>D",
                                      4.41153859417568, 4.41153859417568, 1, 0.0661800854626668, 0.80134017944043,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>C", 190.244330544465,
                                      190.244330544465, 1, 2.85396711044145, 0.116939413446734, "<unicode> <unicode> B<unicode><unicode><unicode>D",
                                      0.754956442564435, 0.754956442564435, 1, 0.0113255456850063,
                                      0.91700630379072, "<unicode> <unicode> C<unicode><unicode><unicode>D",
                                      66.6596086018096, 799.915303221715, 12, "", "", "Error",
                                      75.4932933109536, 754.932933109537, 10, 3.35657250263535, 0.251275869595491, "<unicode> Lack of fit",
                                      22.4911850560896, 44.9823701121793, 2, "", "", "<unicode> Pure error", "",
                                      1998.90651747504, 26, "", "", "Total"))
})

test_that("24.2 Four continuous predictors BBD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 104.898052433333, "", 3.99668370301669e-11, 4.71379566102908,
                                  "(Intercept)", 22.2534152892051, "", "A", -3.63039722166666,
                                  -7.26079444333332, 0.149425279207315, 2.35689783051454, "A",
                                  -1.54032863650865, 1, "B", -3.43304496666666, -6.86608993333332,
                                  0.170891581643576, 2.35689783051454, "B", -1.45659473322065,
                                  1, "C", -0.160785626666668, -0.321571253333336, 0.946734703534665,
                                  2.35689783051454, "C", -0.0682191754708207, 1, "D", 2.68629018,
                                  5.37258036, 0.276627249732826, 2.35689783051454, "D", 1.13975673668194,
                                  1, "A^2", 4.88646003083333, "", 0.192104702264582, 3.53534674577181,
                                  "A^2", 1.38217277744465, 1.25, "B^2", -2.62065890416667, "",
                                  0.47278544521242, 3.53534674577181, "B^2", -0.741273513637925,
                                  1.25, "C^2", -3.31052350666666, "", 0.36752708377893, 3.53534674577181,
                                  "C^2", -0.936407018809674, 1.25, "D^2", -1.28168063666666, "",
                                  0.723258299307619, 3.53534674577181, "D^2", -0.362533219181265,
                                  1.25, "AB", 2.19875940249998, 4.39751880499997, 0.600003542981556,
                                  4.08226679070004, "A<unicode>B", 0.538612372789808, 1, "AC",
                                  -6.9166536375, -13.833307275, 0.115976802494062, 4.08226679070004,
                                  "A<unicode>C", -1.6943169058076, 1, "AD", -4.087359695, -8.17471939000001,
                                  0.336469973222274, 4.08226679070004, "A<unicode>D", -1.00124756772673,
                                  1, "BC", 1.05018315, 2.10036629999999, 0.80134017944043, 4.08226679070004,
                                  "B<unicode>C", 0.257254903670788, 1, "BD", 6.8964543525, 13.792908705,
                                  0.116939413446734, 4.08226679070004, "B<unicode>D", 1.689368849731,
                                  1, "CD", -0.434441147499996, -0.868882294999991, 0.917006303790719,
                                  4.08226679070004, "C<unicode>D", -0.106421547089894, 1))
})

test_that("24.3 Four continuous predictors BBD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 104.9 - 3.63 A - 3.43 B - 0.16 C + 2.69 D + 4.89 A^2 - 2.62 B^2 - 3.31 C^2 - 1.28 D^2 + 2.2 AB - 6.92 AC - 4.09 AD + 1.05 BC + 6.9 BD - 0.43 CD"
                                 ))
})

test_that("24.4 Four continuous predictors BBD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.132951036731663, 0, 0.599823555414614, 8.16453358140008))
})

### Five continuous predictors BBD (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- c("A", "B", "C", "D", "E")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1"),
  list(predictors = "E", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/RSM5contBBD.csv", options)

test_that("25.1 Five continuous predictors BBD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(72.2692213467526, 1445.38442693505, 20, 1.09944978476167, 0.406271561201731,
                                      "Model", 111.736097179475, 558.680485897376, 5, 1.6998692625267,
                                      0.171465533129427, "<unicode> Linear terms", 129.046322149616,
                                      129.046322149616, 1, 1.96321405527439, 0.173462017177071, "<unicode> <unicode> A",
                                      9.53159669575598, 9.53159669575598, 1, 0.145006570436155, 0.706570367047832,
                                      "<unicode> <unicode> B", 0.333181436287987, 0.333181436287987,
                                      1, 0.00506877273045189, 0.943808804277179, "<unicode> <unicode> C",
                                      238.325047314577, 238.325047314577, 1, 3.62569870119544, 0.0684640958200898,
                                      "<unicode> <unicode> D", 181.444338301139, 181.444338301139,
                                      1, 2.76035821299705, 0.109117645393389, "<unicode> <unicode> E",
                                      63.7216727087167, 318.608363543583, 5, 0.969413784162768, 0.455349336006181,
                                      "<unicode> Squared terms", 0.0157157943820039, 0.0157157943820039,
                                      1, 0.000239088320431022, 0.987785956694379, "<unicode> <unicode> A^2",
                                      9.32796249475496, 9.32796249475496, 1, 0.141908632278132, 0.709569400869395,
                                      "<unicode> <unicode> B^2", 37.7049176873545, 37.7049176873545,
                                      1, 0.573614366715204, 0.455905961439862, "<unicode> <unicode> C^2",
                                      176.000016795467, 176.000016795467, 1, 2.67753238485005, 0.114302304857156,
                                      "<unicode> <unicode> D^2", 25.0839049573867, 25.0839049573867,
                                      1, 0.38160773552627, 0.542330859706051, "<unicode> <unicode> E^2",
                                      56.8095577494093, 568.095577494093, 10, 0.864258046178607, 0.576238489984948,
                                      "<unicode> Interaction terms", 27.2991735142916, 27.2991735142916,
                                      1, 0.415309171527528, 0.525156562174539, "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      0.757667134078247, 0.757667134078247, 1, 0.0115265800842996,
                                      0.915358836060124, "<unicode> <unicode> A<unicode><unicode><unicode>C",
                                      104.632102931823, 104.632102931823, 1, 1.59179441681812, 0.218715160783781,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>D", 66.6342362765354,
                                      66.6342362765354, 1, 1.01372334400123, 0.323658767224049, "<unicode> <unicode> A<unicode><unicode><unicode>E",
                                      14.9529347898301, 14.9529347898301, 1, 0.227482746179785, 0.637539532807536,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>C", 93.2070462332465,
                                      93.2070462332465, 1, 1.41798216460262, 0.244919918111232, "<unicode> <unicode> B<unicode><unicode><unicode>D",
                                      29.4735542921594, 29.4735542921594, 1, 0.448388571494304, 0.509239032472825,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>E", 9.70816249800328,
                                      9.70816249800328, 1, 0.147692710256946, 0.703999664080917, "<unicode> <unicode> C<unicode><unicode><unicode>D",
                                      211.413343349594, 211.413343349594, 1, 3.21628420107367, 0.0850160563448271,
                                      "<unicode> <unicode> C<unicode><unicode><unicode>E", 10.0173564745314,
                                      10.0173564745314, 1, 0.152396555747579, 0.699562125344016, "<unicode> <unicode> D<unicode><unicode><unicode>E",
                                      65.7321710808453, 1643.30427702113, 25, "", "", "Error",
                                      65.8215531107329, 1316.43106221466, 20, 1.0068361390471, 0.553262684173187, "<unicode> Lack of fit",
                                      65.3746429612948, 326.873214806474, 5, "", "", "<unicode> Pure error", "",
                                      3088.68870395618, 45, "", "", "Total"))
})

test_that("25.2 Five continuous predictors BBD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 99.5499281533334, "", 3.75552239017416e-21, 3.30988849461844,
                                  "(Intercept)", 30.0765201955268, "", "A", -2.83996393187502,
                                  -5.67992786375004, 0.173462017177071, 2.02688447933098, "A",
                                  -1.4011474066901, 1, "B", 0.771832101874981, 1.54366420374996,
                                  0.706570367047831, 2.02688447933098, "B", 0.380797282600803,
                                  1, "C", 0.144304676874998, 0.288609353749995, 0.943808804277181,
                                  2.02688447933098, "C", 0.071195313964133, 1, "D", -3.8594449675,
                                  -7.718889935, 0.0684640958200898, 2.02688447933098, "D", -1.90412675554844,
                                  1, "E", -3.367531906875, -6.73506381375, 0.109117645393389,
                                  2.02688447933098, "E", -1.66143257852886, 1, "A^2", 0.0424354581250189,
                                  "", 0.987785956694349, 2.74441455864091, "A^2", 0.0154624810568101,
                                  1.19565217391304, "B^2", 1.03384188145836, "", 0.709569400869393,
                                  2.74441455864091, "B^2", 0.376707621741496, 1.19565217391304,
                                  "C^2", -2.07854640354168, "", 0.455905961439862, 2.74441455864091,
                                  "C^2", -0.757373333776153, 1.19565217391304, "D^2", -4.49073140937501,
                                  "", 0.114302304857156, 2.74441455864091, "D^2", -1.63631671287989,
                                  1.19565217391304, "E^2", 1.69534581812499, "", 0.54233085970605,
                                  2.74441455864091, "E^2", 0.617744069600244, 1.19565217391304,
                                  "AB", -2.61243054999993, -5.22486109999985, 0.525156562174539,
                                  4.05376895866197, "A<unicode>B", -0.644444855303795, 1, "AC",
                                  0.435220385, 0.87044077, 0.915358836060127, 4.05376895866197,
                                  "A<unicode>C", 0.107361911701957, 1, "AD", -5.1144917375, -10.228983475,
                                  0.218715160783781, 4.05376895866197, "A<unicode>D", -1.26166335320406,
                                  1, "AE", -4.08148981, -8.16297962, 0.323658767224049, 4.05376895866197,
                                  "A<unicode>E", -1.00683829088947, 1, "BC", -1.93345124, -3.86690248,
                                  0.637539532807536, 4.05376895866197, "B<unicode>C", -0.476951513447421,
                                  1, "BD", 4.82718982, 9.65437964, 0.244919918111232, 4.05376895866197,
                                  "B<unicode>D", 1.1907905628626, 1, "BE", -2.7144775875, -5.42895517500001,
                                  0.509239032472826, 4.05376895866197, "B<unicode>E", -0.66961822816759,
                                  1, "CD", 1.5578962175, 3.115792435, 0.703999664080917, 4.05376895866197,
                                  "C<unicode>D", 0.384308092885052, 1, "CE", -7.270029975, -14.54005995,
                                  0.0850160563448271, 4.05376895866197, "C<unicode>E", -1.79340017873136,
                                  1, "DE", -1.582510385, -3.16502077, 0.699562125344017, 4.05376895866197,
                                  "D<unicode>E", -0.390380014534015, 1))
})

test_that("25.3 Five continuous predictors BBD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 99.55 - 2.84 A + 0.77 B + 0.14 C - 3.86 D - 3.37 E + 0.04 A^2 + 1.03 B^2 - 2.08 C^2 - 4.49 D^2 + 1.7 E^2 - 2.61 AB + 0.44 AC - 5.11 AD - 4.08 AE - 1.93 BC + 4.83 BD - 2.71 BE + 1.56 CD - 7.27 CE - 1.58 DE"
                                 ))
})

test_that("25.4 Five continuous predictors BBD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.0423289680020797, 0, 0.467960537778933, 8.10753791732393))
})

### Six continuous predictors one discrete predictor BBD (verified with Minitab) ####

options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- c("A", "B", "C", "D", "E", "F")
options$fixedFactorsResponseSurface <- c("G")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1"),
  list(predictors = "E", lowValue = "-1", highValue = "1"),
  list(predictors = "F", lowValue = "-1", highValue = "1"),
  list(predictors = "G", lowValue = "1", highValue = "2")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/RSM6cont1discreteBBD.csv", options)

test_that("26.1 Six continuous predictors one discrete predictor BBD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(57.2235482985065, 1945.60064214922, 34, 0.540055567144768, 0.975270390104201,
                                      "Model", 78.4890584719009, 549.423409303306, 7, 0.740751915043472,
                                      0.638219942350906, "<unicode> Linear terms", 148.444118039263,
                                      148.444118039263, 1, 1.40096297312433, 0.240402446156651, "<unicode> <unicode> A",
                                      0.0915199562987254, 0.0915199562987254, 1, 0.000863732910202329,
                                      0.976634280417924, "<unicode> <unicode> B", 14.0213308644215,
                                      14.0213308644215, 1, 0.132328351129307, 0.71708146970929, "<unicode> <unicode> C",
                                      110.238294645755, 110.238294645755, 1, 1.04038995319587, 0.311099310674949,
                                      "<unicode> <unicode> D", 126.514525709377, 126.514525709377,
                                      1, 1.19399925320276, 0.278117305361186, "<unicode> <unicode> E",
                                      137.360815129875, 137.360815129875, 1, 1.29636268851172, 0.258601463002206,
                                      "<unicode> <unicode> F", 12.7528049583179, 12.7528049583179,
                                      1, 0.120356453230125, 0.729646327949738, "<unicode> <unicode> G",
                                      61.3010719731989, 367.806431839193, 6, 0.578537790393054, 0.746237073765623,
                                      "<unicode> Squared terms", 0.520376967674565, 0.520376967674565,
                                      1, 0.00491113338411936, 0.94432202387229, "<unicode> <unicode> A^2",
                                      19.0540329109544, 19.0540329109544, 1, 0.179825209307916, 0.672770525307467,
                                      "<unicode> <unicode> B^2", 18.2810826961831, 18.2810826961831,
                                      1, 0.172530379137032, 0.679091074708391, "<unicode> <unicode> C^2",
                                      217.91444787517, 217.91444787517, 1, 2.05659932380207, 0.155817900500779,
                                      "<unicode> <unicode> D^2", 70.8052141022808, 70.8052141022808,
                                      1, 0.668234515261823, 0.416327875078363, "<unicode> <unicode> E^2",
                                      83.640974675247, 83.640974675247, 1, 0.789373874181105, 0.377207752036254,
                                      "<unicode> <unicode> F^2", 48.9700381431778, 1028.37080100673,
                                      21, 0.46216186358379, 0.975362156900225, "<unicode> Interaction terms",
                                      6.01209365702016, 6.01209365702016, 1, 0.0567400090734014, 0.812392086142887,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>B", 440.051747614463,
                                      440.051747614463, 1, 4.15305242679573, 0.0451836575337196, "<unicode> <unicode> A<unicode><unicode><unicode>C",
                                      55.7553964264334, 55.7553964264334, 1, 0.526199670132038, 0.47052806200262,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>D", 29.1987342835018,
                                      29.1987342835018, 1, 0.27556730528361, 0.601212071044823, "<unicode> <unicode> A<unicode><unicode><unicode>E",
                                      42.1082465570162, 42.1082465570162, 1, 0.39740270661291, 0.530402193847767,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>F", 0.900677572632048,
                                      0.900677572632048, 1, 0.0085002757040683, 0.926794116680112,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>G", 28.0203823202928,
                                      28.0203823202928, 1, 0.264446437097189, 0.608635030985745, "<unicode> <unicode> B<unicode><unicode><unicode>C",
                                      2.9595292963495, 2.9595292963495, 1, 0.027930988555341, 0.867733261887847,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>D", 1.5524259949816,
                                      1.5524259949816, 1, 0.0146512463155304, 0.903990061485116, "<unicode> <unicode> B<unicode><unicode><unicode>E",
                                      10.7700161050561, 10.7700161050561, 1, 0.10164359479131, 0.750776536375731,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>F", 23.2998448052022,
                                      23.2998448052022, 1, 0.219895677126106, 0.6405168538671, "<unicode> <unicode> B<unicode><unicode><unicode>G",
                                      43.5127263739269, 43.5127263739269, 1, 0.410657689336253, 0.523642550351348,
                                      "<unicode> <unicode> C<unicode><unicode><unicode>D", 28.9209380034345,
                                      28.9209380034345, 1, 0.272945562451448, 0.602944595064476, "<unicode> <unicode> C<unicode><unicode><unicode>E",
                                      85.5651474239567, 85.5651474239567, 1, 0.807533534600416, 0.371804999348072,
                                      "<unicode> <unicode> C<unicode><unicode><unicode>F", 13.6344901965695,
                                      13.6344901965695, 1, 0.128677486013748, 0.72084260712099, "<unicode> <unicode> C<unicode><unicode><unicode>G",
                                      5.37856088762692, 5.37856088762692, 1, 0.0507609513383816, 0.822373946082957,
                                      "<unicode> <unicode> D<unicode><unicode><unicode>E", 20.4271598082814,
                                      20.4271598082814, 1, 0.192784294288618, 0.661906208797463, "<unicode> <unicode> D<unicode><unicode><unicode>F",
                                      66.2263773865734, 66.2263773865734, 1, 0.625021077212417, 0.431748425997108,
                                      "<unicode> <unicode> D<unicode><unicode><unicode>G", 70.8830942457607,
                                      70.8830942457607, 1, 0.668969520452989, 0.416072825057049, "<unicode> <unicode> E<unicode><unicode><unicode>F",
                                      2.68492531643733, 2.68492531643733, 1, 0.0253393735205992, 0.873963928278907,
                                      "<unicode> <unicode> E<unicode><unicode><unicode>G", 50.5082867312094,
                                      50.5082867312094, 1, 0.476679308557414, 0.492119696740909, "<unicode> <unicode> F<unicode><unicode><unicode>G",
                                      105.958630518417, 7734.98002784443, 73, "", "", "Error",
                                      111.49180696861, 7023.98383902241, 63, 1.5681069564287, 0.223982208900462, "<unicode> Lack of fit",
                                      71.0996188822014, 710.996188822014, 10, "", "", "<unicode> Pure error", "",
                                      9680.58066999365, 107, "", "", "Total"))
})

test_that("26.2 Six continuous predictors one discrete predictor BBD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 102.887750861667, "", 4.79064641984392e-47, 2.97151238875673,
                                  "(Intercept)", 34.6247087008493, "", "A", 1.75857493229167,
                                  3.51714986458334, 0.240402446156652, 1.48575619437837, "A",
                                  1.18362281708504, 1, "B", 0.0436653839583305, 0.0873307679166609,
                                  0.976634280417894, 1.48575619437836, "B", 0.0293893332725427,
                                  1, "C", -0.540472996249999, -1.0809459925, 0.717081469709289,
                                  1.48575619437837, "C", -0.363769640197348, 1, "D", -1.51546400104167,
                                  -3.03092800208333, 0.31109931067495, 1.48575619437837, "D",
                                  -1.01999507508413, 1, "E", 1.62348984770833, 3.24697969541667,
                                  0.278117305361185, 1.48575619437837, "E", 1.09270272865165,
                                  1, "F", -1.69165116041667, -3.38330232083333, 0.258601463002206,
                                  1.48575619437837, "F", -1.13857924120885, 1, "G", -0.343629927962963,
                                  -0.687259855925927, 0.729646327949739, 0.990504129585577, "G",
                                  -0.34692427593082, 1, "A^2", 0.159047485347219, "", 0.94432202387231,
                                  2.26953007499613, "A^2", 0.0700794790514025, 1.2962962962963,
                                  "B^2", 0.962412443263887, "", 0.672770525307469, 2.26953007499613,
                                  "B^2", 0.424058025873717, 1.2962962962963, "C^2", -0.942689631944446,
                                  "", 0.679091074708393, 2.26953007499613, "C^2", -0.415367763719128,
                                  1.2962962962963, "D^2", -3.25469867090278, "", 0.155817900500778,
                                  2.26953007499613, "D^2", -1.43408483842556, 1.2962962962963,
                                  "E^2", -1.85524125923611, "", 0.416327875078362, 2.26953007499613,
                                  "E^2", -0.817456124364987, 1.2962962962963, "F^2", -2.01640291444444,
                                  "", 0.377207752036255, 2.26953007499613, "F^2", -0.888467148622335,
                                  1.2962962962963, "AB", -0.612989276874998, -1.22597855375, 0.812392086142893,
                                  2.57340521632351, "A<unicode>B", -0.238201614338353, 1, "AC",
                                  -5.244352603125, -10.48870520625, 0.0451836575337195, 2.57340521632351,
                                  "A<unicode>C", -2.03790392972675, 1, "AD", -1.319983385625,
                                  -2.63996677125, 0.47052806200262, 1.81967227920319, "A<unicode>D",
                                  -0.725396215962033, 1, "AE", -1.350896329375, -2.70179265875,
                                  0.601212071044825, 2.57340521632351, "A<unicode>E", -0.524945049775314,
                                  1, "AF", 1.622271681875, 3.24454336375, 0.530402193847765, 2.57340521632351,
                                  "A<unicode>F", 0.630398847249036, 1, "AG", -0.136982174374999,
                                  -0.273964348749998, 0.926794116680109, 1.48575619437837, "A<unicode>G",
                                  -0.0921969397760523, 1, "BC", 1.323357055, 2.64671411, 0.608635030985748,
                                  2.57340521632351, "B<unicode>C", 0.514243558148457, 1, "BD",
                                  -0.430082063124995, -0.860164126249991, 0.867733261887844, 2.57340521632351,
                                  "B<unicode>D", -0.167125666955564, 1, "BE", -0.220257377499999,
                                  -0.440514754999998, 0.903990061485114, 1.81967227920319, "B<unicode>E",
                                  -0.121042332741612, 1, "BF", -0.8204425675, -1.640885135, 0.750776536375733,
                                  2.57340521632351, "B<unicode>F", -0.318815926188307, 1, "BG",
                                  0.696716178541672, 1.39343235708334, 0.6405168538671, 1.48575619437837,
                                  "B<unicode>G", 0.468930354238352, 1, "CD", 1.649104423125, 3.29820884625001,
                                  0.523642550351346, 2.57340521632351, "C<unicode>D", 0.640825787040641,
                                  1, "CE", -1.34445476875, -2.6889095375, 0.602944595064479, 2.57340521632351,
                                  "C<unicode>E", -0.522441922563114, 1, "CF", -1.63520972875,
                                  -3.2704194575, 0.371804999348071, 1.81967227920319, "C<unicode>F",
                                  -0.898628696737656, 1, "CG", -0.532965176249998, -1.0659303525,
                                  0.720842607120992, 1.48575619437837, "C<unicode>G", -0.358716442352097,
                                  1, "DE", 0.579793114375005, 1.15958622875001, 0.82237394608296,
                                  2.57340521632351, "D<unicode>E", 0.225301911528463, 1, "DF",
                                  -1.129910389375, -2.25982077875, 0.661906208797466, 2.57340521632351,
                                  "D<unicode>F", -0.439072083248996, 1, "DG", -1.17461321104166,
                                  -2.34922642208333, 0.431748425997108, 1.48575619437837, "D<unicode>G",
                                  -0.790582745329302, 1, "EF", -2.10480245875, -4.20960491750001,
                                  0.416072825057048, 2.57340521632351, "E<unicode>F", -0.817905569398443,
                                  1, "EG", 0.236507809791665, 0.473015619583331, 0.8739639282789,
                                  1.48575619437837, "E<unicode>G", 0.159183458690286, 1, "FG",
                                  1.02579528833333, 2.05159057666666, 0.492119696740909, 1.48575619437837,
                                  "F<unicode>G", 0.690419661189782, 1))
})

test_that("26.3 Six continuous predictors one discrete predictor BBD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 102.89 + 1.76 A + 0.04 B - 0.54 C - 1.52 D + 1.62 E - 1.69 F - 0.34 G + 0.16 A^2 + 0.96 B^2 - 0.94 C^2 - 3.25 D^2 - 1.86 E^2 - 2.02 F^2 - 0.61 AB - 5.24 AC - 1.32 AD - 1.35 AE + 1.62 AF - 0.14 AG + 1.32 BC - 0.43 BD - 0.22 BE - 0.82 BF + 0.7 BG + 1.65 CD - 1.34 CE - 1.64 CF - 0.53 CG + 0.58 DE - 1.13 DF - 1.17 DG - 2.1 EF + 0.24 EG + 1.03 FG"
                                 ))
})

test_that("26.4 Six continuous predictors one discrete predictor BBD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.200979745789412, 10.293620865294))
})

# Specific tests ####

## Plots ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("A", "B", "C", "D", "E")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$plotNorm <- TRUE
options$plotHist <- TRUE
options$plotFitted <- TRUE
options$plotRunOrder <- TRUE
options$fourInOneResidualPlot <- TRUE
options$plotPareto <- TRUE
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = "D"),
  list(components = "E"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("A", "D")),
  list(components = c("A", "E")),
  list(components = c("B", "C")),
  list(components = c("B", "D")),
  list(components = c("B", "E")),
  list(components = c("C", "D")),
  list(components = c("C", "E")),
  list(components = c("D", "E"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/2level5facFull.csv", options)

test_that("27.1 Factorial design plots Matrix residual plot matches", {
  plotName <- results[["results"]][["Result"]][["collection"]][["Result_fourInOneResidualPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "matrix-residual-plot27")
})

test_that("27.2 Factorial design plots Residuals versus Fitted Values plot matches", {
  plotName <- results[["results"]][["Result"]][["collection"]][["Result_plotFitted"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "residuals-versus-fitted-values27")
})

test_that("27.3 Factorial design plots Histogram of Residuals plot matches", {
  plotName <- results[["results"]][["Result"]][["collection"]][["Result_plotHist"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-of-residuals27")
})

test_that("27.4 Factorial design plotsNormal Probability Plot of Residuals matches", {
  plotName <- results[["results"]][["Result"]][["collection"]][["Result_plotNorm"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "normal-probability-plot-of-residuals27")
})

test_that("27.5 Factorial design plotsPareto Chart of Standardized Effects plot matches", {
  plotName <- results[["results"]][["Result"]][["collection"]][["Result_plotPareto"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "pareto-chart-of-standardized-effects27")
})

test_that("27.6 Factorial design plotsResiduals versus Run Order plot matches", {
  plotName <- results[["results"]][["Result"]][["collection"]][["Result_plotRunOrder"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "residuals-versus-run-order27")
})

test_that("27.7 Factorial design plotsANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(118.542221893211, 1778.13332839817, 15, 2.63173059967985, 0.0318832484215916,
                                      "Model", 181.259263350419, 906.296316752094, 5, 4.02409826824787,
                                      0.014823105297933, "<unicode> Linear terms", 162.13896103187,
                                      162.13896103187, 1, 3.59961251217536, 0.0759912026029758, "<unicode> <unicode> A",
                                      243.097271810399, 243.097271810399, 1, 5.39695071261994, 0.0336761387549081,
                                      "<unicode> <unicode> B", 0.437571792073527, 0.437571792073527,
                                      1, 0.0097144380826103, 0.922710410988326, "<unicode> <unicode> C",
                                      64.4409045780405, 64.4409045780405, 1, 1.43063878625335, 0.249085400175541,
                                      "<unicode> <unicode> D", 436.181607539712, 436.181607539712,
                                      1, 9.6835748921081, 0.00671125493403692, "<unicode> <unicode> E",
                                      87.183701164607, 871.83701164607, 10, 1.93554676539584, 0.115224763791522,
                                      "<unicode> Interaction terms", 67.4016021614681, 67.4016021614681,
                                      1, 1.49636860219795, 0.238942285824101, "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      47.6509408633182, 47.6509408633182, 1, 1.05788838078723, 0.318996088964146,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>C", 18.5769765311749,
                                      18.5769765311749, 1, 0.412423496082852, 0.529836840772662, "<unicode> <unicode> A<unicode><unicode><unicode>D",
                                      59.1507367552761, 59.1507367552761, 1, 1.31319289807729, 0.268668089382453,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>E", 134.516684996498,
                                      134.516684996498, 1, 2.98637624990437, 0.103214709350105, "<unicode> <unicode> B<unicode><unicode><unicode>C",
                                      84.5899429388888, 84.5899429388888, 1, 1.8779632919146, 0.189487611022758,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>D", 1.79916468907356,
                                      1.79916468907356, 1, 0.0399428717504877, 0.844110325478546,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>E", 51.6884900877185,
                                      51.6884900877185, 1, 1.14752515047036, 0.299961265674163, "<unicode> <unicode> C<unicode><unicode><unicode>D",
                                      210.572179125343, 210.572179125343, 1, 4.67486806299832, 0.0461007806065772,
                                      "<unicode> <unicode> C<unicode><unicode><unicode>E", 195.890293497311,
                                      195.890293497311, 1, 4.34891864977489, 0.0534069008645126, "<unicode> <unicode> D<unicode><unicode><unicode>E",
                                      45.0434485610464, 720.695176976742, 16, "", "", "Error", "",
                                      2498.82850537491, 31, "", "", "Total"))
})

test_that("27.8 Factorial design plotsCoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 101.699596592187, "", 9.7648722242665e-23, 1.18642646950104,
                                      "(Intercept)", 85.71925796207, "", "A", 2.25096480031251, 4.50192960062502,
                                      0.0759912026029757, 1.18642646950104, "A", 1.89726448134554,
                                      1, "B", -2.75622744781249, -5.51245489562499, 0.0336761387549081,
                                      1.18642646950104, "B", -2.32313381289583, 1, "C", 0.116936386562506,
                                      0.233872773125013, 0.922710410988331, 1.18642646950104, "C",
                                      0.0985618490218655, 1, "D", 1.41907655468751, 2.83815310937502,
                                      0.249085400175541, 1.18642646950104, "D", 1.19609313443952,
                                      1, "E", -3.69197443593749, -7.38394887187498, 0.00671125493403696,
                                      1.18642646950104, "E", -3.11184429110907, 1, "AB", 1.45130977656249,
                                      2.90261955312499, 0.2389422858241, 1.18642646950104, "A<unicode>B",
                                      1.22326146109405, 1, "AC", 1.22028353343749, 2.44056706687498,
                                      0.318996088964146, 1.18642646950104, "A<unicode>C", 1.02853700992586,
                                      1, "AD", -0.761925532187506, -1.52385106437501, 0.529836840772662,
                                      1.18642646950104, "A<unicode>D", -0.6422020679528, 1, "AE",
                                      -1.35958101031251, -2.71916202062502, 0.268668089382452, 1.18642646950104,
                                      "A<unicode>E", -1.14594628935099, 1, "BC", -2.05027959218751,
                                      -4.10055918437501, 0.103214709350105, 1.18642646950104, "B<unicode>C",
                                      -1.72811349450908, 1, "BD", 1.6258646059375, 3.25172921187499,
                                      0.189487611022757, 1.18642646950104, "B<unicode>D", 1.37038800779729,
                                      1, "BE", -0.237115787187507, -0.474231574375015, 0.844110325478542,
                                      1.18642646950104, "B<unicode>E", -0.199857128345449, 1, "CD",
                                      1.27093088531249, 2.54186177062499, 0.299961265674163, 1.18642646950104,
                                      "C<unicode>D", 1.07122600345135, 1, "CE", -2.5652252528125,
                                      -5.13045050562501, 0.0461007806065773, 1.18642646950104, "C<unicode>E",
                                      -2.16214432057583, 1, "DE", 2.4741810103125, 4.94836202062499,
                                      0.0534069008645126, 1.18642646950104, "D<unicode>E", 2.08540611147443,
                                      1))
})

test_that("27.9 Factorial design plotsRegression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 101.7 + 2.25 A - 2.76 B + 0.12 C + 1.42 D - 3.69 E + 1.45 AB + 1.22 AC - 0.76 AD - 1.36 AE - 2.05 BC + 1.63 BD - 0.24 BE + 1.27 CD - 2.57 CE + 2.47 DE"
                                 ))
})

test_that("27.10 Factorial design plotsModel Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.441199385076272, 0, 0.711586779394205, 6.71144161570719))
})

## Sums of squares types ####

### Type 1 ####

options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- c("A", "B", "C", "D", "E")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1"),
  list(predictors = "E", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$sumOfSquaresType <- "type1"
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$modelTerms <- NULL
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/RSM5contCCD.csv", options)

test_that("28.1 Type 1 SS ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(45.0954304768418, 450.954304768418, 10, 0.420539272623758, 0.928869190556362,
                                      "Model", 68.2371595992375, 341.185797996188, 5, 0.636348409591329,
                                      0.673093423303511, "<unicode> Linear terms", 43.5159978609834,
                                      43.5159978609834, 1, 0.405810209470177, 0.527480997882406, "<unicode> <unicode> A",
                                      167.725674152279, 167.725674152279, 1, 1.56413260196178, 0.217823903668736,
                                      "<unicode> <unicode> B", 17.7431526190489, 17.7431526190489,
                                      1, 0.165464492024286, 0.68619220168951, "<unicode> <unicode> C",
                                      54.1622602726813, 54.1622602726813, 1, 0.505092362970769, 0.481108317086755,
                                      "<unicode> <unicode> D", 58.0387130911946, 58.0387130911946,
                                      1, 0.541242381529635, 0.465912547720501, "<unicode> <unicode> E",
                                      21.9537013544465, 109.768506772233, 5, 0.204730135656191, 0.958735913696413,
                                      "<unicode> Squared terms", 23.7383463474594, 23.7383463474594,
                                      1, 0.221372915186563, 0.640373727286971, "<unicode> <unicode> A^2",
                                      7.39472140267591, 7.39472140267591, 1, 0.0689597754595922, 0.794111504395272,
                                      "<unicode> <unicode> B^2", 13.2252238626253, 13.2252238626253,
                                      1, 0.123332363493701, 0.727162944861034, "<unicode> <unicode> C^2",
                                      22.7705818446913, 22.7705818446913, 1, 0.212347987920946, 0.647255519334776,
                                      "<unicode> <unicode> D^2", 42.6396333147808, 42.6396333147808,
                                      1, 0.397637636220155, 0.531649118010972, "<unicode> <unicode> E^2",
                                      107.232388060906, 4610.99268661894, 43, "", "", "Error",
                                      126.491371108633, 4047.72387547627, 32, 2.47023278170203, 0.0565385678743626, "<unicode> Lack of fit",
                                      51.2062555584249, 563.268811142674, 11, "", "", "<unicode> Pure error", "",
                                      5061.94699138736, 53, "", "", "Total"))
})

test_that("28.2 Type 1 SS Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 95.7137721498586, "", 1.04311322261897e-31, 2.97660135246737,
                                  "(Intercept)", 32.1553882485874, "", "A", 1.00369820969494,
                                  2.00739641938988, 0.527480997882405, 1.57558437411744, "A",
                                  0.637032345701674, 1, "B", 1.97050911987227, 3.94101823974453,
                                  0.217823903668736, 1.57558437411744, "B", 1.25065287028887,
                                  1, "C", 0.640905605769827, 1.28181121153965, 0.686192201689509,
                                  1.57558437411744, "C", 0.406773268571432, 1, "D", -1.11976545692704,
                                  -2.23953091385407, 0.481108317086755, 1.57558437411744, "D",
                                  -0.710698503565872, 1, "E", 1.15914445813947, 2.31828891627893,
                                  0.465912547720501, 1.57558437411744, "E", 0.735691770736656,
                                  1, "A^2", 0.676630609752464, "", 0.61645603146906, 1.34107738608242,
                                  "A^2", 0.504542554198941, 1.00833812059514, "B^2", 0.384382440063385,
                                  "", 0.775778221507103, 1.34107738608242, "B^2", 0.286622117450097,
                                  1.00833812059514, "C^2", 0.482416016068627, "", 0.72081522517578,
                                  1.34107738608242, "C^2", 0.359722728214715, 1.00833812059514,
                                  "D^2", -0.57609061563766, "", 0.669651253139691, 1.34107738608242,
                                  "D^2", -0.42957298483762, 1.00833812059514, "E^2", 0.845663489789393,
                                  "", 0.531649118010972, 1.34107738608242, "E^2", 0.630585153821555,
                                  1.00833812059514))
})

test_that("28.3 Type 1 SS Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 95.71 + 1 A + 1.97 B + 0.64 C - 1.12 D + 1.16 E + 0.68 A^2 + 0.38 B^2 + 0.48 C^2 - 0.58 D^2 + 0.85 E^2"
                                 ))
})

test_that("28.4 Type 1 SS Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.0890871250796769, 10.3553072412607))
})

### Type 2 ####

options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- c("A", "B", "C", "D", "E")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1"),
  list(predictors = "E", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$sumOfSquaresType <- "type2"
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$modelTerms <- NULL
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/RSM5contCCD.csv", options)

test_that("29.1 Type 2 SS ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(45.0954304768418, 450.954304768418, 10, 0.420539272623758, 0.928869190556362,
                                      "Model", 68.2371595992376, 341.185797996188, 5, 0.63634840959133,
                                      0.67309342330351, "<unicode> Linear terms", 43.5159978609836,
                                      43.5159978609836, 1, 0.405810209470179, 0.527480997882405, "<unicode> <unicode> A",
                                      167.72567415228, 167.72567415228, 1, 1.56413260196178, 0.217823903668735,
                                      "<unicode> <unicode> B", 17.7431526190485, 17.7431526190485,
                                      1, 0.165464492024283, 0.686192201689513, "<unicode> <unicode> C",
                                      54.1622602726811, 54.1622602726811, 1, 0.505092362970767, 0.481108317086755,
                                      "<unicode> <unicode> D", 58.038713091195, 58.038713091195, 1,
                                      0.541242381529639, 0.4659125477205, "<unicode> <unicode> E",
                                      21.9537013544463, 109.768506772231, 5, 0.204730135656189, 0.958735913696414,
                                      "<unicode> Squared terms", 27.2974186686115, 27.2974186686115,
                                      1, 0.254563188997593, 0.616456031469059, "<unicode> <unicode> A^2",
                                      8.80938068797605, 8.80938068797605, 1, 0.0821522382115795, 0.7757782215071,
                                      "<unicode> <unicode> B^2", 13.8759183253933, 13.8759183253933,
                                      1, 0.129400441194241, 0.720815225175776, "<unicode> <unicode> C^2",
                                      19.7879088296077, 19.7879088296077, 1, 0.1845329493023, 0.669651253139693,
                                      "<unicode> <unicode> D^2", 42.6396333147804, 42.6396333147804,
                                      1, 0.397637636220151, 0.531649118010973, "<unicode> <unicode> E^2",
                                      107.232388060906, 4610.99268661894, 43, "", "", "Error",
                                      126.491371108633, 4047.72387547627, 32, 2.47023278170203, 0.0565385678743626, "<unicode> Lack of fit",
                                      51.2062555584249, 563.268811142674, 11, "", "", "<unicode> Pure error", "",
                                      5061.94699138736, 53, "", "", "Total"))
})

test_that("29.2 Type 2 SS Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 95.7137721498586, "", 1.04311322261897e-31, 2.97660135246737,
                                  "(Intercept)", 32.1553882485874, "", "A", 1.00369820969494,
                                  2.00739641938988, 0.527480997882405, 1.57558437411744, "A",
                                  0.637032345701674, 1, "B", 1.97050911987227, 3.94101823974453,
                                  0.217823903668736, 1.57558437411744, "B", 1.25065287028887,
                                  1, "C", 0.640905605769827, 1.28181121153965, 0.686192201689509,
                                  1.57558437411744, "C", 0.406773268571432, 1, "D", -1.11976545692704,
                                  -2.23953091385407, 0.481108317086755, 1.57558437411744, "D",
                                  -0.710698503565872, 1, "E", 1.15914445813947, 2.31828891627893,
                                  0.465912547720501, 1.57558437411744, "E", 0.735691770736656,
                                  1, "A^2", 0.676630609752464, "", 0.61645603146906, 1.34107738608242,
                                  "A^2", 0.504542554198941, 1.00833812059514, "B^2", 0.384382440063385,
                                  "", 0.775778221507103, 1.34107738608242, "B^2", 0.286622117450097,
                                  1.00833812059514, "C^2", 0.482416016068627, "", 0.72081522517578,
                                  1.34107738608242, "C^2", 0.359722728214715, 1.00833812059514,
                                  "D^2", -0.57609061563766, "", 0.669651253139691, 1.34107738608242,
                                  "D^2", -0.42957298483762, 1.00833812059514, "E^2", 0.845663489789393,
                                  "", 0.531649118010972, 1.34107738608242, "E^2", 0.630585153821555,
                                  1.00833812059514))
})

test_that("29.3 Type 2 SS Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 95.71 + 1 A + 1.97 B + 0.64 C - 1.12 D + 1.16 E + 0.68 A^2 + 0.38 B^2 + 0.48 C^2 - 0.58 D^2 + 0.85 E^2"
                                 ))
})

test_that("29.4 Type 2 SS Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.0890871250796769, 10.3553072412607))
})

## Coding squared terms ####

### Coded squared terms ####

options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- c("A", "B", "C", "D")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "0", highValue = "30"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/RSM4contCCD_uncoded.csv", options)

test_that("30.1 Coded Squared Terms ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(59.6130495368234, 476.904396294588, 8, 0.81723614093627, 0.59604175449412,
                                      "Model", 35.0452502031512, 140.181000812605, 4, 0.48043583169618,
                                      0.749777550381124, "<unicode> Linear terms", 63.1077346389266,
                                      63.1077346389266, 1, 0.865144828527668, 0.362872709933773, "<unicode> <unicode> A",
                                      37.4976813358421, 37.4976813358421, 1, 0.514056244850086, 0.481287340427567,
                                      "<unicode> <unicode> B", 34.037306875782, 34.037306875782, 1,
                                      0.466617922336704, 0.502014598205835, "<unicode> <unicode> C",
                                      5.53827796205383, 5.53827796205383, 1, 0.0759243310702544, 0.785591679264418,
                                      "<unicode> <unicode> D", 84.180848870495, 336.72339548198, 4,
                                      1.15403645017635, 0.359027985564793, "<unicode> Squared terms",
                                      65.4319337921556, 65.4319337921556, 1, 0.897007307657829, 0.35435731472199,
                                      "<unicode> <unicode> A^2", 2.0294343542887, 2.0294343542887,
                                      1, 0.0278215443240812, 0.869124697680983, "<unicode> <unicode> B^2",
                                      19.6252348513958, 19.6252348513958, 1, 0.269042622706554, 0.609397684905525,
                                      "<unicode> <unicode> C^2", 201.539843694872, 201.539843694872,
                                      1, 2.76291257343506, 0.111328352752227, "<unicode> <unicode> D^2",
                                      72.9447053926513, 1531.83881324568, 21, "", "", "Error",
                                      72.162972374947, 1154.60755799915, 16, 0.9564818844052, 0.574682905038343, "<unicode> Lack of fit",
                                      75.446251049305, 377.231255246525, 5, "", "", "<unicode> Pure error", "",
                                      2008.74320954026, 29, "", "", "Total"))
})

test_that("30.2 Coded Squared Terms Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 103.801045518333, "", 1.16794507283658e-18, 3.48675363322034,
                                  "(Intercept)", 29.7701118109866, "", "A", -1.62156990083333,
                                  -3.24313980166665, 0.362872709933774, 1.74337681661017, "A",
                                  -0.930131618926949, 1, "B", -1.24996135499999, -2.49992270999998,
                                  0.481287340427568, 1.74337681661017, "B", -0.716977157830069,
                                  1, "C", 1.19089089333333, 2.38178178666665, 0.502014598205835,
                                  1.74337681661017, "C", 0.68309437293591, 1, "D", -0.480376499999993,
                                  -0.960752999999986, 0.785591679264418, 1.74337681661017, "D",
                                  -0.275543700835738, 1, "A^2", 1.54451910083333, "", 0.35435731472199,
                                  1.63077968594997, "A^2", 0.947104697305334, 1.05, "B^2", 0.272010650833332,
                                  "", 0.869124697680985, 1.63077968594997, "B^2", 0.166797914627493,
                                  1.05, "C^2", 0.845874313333332, "", 0.609397684905526, 1.63077968594997,
                                  "C^2", 0.51869318744953, 1.05, "D^2", -2.71068382541667, "",
                                  0.111328352752227, 1.63077968594997, "D^2", -1.66220112303989,
                                  1.05))
})

test_that("30.3 Coded Squared Terms Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 103.8 - 1.62 A - 1.25 B + 1.19 C - 0.48 D + 1.54 A^2 + 0.27 B^2 + 0.85 C^2 - 2.71 D^2"
                                 ))
})

test_that("30.4 Coded Squared Terms Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.237414316588398, 8.54076726018519))
})


### Uncoded squared terms ####

options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- c("A", "B", "C", "D")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "0", highValue = "30"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- FALSE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/RSM4contCCD_uncoded.csv", options)

test_that("31.1 Uncoded display uses coded ANOVA term tests", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  data <- read.csv("datasets/doeAnalysis/RSM4contCCD_uncoded.csv")
  data$B <- (data$B - 15) / 15 # the manual low/high levels are 0 and 30; A, C and D already use -1/+1
  fit <- stats::lm(Result ~ A + B + C + D + I(A^2) + I(B^2) + I(C^2) + I(D^2), data)
  ref <- car::Anova(fit, type = 3)[-1, ]
  sources <- vapply(table, function(x) trimws(gsub("\u00a0", "", x$terms)), character(1))
  labels <- c("A", "B", "C", "D", "A^2", "B^2", "C^2", "D^2", "Error")
  rows <- table[match(labels, sources)]
  expect_equal(vapply(rows, function(x) x$adjss, numeric(1)), unname(ref[["Sum Sq"]]), tolerance = 1e-9)
  expect_equal(vapply(rows[1:8], function(x) x$pval, numeric(1)), unname(ref[["Pr(>F)"]][1:8]), tolerance = 1e-9)
  expect_equal(table[[which(sources == "Model")]]$adjss, sum((data$Result - mean(data$Result))^2) - sum(resid(fit)^2))
})

test_that("31.2 Uncoded Squared Terms Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 105.323017524167, "", 6.24968960727384e-19, 3.43184069533953,
                                  "(Intercept)", 30.6899494685742, "", "A", -1.62156990083333,
                                  -3.24313980166665, 0.362872709933774, 1.74337681661017, "A",
                                  -0.930131618926949, 1, "B", -0.119598843777777, -2.49992270999998,
                                  0.632635670262946, 0.246550713837693, "B", -0.48508820727451,
                                  4.49999999999999, "C", 1.19089089333333, 2.38178178666665, 0.502014598205835,
                                  1.74337681661017, "C", 0.68309437293591, 1, "D", -0.480376499999993,
                                  -0.960752999999986, 0.785591679264418, 1.74337681661017, "D",
                                  -0.275543700835738, 1, "A^2", 1.54451910083333, "", 0.35435731472199,
                                  1.63077968594997, "A^2", 0.947104697305334, 1.05, "B^2", 0.00120893622592593,
                                  "", 0.869124697680984, 0.00724790971533319, "B^2", 0.166797914627493,
                                  4.54999999999999, "C^2", 0.845874313333332, "", 0.609397684905526,
                                  1.63077968594997, "C^2", 0.51869318744953, 1.05, "D^2", -2.71068382541667,
                                  "", 0.111328352752227, 1.63077968594997, "D^2", -1.66220112303989,
                                  1.05))
})

test_that("31.3 Uncoded Squared Terms Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 103.8 - 1.62 A - 1.25 B + 1.19 C - 0.48 D + 1.54 A^2 + 0.27 B^2 + 0.85 C^2 - 2.71 D^2"
                                 ))
})

test_that("31.4 Uncoded Squared Terms Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.237414316588398, 8.54076726018519))
})

## Factorial analysis with nominal levels ####

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("A", "B", "C")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- FALSE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("B", "C"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/2level3facFullText.csv", options)

test_that("32.1 Factorial analysis with nominal levels ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(30.3398635060476, 182.039181036285, 6, 0.316556719142334, 0.874163523074942,
                                      "Model", 41.7959341869871, 125.387802560961, 3, 0.436085804970226,
                                      0.77282244861216, "<unicode> Linear terms", 53.6986344608876,
                                      53.6986344608876, 1, 0.560274885349228, 0.590939896340302, "<unicode> <unicode> A",
                                      68.8129870092556, 68.8129870092556, 1, 0.71797334874931, 0.552492115731677,
                                      "<unicode> <unicode> B", 2.87618109081815, 2.87618109081815,
                                      1, 0.0300091808121394, 0.890801067082115, "<unicode> <unicode> C",
                                      18.8837928251079, 56.6513784753237, 3, 0.19702763331444, 0.890353694928925,
                                      "<unicode> Interaction terms", 1.71696022965142, 1.71696022965142,
                                      1, 0.017914230137785, 0.915295640945133, "<unicode> <unicode> A<unicode><unicode><unicode>B",
                                      1.33812631708615, 1.33812631708615, 1, 0.0139615946739632, 0.925124693647521,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>C", 53.5962919285861,
                                      53.5962919285861, 1, 0.559207075131571, 0.59123116801622, "<unicode> <unicode> B<unicode><unicode><unicode>C",
                                      95.8433723607233, 95.8433723607233, 1, "", "", "Error", "",
                                      277.882553397009, 7, "", "", "Total"))
})

test_that("32.2 Factorial analysis with nominal levels Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(106.66044882, "", 0.0206519176719196, 3.46127455499999, "(Intercept)",
                                      30.815367901377, "", 2.59081633999999, 5.18163267999998, 0.590939896340302,
                                      3.46127455499999, "A1", 0.748515120321045, 1, 2.93285243, 5.86570486000001,
                                      0.552492115731678, 3.46127455499999, "B1", 0.847333080169368,
                                      1, 0.599602065000003, 1.19920413000001, 0.890801067082115, 3.46127455499999,
                                      "C1", 0.173231581451361, 1, 0.463271010000007, 0.926542020000014,
                                      0.915295640945133, 3.46127455499999, "A1<unicode>B1", 0.133844051559212,
                                      1, -0.408981404999994, -0.817962809999989, 0.925124693647521,
                                      3.46127455499999, "A1<unicode>C1", -0.118159192084083, 1, 2.58834628499999,
                                      5.17669256999999, 0.59123116801622, 3.46127455499999, "B1<unicode>C1",
                                      0.747801494470004, 1))
})

test_that("32.3 Factorial analysis with nominal levels Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("High", "A1", "High", "B1", "High", "C1"))
})

test_that("32.4 Factorial analysis with nominal levels Regression Equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 106.66 + 2.59 A1 + 2.93 B1 + 0.6 C1 + 0.46 A1<unicode>B1 - 0.41 A1<unicode>C1 + 2.59 B1<unicode>C1"
                                 ))
})

test_that("32.5 Factorial analysis with nominal levels Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.655093955381241, 9.78996283755578))
})

## RSM analysis with nominal levels ####

options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- c("A", "B")
options$fixedFactorsResponseSurface <- c("C", "D")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "LevelA", highValue = "LevelB"),
  list(predictors = "D", lowValue = "WhateverLow", highValue = "WhateverHigh")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/RSM2cont2discreteCCDText.csv", options)

test_that("33.1 RSM analysis with nominal levels ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(79.1382579668615, 949.659095602338, 12, 1.02542099429333, 0.443848002216799,
                                      "Model", 20.1842756273032, 80.737102509213, 4, 0.261534440036661,
                                      0.90098165932113, "<unicode> Linear terms", 2.33193684261232,
                                      2.33193684261232, 1, 0.0302156890638417, 0.862817503307452,
                                      "<unicode> <unicode> A", 16.6942264995341, 16.6942264995341,
                                      1, 0.216312701036187, 0.644210743273365, "<unicode> <unicode> B",
                                      51.643067337493, 51.643067337493, 1, 0.669156572535934, 0.417855858206551,
                                      "<unicode> <unicode> C", 10.0678718295735, 10.0678718295735,
                                      1, 0.130452797510682, 0.719731612087039, "<unicode> <unicode> D",
                                      74.4957034016079, 148.991406803216, 2, 0.965265855165089, 0.388980917236066,
                                      "<unicode> Squared terms", 2.65209420122892, 2.65209420122892,
                                      1, 0.0343640755135464, 0.853806178423993, "<unicode> <unicode> A^2",
                                      142.467242339215, 142.467242339215, 1, 1.84599591963321, 0.181334819594722,
                                      "<unicode> <unicode> B^2", 119.988431048319, 719.930586289917,
                                      6, 1.55473041017388, 0.183779587792852, "<unicode> Interaction terms",
                                      65.9619029932596, 65.9619029932596, 1, 0.854690536417314, 0.360388060663142,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>B", 186.679984933186,
                                      186.679984933186, 1, 2.41887527831368, 0.127211174949052, "<unicode> <unicode> A<unicode><unicode><unicode>C",
                                      34.7327647294642, 34.7327647294642, 1, 0.450044100773072, 0.50590166788665,
                                      "<unicode> <unicode> A<unicode><unicode><unicode>D", 112.72519454446,
                                      112.72519454446, 1, 1.46061821477157, 0.233436020916554, "<unicode> <unicode> B<unicode><unicode><unicode>C",
                                      299.346939991402, 299.346939991402, 1, 3.87873886449694, 0.0553656265712983,
                                      "<unicode> <unicode> B<unicode><unicode><unicode>D", 20.4837990981441,
                                      20.4837990981441, 1, 0.265415466270679, 0.609062330372558, "<unicode> <unicode> C<unicode><unicode><unicode>D",
                                      77.1763582053433, 3318.58340282976, 43, "", "", "Error",
                                      77.6817143207964, 1786.67942937832, 23, 1.0141851665255, 0.491195258187962, "<unicode> Lack of fit",
                                      76.5951986725722, 1531.90397345144, 20, "", "", "<unicode> Pure error", "",
                                      4268.2424984321, 55, "", "", "Total"))
})

test_that("33.2 RSM analysis with nominal levels Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 102.924261345452, "", 2.83112726863751e-42, 1.79323216341033,
                                  "(Intercept)", 57.3959487486065, "", "A", 0.269950044176439,
                                  0.539900088352878, 0.86281750330745, 1.55298460860153, "A",
                                  0.173826606317451, 1, "B", 0.722284278001449, 1.4445685560029,
                                  0.644210743273365, 1.55298460860153, "B", 0.465094292629127,
                                  1, "C1", 0.960311215714292, 1.92062243142858, 0.41785585820655,
                                  1.17394601820818, "C1", 0.818019909620747, 1, "D1", -0.424008756428565,
                                  -0.84801751285713, 0.719731612087039, 1.17394601820818, "D1",
                                  -0.361182498898662, 1, "A^2", 0.29964051657501, "", 0.853806178423995,
                                  1.61639762912004, "A^2", 0.185375498687246, 1.00595238091155,
                                  "B^2", -2.19615795661686, "", 0.181334819594722, 1.61639762912004,
                                  "B^2", -1.35867432434458, 1.00595238091155, "AB", -2.030423339375,
                                  -4.06084667875, 0.360388060663142, 2.19625189535125, "A<unicode>B",
                                  -0.92449474656015, 1, "AC1", 2.41531561720225, 4.83063123440451,
                                  0.127211174949052, 1.55298460860153, "A<unicode>C1", 1.55527337735643,
                                  1, "AD1", -1.04182479241094, -2.08364958482189, 0.505901667886649,
                                  1.55298460860153, "A<unicode>D1", -0.670853263220113, 1, "BC1",
                                  -1.87687568326827, -3.75375136653653, 0.233436020916554, 1.55298460860153,
                                  "B<unicode>C1", -1.2085603893772, 1, "BD1", 3.05852773033027,
                                  6.11705546066054, 0.0553656265712982, 1.55298460860153, "B<unicode>D1",
                                  1.96945141206808, 1, "C1D1", 0.604799245000005, 1.20959849000001,
                                  0.609062330372557, 1.17394601820818, "C1<unicode>D1", 0.515184885522354,
                                  1))
})

test_that("33.3 RSM analysis with nominal levels Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("LevelA", "C1", "WhateverHigh", "D1"))
})

test_that("33.4 RSM analysis with nominal levels Regression Equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 102.92  + 0.27 A + 0.72 B + 0.96 C1 - 0.42 D1 + 0.3 A^2 - 2.2 B^2 - 2.03 AB + 2.42 AC1 - 1.04 AD1 - 1.88 BC1 + 3.06 BD1 + 0.6 C1D1"
                                 ))
})

test_that("33.5 RSM analysis with nominal levels Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.00551580589595602, 0, 0.222494175518657, 8.785007581405))
})

## Data Examples to verify output, Sums of squares and p-value match ####

### Data example 1 ####

#### Coded, factorial design ####
options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- c("Strength")
options$fixedFactorsFactorial <- c("Material")
options$continuousFactorsFactorial <- c("InjPress", "InjTemp")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Material"),
  list(components = "InjTemp"),
  list(components = "InjPress"),
  list(components = c("Material", "InjTemp")),
  list(components = c("Material", "InjPress")),
  list(components = c("InjPress", "InjTemp"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample1.csv", options)


test_that("34.1 Data example 1 (factorial, coded) - ANOVA table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(61.4412169760555, 368.647301856333, 6, 6.02163462145316, 0.00885308674084688,
                                      "Model", 122.50830510662, 367.52491531986, 3, 12.0066022086292,
                                      0.00168927803159426, "<unicode> Linear terms", 181.151435260225,
                                      181.151435260225, 1, 17.7540063165417, 0.00226090333532432,
                                      "<unicode> <unicode> Material", 73.7250318293203, 73.7250318293203,
                                      1, 7.22552752013658, 0.0248764942953091, "<unicode> <unicode> InjTemp",
                                      112.648448230315, 112.648448230315, 1, 11.0402727892091, 0.00890208646409141,
                                      "<unicode> <unicode> InjPress", 0.374128845490911, 1.12238653647273,
                                      3, 0.0366670342771749, 0.98996111449631, "<unicode> Interaction terms",
                                      0.778094866011386, 0.778094866011386, 1, 0.0762583037014891,
                                      0.788670012907781, "<unicode> <unicode> Material<unicode><unicode><unicode>InjTemp",
                                      0.342200526962543, 0.342200526962543, 1, 0.0335378536112039,
                                      0.858752480786647, "<unicode> <unicode> Material<unicode><unicode><unicode>InjPress",
                                      0.00209114349880224, 0.00209114349880224, 1, 0.00020494551883179,
                                      0.988890269483188, "<unicode> <unicode> InjTemp<unicode><unicode><unicode>InjPress",
                                      10.2034116711698, 91.8307050405284, 9, "", "", "Error",
                                      1.76791075799493, 1.76791075799493, 1, 0.157038055243888, 0.702258218866732, "<unicode> Lack of fit",
                                      11.2578492853167, 90.0627942825334, 8, "", "", "<unicode> Pure error", "",
                                      460.478006896861, 15, "", "", "Total"))
})

test_that("34.2 Data example 1 (factorial, coded) - Coded Coefficients table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 29.633570586875, "", 3.71582056009637e-11, 0.798569489429763,
                                      "(Intercept)", 37.1083180350849, "", "A", 3.364812729375, 6.72962545875,
                                      0.00226090333532432, 0.798569489429763, "Material", 4.21355032206116,
                                      1, "C", 2.146582048125, 4.29316409625, 0.024876494295309, 0.798569489429763,
                                      "InjTemp", 2.68803413671341, 1, "B", 2.653399331875, 5.30679866375,
                                      0.00890208646409137, 0.798569489429763, "InjPress", 3.32269059486573,
                                      1, "AC", -0.220524214375001, -0.441048428750001, 0.788670012907782,
                                      0.798569489429764, "Material<unicode>InjTemp", -0.276149060656538,
                                      1, "AB", -0.146244770625, -0.29248954125, 0.858752480786647,
                                      0.798569489429763, "Material<unicode>InjPress", -0.183133431167561,
                                      1, "CB", 0.0114322556249987, 0.0228645112499974, 0.98889026948318,
                                      0.798569489429763, "InjTemp<unicode>InjPress", 0.0143159183719405,
                                      1))
})

test_that("34.3 Data example 1 (factorial, coded) - Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Strength = 29.63 + 3.36 A + 2.15 B + 2.65 C <unicode> 0.22 AB <unicode> 0.15 AC + 0.01 BC"
                                 ))
})

test_that("34.4 Data example 1 (factorial, coded) - Model Summary table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.667625439705684, 0.369719352330779, 0.80057526382341, 3.19427795771905
                                 ))
})

#### Uncoded, factorial design ####
options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- c("Strength")
options$fixedFactorsFactorial <- c("Material")
options$continuousFactorsFactorial <- c("InjPress", "InjTemp")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Material"),
  list(components = "InjTemp"),
  list(components = "InjPress"),
  list(components = c("Material", "InjTemp")),
  list(components = c("Material", "InjPress")),
  list(components = c("InjPress", "InjTemp"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample1.csv", options)

test_that("35.1 Data example 1 (factorial, uncoded) - ANOVA table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(61.4412169760555, 368.647301856333, 6, 6.02163462145316, 0.00885308674084688,
                                      "Model", 122.50830510662, 367.52491531986, 3, 12.0066022086292,
                                      0.00168927803159426, "<unicode> Linear terms", 181.151435260225,
                                      181.151435260225, 1, 17.7540063165417, 0.00226090333532432,
                                      "<unicode> <unicode> Material", 73.7250318293203, 73.7250318293203,
                                      1, 7.22552752013658, 0.0248764942953091, "<unicode> <unicode> InjTemp",
                                      112.648448230315, 112.648448230315, 1, 11.0402727892091, 0.00890208646409141,
                                      "<unicode> <unicode> InjPress", 0.374128845490911, 1.12238653647273,
                                      3, 0.0366670342771749, 0.98996111449631, "<unicode> Interaction terms",
                                      0.778094866011386, 0.778094866011386, 1, 0.0762583037014891,
                                      0.788670012907781, "<unicode> <unicode> Material<unicode><unicode><unicode>InjTemp",
                                      0.342200526962543, 0.342200526962543, 1, 0.0335378536112039,
                                      0.858752480786647, "<unicode> <unicode> Material<unicode><unicode><unicode>InjPress",
                                      0.00209114349880224, 0.00209114349880224, 1, 0.00020494551883179,
                                      0.988890269483188, "<unicode> <unicode> InjTemp<unicode><unicode><unicode>InjPress",
                                      10.2034116711698, 91.8307050405284, 9, "", "", "Error",
                                      1.76791075799493, 1.76791075799493, 1, 0.157038055243888, 0.702258218866732, "<unicode> Lack of fit",
                                      11.2578492853167, 90.0627942825334, 8, "", "", "<unicode> Pure error", "",
                                      460.478006896861, 15, "", "", "Total"))
})

test_that("35.2 Data example 1 (factorial, uncoded) - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", -4.37814587750002, "", 0.891657355106339, 31.247556885468,
                                  "(Intercept)", -0.140111621959672, "", "A1", -6.52334568520829,
                                  -6.72962545875, 0.537140590257635, 10.1676152659357, "Material1",
                                  -0.641580696612634, 162.111111111113, "C", 0.2816380375, 4.29316409625,
                                  0.424553064221281, 0.336706460868775, "InjTemp", 0.836449757374164,
                                  9.99999999999987, "B", 0.0669973736666668, 5.30679866375, 0.805010858794851,
                                  0.263502536196682, "InjPress", 0.25425703537312, 153.111111111115,
                                  "A1C", 0.0294032285833329, 0.441048428750001, 0.788670012907786,
                                  0.106475931923969, "Material1<unicode>InjTemp", 0.276149060656533,
                                  153.111111111113, "A1B", 0.00389986055, 0.29248954125, 0.858752480786647,
                                  0.0212951863847937, "Material1<unicode>InjPress", 0.183133431167561,
                                  10.0000000000001, "CB", 4.06480199999987e-05, 0.0228645112499974,
                                  0.988890269483179, 0.00283935818463916, "InjTemp<unicode>InjPress",
                                  0.0143159183719417, 162.111111111115))
})

test_that("35.3 Data example 1 (factorial, uncoded) - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Formula1", "A1"))
})

test_that("35.4 Data example 1 (factorial, uncoded) - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Strength = -4.38 <unicode> 6.52 A1 + 0.28 B + 0.07 C + 0.03 A1B + 0 A1C + 0 BC"
                                 ))
})

test_that("35.5 Data example 1 (factorial, uncoded) - Model Summary table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.667625439705684, 0.369719352330778, 0.80057526382341, 3.19427795771906
                                 ))
})

### Data example 2 ####

#### Coded, factorial design ####
options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- c("Distance")
options$fixedFactorsFactorial <- c("Ball")
options$continuousFactorsFactorial <- c("Angle", "Vertical")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Ball"),
  list(components = "Angle"),
  list(components = "Vertical"),
  list(components = c("Ball", "Angle")),
  list(components = c("Angle", "Vertical")),
  list(components = c("Ball", "Vertical"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample2.csv", options)

test_that("36.1 Data example 2 (factorial, coded) - ANOVA table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(3442.47916666667, 20654.875, 6, 28.3445022585625, 2.35137006826627e-05,
                                      "Model", 6758.22916666667, 20274.6875, 3, 55.6455486305678,
                                      3.9217489127851e-06, "<unicode> Linear terms", 826.5625, 826.5625,
                                      1, 6.80570644405055, 0.0283276128893302, "<unicode> <unicode> Ball",
                                      4257.5625, 4257.5625, 1, 35.055692149351, 0.000223251267369553,
                                      "<unicode> <unicode> Angle", 15190.5625, 15190.5625, 1, 125.075247298302,
                                      1.39986713911565e-06, "<unicode> <unicode> Vertical", 126.729166666667,
                                      380.1875, 3, 1.04345588655726, 0.419334533008106, "<unicode> Interaction terms",
                                      85.5625, 85.5625, 1, 0.7044999714106, 0.423009692024339, "<unicode> <unicode> Ball<unicode><unicode><unicode>Angle",
                                      280.5625, 280.5625, 1, 2.31008062210532, 0.162858010109754,
                                      "<unicode> <unicode> Angle<unicode><unicode><unicode>Vertical",
                                      14.0625, 14.0625, 1, 0.115787066155869, 0.741456839635441, "<unicode> <unicode> Ball<unicode><unicode><unicode>Vertical",
                                      121.451388888889, 1093.0625, 9, "", "", "Error",
                                      162.562499999999, 162.562499999999, 1, 1.39763567974207, 0.27106435980379, "<unicode> Lack of fit",
                                      116.3125, 930.5, 8, "", "", "<unicode> Pure error", "", 21747.9375,
                                      15, "", "", "Total"))
})

test_that("36.2 Data example 2 (factorial, coded) - Coded Coefficients table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 260.4375, "", 8.41437497943459e-15, 2.75512464428663,
                                      "(Intercept)", 94.5283911347079, "", "A", -7.1875, -14.375,
                                      0.0283276128893302, 2.75512464428663, "Ball", -2.60877489332647,
                                      1, "B", 16.3125, 32.625, 0.000223251267369552, 2.75512464428663,
                                      "Angle", 5.92078475789747, 1, "C", 30.8125, 61.625, 1.39986713911565e-06,
                                      2.75512464428663, "Vertical", 11.1837045426952, 1, "AB", -2.3125,
                                      -4.62499999999999, 0.42300969202434, 2.75512464428663, "Ball<unicode>Angle",
                                      -0.839344965678951, 1, "BC", 4.1875, 8.37500000000001, 0.162858010109754,
                                      2.75512464428664, "Angle<unicode>Vertical", 1.51989493785108,
                                      1, "AC", 0.937500000000003, 1.87500000000001, 0.74145683963544,
                                      2.75512464428663, "Ball<unicode>Vertical", 0.340274986086063,
                                      1))
})

test_that("36.3 Data example 2 (factorial, coded) - Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Distance = 260.44 <unicode> 7.19 A + 16.31 B + 30.81 C <unicode> 2.31 AB + 4.19 BC + 0.94 AC"
                                 ))
})

test_that("36.4 Data example 2 (factorial, coded) - Model Summary table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.916232477984023, 0.841151958251185, 0.949739486790414, 11.0204985771465
                                 ))
})

#### Uncoded, factorial design ####
options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- c("Distance")
options$fixedFactorsFactorial <- c("Ball")
options$continuousFactorsFactorial <- c("Angle", "Vertical")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Ball"),
  list(components = "Angle"),
  list(components = "Vertical"),
  list(components = c("Ball", "Angle")),
  list(components = c("Angle", "Vertical")),
  list(components = c("Ball", "Vertical"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample2.csv", options)

test_that("37.1 Data example 2 (factorial, uncoded) - ANOVA table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(3442.47916666667, 20654.875, 6, 28.3445022585625, 2.35137006826627e-05,
                                      "Model", 6758.22916666667, 20274.6875, 3, 55.6455486305678,
                                      3.9217489127851e-06, "<unicode> Linear terms", 826.5625, 826.5625,
                                      1, 6.80570644405055, 0.0283276128893302, "<unicode> <unicode> Ball",
                                      4257.5625, 4257.5625, 1, 35.055692149351, 0.000223251267369553,
                                      "<unicode> <unicode> Angle", 15190.5625, 15190.5625, 1, 125.075247298302,
                                      1.39986713911565e-06, "<unicode> <unicode> Vertical", 126.729166666667,
                                      380.1875, 3, 1.04345588655726, 0.419334533008106, "<unicode> Interaction terms",
                                      85.5625, 85.5625, 1, 0.7044999714106, 0.423009692024339, "<unicode> <unicode> Ball<unicode><unicode><unicode>Angle",
                                      280.5625, 280.5625, 1, 2.31008062210532, 0.162858010109754,
                                      "<unicode> <unicode> Angle<unicode><unicode><unicode>Vertical",
                                      14.0625, 14.0625, 1, 0.115787066155869, 0.741456839635441, "<unicode> <unicode> Ball<unicode><unicode><unicode>Vertical",
                                      121.451388888889, 1093.0625, 9, "", "", "Error",
                                      162.562499999999, 162.562499999999, 1, 1.39763567974207, 0.27106435980379, "<unicode> Lack of fit",
                                      116.3125, 930.5, 8, "", "", "<unicode> Pure error", "", 21747.9375,
                                      15, "", "", "Total"))
})

test_that("37.2 Data example 2 (factorial, uncoded) - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 149.25, "", 0.00839461192900553, 44.4250500218565, "(Intercept)",
                                  3.35959103988788, "", "A1", -1.56249999999999, 14.375, 0.925731061963655,
                                  16.2995372079837, "Ball1", -0.0958616174227729, 35.0000000000002,
                                  "B", 7.50000000000001, 32.625, 0.677015204320694, 17.424938227214,
                                  "Angle", 0.430417594725623, 10, "C", 19.75, 61.625, 0.499879298316654,
                                  28.0968686471959, "Vertical", 0.702925306303524, 26.0000000000002,
                                  "A1B", 4.625, 4.62499999999999, 0.42300969202434, 5.51024928857327,
                                  "Ball1<unicode>Angle", 0.83934496567895, 26.0000000000001, "BC",
                                  16.75, 8.37500000000001, 0.162858010109755, 11.0204985771466,
                                  "Angle<unicode>Vertical", 1.51989493785107, 35.0000000000003,
                                  "A1C", -1.875, -1.87500000000001, 0.741456839635441, 5.51024928857327,
                                  "Ball1<unicode>Vertical", -0.340274986086061, 10))
})

test_that("37.3 Data example 2 (factorial, uncoded) - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Plastic", "A1"))
})

test_that("37.4 Data example 2 (factorial, uncoded) - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Distance = 149.25 <unicode> 1.56 A1 + 7.5 B + 19.75 C + 4.62 A1B + 16.75 BC <unicode> 1.87 A1C"
                                 ))
})

test_that("37.5 Data example 2 (factorial, uncoded) - Model Summary table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.916232477984023, 0.841151958251185, 0.949739486790414, 11.0204985771465
                                 ))
})


### Data example 3 ####

#### Coded, factorial design ####
options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- c("Syruploss")
options$continuousFactorsFactorial <- c("Nozzle", "Speed", "Pressure")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Nozzle"),
  list(components = "Speed"),
  list(components = "Pressure"),
  list(components = c("Nozzle", "Speed")),
  list(components = c("Nozzle", "Pressure")),
  list(components = c("Speed", "Pressure"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("38.1 Data example 3 (factorial, coded) - ANOVA table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(821.824074074058, 4930.94444444435, 6, 0.22832239880498, 0.965437895274989,
                                      "Model", 718.231481481421, 2154.69444444426, 3, 0.19954189700984,
                                      0.89617788378696, "<unicode> Linear terms", 348.444444444438,
                                      348.444444444438, 1, 0.0968062069676648, 0.757072343791272,
                                      "<unicode> <unicode> Nozzle", 1406.25, 1406.25, 1, 0.390689909736776,
                                      0.534960055678213, "<unicode> <unicode> Speed", 400, 400, 1,
                                      0.111129574325128, 0.740344432372881, "<unicode> <unicode> Pressure",
                                      925.416666666667, 2776.25, 3, 0.257102900600113, 0.85588864732127,
                                      "<unicode> Interaction terms", 1700.16666666669, 1700.16666666669,
                                      1, 0.472346994871099, 0.495286979874927, "<unicode> <unicode> Nozzle<unicode><unicode><unicode>Speed",
                                      651.041666666657, 651.041666666657, 1, 0.180874958211468, 0.672563404439722,
                                      "<unicode> <unicode> Nozzle<unicode><unicode><unicode>Pressure",
                                      425.041666666657, 425.041666666657, 1, 0.118086748717771, 0.732651462637135,
                                      "<unicode> <unicode> Speed<unicode><unicode><unicode>Pressure",
                                      3599.40189125296, 169171.888888889, 47, "", "", "Error",
                                      7882.81944444445, 157656.388888889, 20, 18.4825778298815, 6.24259819237881e-11, "<unicode> Lack of fit",
                                      426.5, 11515.5, 27, "", "", "<unicode> Pure error", "",
                                      174102.833333333, 53, "", "", "Total"))
})

test_that("38.2 Data example 3 (factorial, coded) - Coded Coefficients table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 3.05555555555555, "", 0.709895107110403, 8.16428751200976,
                                      "(Intercept)", 0.374258690799509, "", "A", -3.11111111111111,
                                      -6.22222222222222, 0.75707234379127, 9.99916925890034, "Nozzle",
                                      -0.311136958537019, 1, "B", 6.25, 12.5, 0.534960055678213, 9.99916925890034,
                                      "Speed", 0.625051925632405, 1, "C", 3.33333333333333, 6.66666666666666,
                                      0.740344432372881, 9.99916925890034, "Pressure", 0.333361027003949,
                                      1, "AB", 8.41666666666667, 16.8333333333333, 0.495286979874929,
                                      12.2464312680146, "Nozzle<unicode>Speed", 0.687275050377281,
                                      1, "AC", -5.20833333333334, -10.4166666666667, 0.67256340443972,
                                      12.2464312680146, "Nozzle<unicode>Pressure", -0.425293966817625,
                                      1, "BC", 4.20833333333334, 8.41666666666667, 0.732651462637131,
                                      12.2464312680146, "Speed<unicode>Pressure", 0.343637525188641,
                                      1))
})

test_that("38.3 Data example 3 (factorial, coded) - Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Syruploss = 3.06 <unicode> 3.11 A + 6.25 B + 3.33 C + 8.42 AB <unicode> 5.21 AC + 4.21 BC"
                                 ))
})

test_that("38.4 Data example 3 (factorial, coded) - Model Summary table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.0283220229679075, 59.9950155534021))
})

#### Coded, Response Surface design ####
options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- c("Syruploss")
options$fixedFactorsResponseSurface <- c("Nozzle")
options$continuousFactorsResponseSurface <- c("Speed", "Pressure")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("39.1 Data example 3 (response surface, coded) - Coded Coefficients table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 6.44444444444445, "", 0.486321596222451, 9.18393912021245,
                                  "(Intercept)", 0.701708097156395, "", "B", 6.25, 12.5, 0.220222088292383,
                                  5.0302506228945, "Speed", 1.24248282412689, 1, "C", 3.33333333333334,
                                  6.66666666666667, 0.510786668206292, 5.0302506228945, "Pressure",
                                  0.662657506201007, 1, "B^2", 70.5833333333334, "", 1.79939446191899e-10,
                                  8.71264965365827, "Speed^2", 8.10124774197672, 1, "C^2", -75.6666666666667,
                                  "", 2.47083118352119e-11, 8.71264965365827, "Pressure^2", -8.68469061359488,
                                  1, "A1", 5.55555555555555, "", 0.343732111495396, 5.80843310243885,
                                  "Nozzle1", 0.956463723964193, 1.33333333333333, "A2", -4.88888888888889, "",
                                  0.404224960398943, 5.80843310243885, "Nozzle2", -0.84168807708849,
                                  1.33333333333333))
})

test_that("39.2 Data example 3 (response surface, coded) - Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableEquation"]][["data"]]
  # exact comparison: expect_equal_tables() skips cells with non-ASCII characters such as the minus sign "\u2013"
  expect_identical(table[[1]][["formula"]],
                   "Syruploss = 6.444 + 6.25 B + 3.333 C + 70.583 B^2 \u2013 75.667 C^2 + 5.556 A1 \u2013 4.889 A2")
})

test_that("39.3 Data example 3 (response surface, coded) - Model Summary table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.722698781107443, 0.675387252392334, 0.754091371925468,
                                      30.181503737367))
})

test_that("39.4 Data example 3 (response surface, coded) - ANOVA table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(21881.5740740741, 131289.444444444, 6, 24.0213168864188, 8.79552139809566e-13,
                                      "Model", 700.00694444444, 2800.02777777776, 4, 0.768458821941729,
                                      0.551178118880356, "<unicode> Linear terms", 1406.25, 1406.25,
                                      1, 1.54376356825033, 0.220222088292383, "<unicode> <unicode> Speed",
                                      400, 400, 1, 0.439114970524537, 0.510786668206293, "<unicode> <unicode> Pressure",
                                      496.888888888891, 993.777777777781, 2, 0.545478374496038, 0.583189042988656,
                                      "<unicode> <unicode> Nozzle", 64244.7083333333, 128489.416666667,
                                      2, 70.5270330153729, 7.05757583469432e-15, "<unicode> Squared terms",
                                      59784.0833333334, 59784.0833333334, 1, 65.6302149768829, 1.79939446191899e-10,
                                      "<unicode> <unicode> Speed^2", 68705.3333333334, 68705.3333333334,
                                      1, 75.423851053863, 2.47083118352119e-11, "<unicode> <unicode> Pressure^2",
                                      910.9231678487, 42813.3888888889, 47, "", "", "Error", 1564.89444444444,
                                      31297.8888888889, 20, 3.6691546176892, 0.000976060615722336,
                                      "<unicode> Lack of fit", 426.5, 11515.5, 27, "", "", "<unicode> Pure error",
                                      "", 174102.833333333, 53, "", "", "Total"))
})

test_that("39.5 Data example 3 (response surface, coded) - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1, "A1", 2, "A2"))
})



#### Uncoded, Response Surface design ####
options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- c("Syruploss")
options$fixedFactorsResponseSurface <- c("Nozzle")
options$continuousFactorsResponseSurface <- c("Speed", "Pressure")
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("40.1 Data example 3 (response surface, uncoded) - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 1818.94444444447, "", 7.17574678375441e-07, 318.114470543182,
                                  "(Intercept)", 5.71789281178757, "", "B", -42.0375000000004,
                                  12.5, 2.28066307580887e-10, 5.23363674597155, "Speed", -8.03217763104358,
                                  433.000000000006, "C", 91.4666666666664, 6.66666666666667, 2.28214646124788e-11,
                                  10.5034716639313, "Pressure", 8.70823186782719, 109.000000000002,
                                  "B^2", 0.176458333333335, "", 1.79939446191843e-10, 0.0217816241341456,
                                  "Speed^2", 8.10124774197681, 433.000000000006, "C^2", -3.02666666666666,
                                  "", 2.47083118352093e-11, 0.348505986146329, "Pressure^2", -8.68469061359492,
                                  109.000000000002, "A1", 5.55555555555592, "", 0.343732111495362,
                                  5.80843310243881, "Nozzle1", 0.956463723964262, 1.33333333333333, "A2", -4.88888888888902,
                                  "", 0.404224960398928, 5.80843310243881, "Nozzle2", -0.841688077088519,
                                  1.33333333333333))
})

test_that("40.2 Data example 3 (response surface, uncoded) - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1, "A1", 2, "A2"))
})

test_that("40.3 Data example 3 (response surface, uncoded) - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Syruploss = 1818.94 <unicode> 42.04 A + 91.47 B + 0.18 A^2 <unicode> 3.03 B^2 + 5.56 C1 <unicode> 4.89 C2"
                                 ))
})

test_that("40.4 Data example 3 (response surface, uncoded) - Model Summary table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.722698781107446, 0.675387252392338, 0.754091371925471, 30.1815037373668
                                 ))
})


# Uncoded Residual Df = 0 handling ####
# The ANOVA used to treat the continuous predictors as factors in uncoded units, so the center point made it saturated.
# It now uses the predictors in coded units, like the coded analysis.

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$continuousFactorsFactorial <- c("A", "B", "C")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/oneCenterPointFactorial.csv", options)

test_that("41.1 Saturated design handling - ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(122.7259174713, 859.081422299103, 7, 1.11103241899578, 0.62564091323329,
                                      "Model", 109.767918799326, 329.303756397979, 3, 0.993724217871647,
                                      0.610299373880363, "<unicode> Linear terms", 20.4988060432464, 20.4988060432464, 1,
                                      0.185574803872046, 0.741048872740814, "<unicode> <unicode> A", 153.781480665113, 153.781480665113,
                                      1, 1.39217708843015, 0.447579170584851, "<unicode> <unicode> B", 155.02346968962,
                                      155.02346968962, 1, 1.40342076131274, 0.446316687483796, "<unicode> <unicode> C",
                                      132.444416475281, 529.777665901123, 4, 1.19901356983888, 0.587221041575636,
                                      "<unicode> Interaction terms", 2.17033944907811, 2.17033944907811, 1, 0.0196479890950102,
                                      0.911341828758052, "<unicode> <unicode> A<unicode><unicode><unicode>B", 518.237753393667, 518.237753393667, 1,
                                      4.69158395090061, 0.275353167962136, "<unicode> <unicode> B<unicode><unicode><unicode>C", 3.3559860453033, 3.3559860453033,
                                      1, 0.0303815964130099, 0.890138865476036, "<unicode> <unicode> A<unicode><unicode><unicode>C", 6.01358701307385,
                                      6.01358701307385, 1, 0.0544407429468962, 0.854071207712093, "<unicode> <unicode> A<unicode><unicode><unicode>B<unicode><unicode><unicode>C",
                                      110.461148903492, 110.461148903492, 1, "", "",
                                      "Error", "", 969.542571202595, 8, "",
                                      "", "Total"))
})

test_that("41.2 Saturated design handling - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 100.148696226667, "", 0.022260826815119, 3.50334996671428,
                                      "(Intercept)", 28.5865520653634, "", "A", 1.60073444250001,
                                      3.20146888500001, 0.741048872740814, 3.7158637775, "A", 0.430783941056356,
                                      1, "B", 4.38436826500001, 8.76873653000001, 0.447579170584851,
                                      3.7158637775, "B", 1.17990554216435, 1, "C", 4.40203744999999,
                                      8.80407489999998, 0.446316687483796, 3.7158637775, "C", 1.18466061018029,
                                      1, "AB", 0.520857400000005, 1.04171480000001, 0.911341828758052,
                                      3.7158637775, "A<unicode>B", 0.140171284844687, 1, "BC", 8.04858491749999,
                                      16.097169835, 0.275353167962136, 3.7158637775, "B<unicode>C",
                                      2.16600645218351, 1, "AC", 0.647686849999992, 1.29537369999998,
                                      0.890138865476036, 3.7158637775, "A<unicode>C", 0.174303173846634,
                                      1, "ABC", 0.867005407499994, 1.73401081499999, 0.854071207712093,
                                      3.7158637775, "A<unicode>B<unicode>C", 0.233325401418054, 1
                                 ))
})

test_that("41.3 Saturated design handling - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 100.149 + 1.601 A + 4.384 B + 4.402 C + 0.521 AB + 8.049 BC + 0.648 AC + 0.867 ABC"))
})

test_that("41.4 Saturated design handling - Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.0885503973984001, 0, 0.8860687996748, 10.5100499001428))
})

# Uncoded aliased terms handling ####
# With the continuous predictors as factors, the ANOVA used to drop all terms but A here (jasp-stats/INTERNAL-jasp#3377).
# It now uses the predictors in coded units, so its p-values for these 1-df terms equal those of the coefficients.

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$continuousFactorsFactorial <- c("A", "B", "C")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/twoCenterPointFactorial.csv", options)

test_that("42.1 Aliased terms handling - ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(131.789445221657, 922.526116551601, 7, 0.609062731722389, 0.739795250787739,
                                      "Model", 81.7249364625893, 245.174809387768, 3, 0.377690436195596,
                                      0.782514431289558, "<unicode> Linear terms", 5.61077871514618, 5.61077871514618, 1,
                                      0.0259301206222484, 0.886866808752451, "<unicode> <unicode> A", 67.1096301575722, 67.1096301575722,
                                      1, 0.310146040905659, 0.633593302894651, "<unicode> <unicode> B", 172.45440051505,
                                      172.45440051505, 1, 0.796995147058882, 0.466195805480084, "<unicode> <unicode> C",
                                      169.337826790958, 677.351307163832, 4, 0.782591953367483, 0.627699401455886,
                                      "<unicode> Interaction terms", 5.56079929788496, 5.56079929788496, 1, 0.0256991415756653,
                                      0.887365396018913, "<unicode> <unicode> A<unicode><unicode><unicode>B", 581.89138353693, 581.89138353693, 1,
                                      2.68920136226875, 0.242710003420074, "<unicode> <unicode> B<unicode><unicode><unicode>C", 79.8250414862999, 79.8250414862999,
                                      1, 0.36891010312493, 0.605373737327509, "<unicode> <unicode> A<unicode><unicode><unicode>C", 10.0740828427165,
                                      10.0740828427165, 1, 0.0465572065005873, 0.849172159620474, "<unicode> <unicode> A<unicode><unicode><unicode>B<unicode><unicode><unicode>C",
                                      216.380741026405, 432.761482052811, 2, "", "",
                                      "Error", 321.4372104348, 321.4372104348, 1, 2.88739558555347,
                                      0.338631485697663, "<unicode> Lack of fit", 111.324271618011, 111.324271618011, 1,
                                      "", "", "<unicode> Pure error", "", 1355.28759860441,
                                      9, "", "", "Total"))
})

test_that("42.2 Aliased terms handling - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 102.596932367, "", 0.00204933629173055, 4.65167433325255,
                                      "(Intercept)", 22.0559147130281, "", "A", 0.837464828750004,
                                      1.67492965750001, 0.886866808752451, 5.20073000917185, "A",
                                      0.161028322422636, 1, "B", -2.89632590875, -5.7926518175, 0.633593302894651,
                                      5.20073000917185, "B", -0.556907569445468, 1, "C", -4.64293011625,
                                      -9.2858602325, 0.466195805480084, 5.20073000917185, "C", -0.892745846844936,
                                      1, "AB", 0.833726521249994, 1.66745304249999, 0.887365396018913,
                                      5.20073000917185, "A<unicode>B", 0.160309518044517, 1, "BC",
                                      8.52856511625, 17.0571302325, 0.242710003420074, 5.20073000917185,
                                      "B<unicode>C", 1.63987845960265, 1, "AC", -3.15881784625, -6.3176356925,
                                      0.605373737327508, 5.20073000917185, "A<unicode>C", -0.607379702595444,
                                      1, "ABC", -1.12216770375, -2.24433540750001, 0.849172159620473,
                                      5.20073000917185, "A<unicode>B<unicode>C", -0.215771190154263,
                                      1))
})

test_that("42.3 Aliased terms handling - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 102.6 + 0.84 A <unicode> 2.9 B <unicode> 4.64 C + 0.83 AB + 8.53 BC <unicode> 3.16 AC <unicode> 1.12 ABC"
                                 ))
})

test_that("42.4 Aliased terms handling - Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.680686606666776, 14.7098858264232))
})

# Response Optimizer ####

## Factorial design, basic example ####
options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- c("Strength")
options$fixedFactorsFactorial <- c("Material")
options$continuousFactorsFactorial <- c("InjPress", "InjTemp")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- FALSE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Material"),
  list(components = "InjTemp"),
  list(components = "InjPress"),
  list(components = c("Material", "InjTemp")),
  list(components = c("Material", "InjPress")),
  list(components = c("InjPress", "InjTemp"))
)
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "maximize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Strength"
  )
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample1.csv", options)

test_that("43.1 Response Optimizer Factorial Basic Test - ANOVA table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(61.4412169760555, 368.647301856333, 6, 6.02163462145316, 0.00885308674084688,
                                      "Model", 122.50830510662, 367.52491531986, 3, 12.0066022086292,
                                      0.00168927803159426, "<unicode> Linear terms", 181.151435260225,
                                      181.151435260225, 1, 17.7540063165417, 0.00226090333532432,
                                      "<unicode> <unicode> Material", 73.7250318293203, 73.7250318293203,
                                      1, 7.22552752013658, 0.0248764942953091, "<unicode> <unicode> InjTemp",
                                      112.648448230315, 112.648448230315, 1, 11.0402727892091, 0.00890208646409141,
                                      "<unicode> <unicode> InjPress", 0.374128845490911, 1.12238653647273,
                                      3, 0.0366670342771749, 0.98996111449631, "<unicode> Interaction terms",
                                      0.778094866011386, 0.778094866011386, 1, 0.0762583037014891,
                                      0.788670012907781, "<unicode> <unicode> Material<unicode><unicode><unicode>InjTemp",
                                      0.342200526962543, 0.342200526962543, 1, 0.0335378536112039,
                                      0.858752480786647, "<unicode> <unicode> Material<unicode><unicode><unicode>InjPress",
                                      0.00209114349880224, 0.00209114349880224, 1, 0.00020494551883179,
                                      0.988890269483188, "<unicode> <unicode> InjTemp<unicode><unicode><unicode>InjPress",
                                      10.2034116711698, 91.8307050405284, 9, "", "", "Error",
                                      1.76791075799493, 1.76791075799493, 1, 0.157038055243888, 0.702258218866732, "<unicode> Lack of fit",
                                      11.2578492853167, 90.0627942825334, 8, "", "", "<unicode> Pure error", "",
                                      460.478006896861, 15, "", "", "Total"))
})

test_that("43.2 Response Optimizer Factorial Basic Test - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-4.37814587750002, "", 0.891657355106339, 31.247556885468, "(Intercept)",
                                  -0.140111621959672, "", -6.52334568520829, -6.72962545875, 0.537140590257635,
                                  10.1676152659357, "Material1", -0.641580696612634, 162.111111111113,
                                  0.2816380375, 4.29316409625, 0.424553064221281, 0.336706460868775,
                                  "InjTemp", 0.836449757374164, 9.99999999999987, 0.0669973736666668,
                                  5.30679866375, 0.805010858794851, 0.263502536196682, "InjPress",
                                  0.25425703537312, 153.111111111115, 0.0294032285833329, 0.441048428750001,
                                  0.788670012907786, 0.106475931923969, "Material1<unicode>InjTemp",
                                  0.276149060656533, 153.111111111113, 0.00389986055, 0.29248954125,
                                  0.858752480786647, 0.0212951863847937, "Material1<unicode>InjPress",
                                  0.183133431167561, 10.0000000000001, 4.06480199999987e-05, 0.0228645112499974,
                                  0.988890269483179, 0.00283935818463916, "InjTemp<unicode>InjPress",
                                  0.0143159183719417, 162.111111111115))
})

test_that("43.3 Response Optimizer Factorial Basic Test - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Formula1", "Material1"))
})

test_that("43.4 Response Optimizer Factorial Basic Test - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Strength = -4.38 <unicode> 6.52 Material1 + 0.28 InjTemp + 0.07 InjPress + 0.03 Material1<unicode>InjTemp + 0 Material1<unicode>InjPress + 0 InjTemp<unicode>InjPress"
                                 ))
})

test_that("43.5 Response Optimizer Factorial Basic Test - Model Summary table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.667625439705684, 0.369719352330778, 0.80057526382341, 3.19427795771906
                                 ))
})

test_that("43.6 Response Optimizer Factorial Basic Test - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot43")
})

test_that("43.7 Response Optimizer Factorial Basic Test - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(150, 100, "Formula2", 37.44, 0.96102393083596))
})

test_that("43.8 Response Optimizer Factorial Basic Test - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Maximize", 1, 19.21893629, "Strength", 38.18213907, "", 1))
})

test_that("43.9 Response Optimizer Factorial Basic Test - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(150, 100, "Formula2", 37.44, 0.96102393083596))
})

## Factorial design, multiple discrete levels example ####
options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- c("Result")
options$fixedFactorsFactorial <- c("A", "B")
options$continuousFactorsFactorial <- c("C")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("C", "B"))
)
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "maximize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Result"
  )
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/3level3facFullMixed.csv", options)

test_that("44.1 Response Optimizer Factorial Multiple Discrete Levels - ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 # continuous C (3 levels) has 1 df, as in coded units
                                 list(89.091802062636, 1158.19342681427, 13, 0.750858448131374, 0.693532671525834,
                                      "Model", 56.0321731781358, 280.160865890679, 5, 0.472234589759275,
                                      0.790524002337208, "<unicode> Linear terms", 132.136684132621, 264.273368265242, 2,
                                      1.1136372067016, 0.357756602072616, "<unicode> <unicode> A", 5.81490099225334, 11.6298019845067,
                                      2, 0.0490075117350449, 0.952349027172044, "<unicode> <unicode> B", 4.2576956409298,
                                      4.2576956409298, 1, 0.035883511923091, 0.852681849700622, "<unicode> <unicode> C",
                                      109.754070115449, 878.032560923589, 8, 0.924998359613937, 0.527213439001029,
                                      "<unicode> Interaction terms", 61.064862061605, 244.25944824642, 4, 0.514649681580103,
                                      0.726389230000811, "<unicode> <unicode> A<unicode><unicode><unicode>B", 167.514032466005, 335.028064932009, 2,
                                      1.41179461572933, 0.278707905220284, "<unicode> <unicode> A<unicode><unicode><unicode>C", 149.37252387258, 298.74504774516,
                                      2, 1.25889945956621, 0.316399661607651, "<unicode> <unicode> B<unicode><unicode><unicode>C", 118.653259192002,
                                      1542.49236949602, 13, "", "", "Error",
                                      "", 2700.68579631029, 26, "", "",
                                      "Total"))
})

test_that("44.2 Response Optimizer Factorial Multiple Discrete Levels Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 98.4529205788889, "", 1.70153005371998e-10, 5.54634619247801,
                                  "(Intercept)", 17.7509511960165, "", "A1", -5.34498071555557,
                                  "", 0.507554779864767, 7.84371800701877, "A1", -0.681434583799767,
                                  9.33333333333329, "A2", -10.8911033855555, "", 0.188313712958564,
                                  7.84371800701877, "A2", -1.38851286798045, 9.33333333333329,
                                  "B1", -8.53150628555557, "", 0.296488623192891, 7.84371800701877,
                                  "B1", -1.08768651268714, 9.33333333333329, "B2", -1.68173426999999, "", 0.833557569604471,
                                  7.84371800701877, "B2", -0.214405243596867, 9.33333333333329, "C", 0.00972704778888895,
                                  0.972704778888887, 0.852681849700621, 0.051349187852931, "C",
                                  0.18942943784716, 1, "A1B1", 5.98538610111112, "", 0.176988011704404,
                                  4.19264363153337, "A1<unicode>B1", 1.42759238016184, 1.77777777777778,
                                  "A2B1", -3.02668897888889, "", 0.483136777711496, 4.19264363153336,
                                  "A2<unicode>B1", -0.721904660850449, 1.77777777777778, "A1B2",
                                  -3.18827553444445, "", 0.460559043006801, 4.19264363153336,
                                  "A1<unicode>B2", -0.760445154571462, 1.77777777777778, "A2B2",
                                  2.02817473888889, "", 0.636612697706785, 4.19264363153336, "A2<unicode>B2",
                                  0.483746036423117, 1.77777777777778, "A1C", 0.0326199088444446,
                                  "", 0.66068883928948, 0.0726187178784587, "A1<unicode>C", 0.449194227017892,
                                  9.33333333333329, "A2C", 0.0855210738777776, "", 0.2600375948281,
                                  0.0726187178784587, "A2<unicode>C", 1.17767259428779, 9.33333333333329,
                                  "B1C", 0.0942753487444446, "", 0.216770301305974, 0.0726187178784587,
                                  "B1<unicode>C", 1.29822381196859, 9.33333333333329, "B2C", 0.0102407817111111,
                                  "", 0.890014944386283, 0.0726187178784587, "B2<unicode>C", 0.14102124094577,
                                  9.33333333333329))
})

test_that("44.3 Response Optimizer Factorial Multiple Discrete Levels Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1, "A1", 2, "A2", 1, "B1", 2, "B2"))
})

test_that("44.4 Response Optimizer Factorial Multiple Discrete Levels Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 98.45 <unicode> 5.34 A1 <unicode> 10.89 A2 <unicode> 8.53 B1 <unicode> 1.68 B2 + 0.01 C + 5.99 A1B1 <unicode> 3.03 A2B1 <unicode> 3.19 A1B2 + 2.03 A2B2 + 0.03 A1C + 0.09 A2C + 0.09 B1C + 0.01 B2C"
                                 ))
})

test_that("44.5 Response Optimizer Factorial Multiple Discrete Levels Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.428851600729195, 10.8928076817688))
})

test_that("44.6 Response Optimizer Factorial Multiple Discrete Levels Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot44")
})

test_that("44.7 Response Optimizer Factorial Multiple Discrete Levels Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(3, 3, 50, 116.054, 0.943388705160755))
})

test_that("44.8 Response Optimizer Factorial Multiple Discrete Levels Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Maximize", 1, 80.91818207, "Result", 118.1628046, "", 1))
})

test_that("44.9 Response Optimizer Factorial Multiple Discrete Levels Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(3, 3, 50, 116.054, 0.943388705160755))
})

## Factorial design, multivariate outcome ####
options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- c("Strength", "Density")
options$fixedFactorsFactorial <- c("Material")
options$continuousFactorsFactorial <- c("InjPress", "InjTemp")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- FALSE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Material"),
  list(components = "InjTemp"),
  list(components = "InjPress"),
  list(components = c("Material", "InjTemp")),
  list(components = c("Material", "InjPress")),
  list(components = c("InjPress", "InjTemp"))
)
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "maximize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Strength"
  ),
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Density"
  )
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample1.csv", options)

test_that("45.1 Response Optimizer Factorial Multivariate Outcome - ANOVA table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.282635417212939, 1.69581250327764, 6, 29.2340255777469, 2.06537456883308e-05,
                                      "Model", 0.549142488647137, 1.64742746594141, 3, 56.7998367552184,
                                      3.59393889660401e-06, "<unicode> Linear terms", 0.669433085778748,
                                      0.669433085778748, 1, 69.2419377062771, 1.61404212637586e-05,
                                      "<unicode> <unicode> Material", 0.0216428384881839, 0.0216428384881839,
                                      1, 2.23859875799617, 0.168820796228591, "<unicode> <unicode> InjTemp",
                                      0.956351541674477, 0.956351541674477, 1, 98.9189738013818, 3.74374736566879e-06,
                                      "<unicode> <unicode> InjPress", 0.0161283457787417, 0.0483850373362252,
                                      3, 1.66821440027544, 0.242389251650902, "<unicode> Interaction terms",
                                      0.0438625219544172, 0.0438625219544172, 1, 4.5368627235908,
                                      0.0620223667487924, "<unicode> <unicode> Material<unicode><unicode><unicode>InjTemp",
                                      0.00181674357385679, 0.00181674357385679, 1, 0.187912500952854,
                                      0.674864178734997, "<unicode> <unicode> Material<unicode><unicode><unicode>InjPress",
                                      0.0027057718079512, 0.0027057718079512, 1, 0.279867976282665,
                                      0.609585425025631, "<unicode> <unicode> InjTemp<unicode><unicode><unicode>InjPress",
                                      0.00966802934687458, 0.0870122641218712, 9, "", "", "Error",
                                      0.00114437119258799, 0.00114437119258799, 1, 0.106616911495005, 0.752407691342665, "<unicode> Lack of fit",
                                      0.0107334866161604, 0.0858678929292833, 8, "", "", "<unicode> Pure error",
                                      "", 1.78282476739951, 15, "", "", "Total"))
})

test_that("45.2 Response Optimizer Factorial Multivariate Outcome - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1.234794588, "", 0.231291686578764, 0.961861059208525, "(Intercept)",
                                  1.28375566946858, "", 0.81833402642292, 0.4090944529625, 0.0280555349610261,
                                  0.312979130661761, "Material1", 2.61466004040793, 162.11111111111,
                                  -0.010105538445, -0.0735575259375, 0.355028857575443, 0.0103644849509566,
                                  "InjTemp", -0.975015979358171, 9.99999999999987, 0.00224259241000001,
                                  0.4889661393375, 0.788421173410997, 0.00811112463925603, "InjPress",
                                  0.276483534619399, 153.111111111115, -0.00698112709416669, -0.1047169064125,
                                  0.0620223667487917, 0.00327753792195615, "Material1<unicode>InjTemp",
                                  -2.12999124965123, 153.11111111111, 0.000284155166833333, 0.0213116375125001,
                                  0.674864178734998, 0.00065550758439123, "Material1<unicode>InjPress",
                                  0.433488755278442, 9.9999999999999, 4.62373633999999e-05, 0.0260085169125,
                                  0.609585425025632, 8.74010112521639e-05, "InjTemp<unicode>InjPress",
                                  0.52902549681718, 162.111111111116))
})

test_that("45.3 Response Optimizer Factorial Multivariate Outcome - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Formula1", "Material1"))
})

test_that("45.4 Response Optimizer Factorial Multivariate Outcome - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Density = 1.23 + 0.82 Material1 <unicode> 0.01 InjTemp + 0 InjPress <unicode> 0.01 Material1<unicode>InjTemp + 0 Material1<unicode>InjPress + 0 InjTemp<unicode>InjPress"
                                 ))
})

test_that("45.5 Response Optimizer Factorial Multivariate Outcome - Model Summary table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.91865692980323, 0.845749437256495, 0.951194157881938, 0.0983261376586844
                                 ))
})

test_that("45.6 Response Optimizer Factorial Multivariate Outcome - ANOVA table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(61.4412169760555, 368.647301856333, 6, 6.02163462145316, 0.00885308674084688,
                                      "Model", 122.50830510662, 367.52491531986, 3, 12.0066022086292,
                                      0.00168927803159426, "<unicode> Linear terms", 181.151435260225,
                                      181.151435260225, 1, 17.7540063165417, 0.00226090333532432,
                                      "<unicode> <unicode> Material", 73.7250318293203, 73.7250318293203,
                                      1, 7.22552752013658, 0.0248764942953091, "<unicode> <unicode> InjTemp",
                                      112.648448230315, 112.648448230315, 1, 11.0402727892091, 0.00890208646409141,
                                      "<unicode> <unicode> InjPress", 0.374128845490911, 1.12238653647273,
                                      3, 0.0366670342771749, 0.98996111449631, "<unicode> Interaction terms",
                                      0.778094866011386, 0.778094866011386, 1, 0.0762583037014891,
                                      0.788670012907781, "<unicode> <unicode> Material<unicode><unicode><unicode>InjTemp",
                                      0.342200526962543, 0.342200526962543, 1, 0.0335378536112039,
                                      0.858752480786647, "<unicode> <unicode> Material<unicode><unicode><unicode>InjPress",
                                      0.00209114349880224, 0.00209114349880224, 1, 0.00020494551883179,
                                      0.988890269483188, "<unicode> <unicode> InjTemp<unicode><unicode><unicode>InjPress",
                                      10.2034116711698, 91.8307050405284, 9, "", "", "Error",
                                      1.76791075799493, 1.76791075799493, 1, 0.157038055243888, 0.702258218866732, "<unicode> Lack of fit",
                                      11.2578492853167, 90.0627942825334, 8, "", "", "<unicode> Pure error", "",
                                      460.478006896861, 15, "", "", "Total"))
})

test_that("45.7 Response Optimizer Factorial Multivariate Outcome - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-4.37814587750002, "", 0.891657355106339, 31.247556885468, "(Intercept)",
                                  -0.140111621959672, "", -6.52334568520829, -6.72962545875, 0.537140590257635,
                                  10.1676152659357, "Material1", -0.641580696612634, 162.111111111113,
                                  0.2816380375, 4.29316409625, 0.424553064221281, 0.336706460868775,
                                  "InjTemp", 0.836449757374164, 9.99999999999987, 0.0669973736666668,
                                  5.30679866375, 0.805010858794851, 0.263502536196682, "InjPress",
                                  0.25425703537312, 153.111111111115, 0.0294032285833329, 0.441048428750001,
                                  0.788670012907786, 0.106475931923969, "Material1<unicode>InjTemp",
                                  0.276149060656533, 153.111111111113, 0.00389986055, 0.29248954125,
                                  0.858752480786647, 0.0212951863847937, "Material1<unicode>InjPress",
                                  0.183133431167561, 10.0000000000001, 4.06480199999987e-05, 0.0228645112499974,
                                  0.988890269483179, 0.00283935818463916, "InjTemp<unicode>InjPress",
                                  0.0143159183719417, 162.111111111115))
})

test_that("45.8 Response Optimizer Factorial Multivariate Outcome - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Formula1", "Material1"))
})

test_that("45.9 Response Optimizer Factorial Multivariate Outcome - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Strength = -4.38 <unicode> 6.52 Material1 + 0.28 InjTemp + 0.07 InjPress + 0.03 Material1<unicode>InjTemp + 0 Material1<unicode>InjPress + 0 InjTemp<unicode>InjPress"
                                 ))
})

test_that("45.10 Response Optimizer Factorial Multivariate Outcome - Model Summary table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.667625439705684, 0.369719352330778, 0.80057526382341, 3.19427795771906
                                 ))
})

test_that("45.11 Response Optimizer Factorial Multivariate Outcome - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot45")
})

test_that("45.12 Response Optimizer Factorial Multivariate Outcome - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.598, 75, 100, "Formula2", 32.41,
                                  0.773694076197508))
})

test_that("45.13 Response Optimizer Factorial Multivariate Outcome - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Maximize", 1, 19.21893629, "Strength", 38.18213907, "", 1, "Minimize",
                                      1, "", "Density", 0.4351017656, 1.603144041, 1))
})

test_that("45.14 Response Optimizer Factorial Multivariate Outcome - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.598, 75, 100, "Formula2", 32.41,
                                  0.773694076197508))
})


## Factorial design, Manual Input Parameters ####
options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- c("Strength")
options$fixedFactorsFactorial <- c("Material")
options$continuousFactorsFactorial <- c("InjPress", "InjTemp")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- FALSE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Material"),
  list(components = "InjTemp"),
  list(components = "InjPress"),
  list(components = c("Material", "InjTemp")),
  list(components = c("Material", "InjPress")),
  list(components = c("InjPress", "InjTemp"))
)
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "maximize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Strength"
  )
)
options$optimizationPlotCustomParameters <- TRUE
options$optimizationPlotCustomParameterValues <- list(
  list(value = 100, variable = c("InjPress")),
    list(value = 90, variable = c("InjTemp")),
    list(value = "Formula1", variable = c("Material"))
  )
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample1.csv", options)

test_that("46.1 Response Optimizer Factorial Manual Input - ANOVA table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(61.4412169760555, 368.647301856333, 6, 6.02163462145316, 0.00885308674084688,
                                      "Model", 122.50830510662, 367.52491531986, 3, 12.0066022086292,
                                      0.00168927803159426, "<unicode> Linear terms", 181.151435260225,
                                      181.151435260225, 1, 17.7540063165417, 0.00226090333532432,
                                      "<unicode> <unicode> Material", 73.7250318293203, 73.7250318293203,
                                      1, 7.22552752013658, 0.0248764942953091, "<unicode> <unicode> InjTemp",
                                      112.648448230315, 112.648448230315, 1, 11.0402727892091, 0.00890208646409141,
                                      "<unicode> <unicode> InjPress", 0.374128845490911, 1.12238653647273,
                                      3, 0.0366670342771749, 0.98996111449631, "<unicode> Interaction terms",
                                      0.778094866011386, 0.778094866011386, 1, 0.0762583037014891,
                                      0.788670012907781, "<unicode> <unicode> Material<unicode><unicode><unicode>InjTemp",
                                      0.342200526962543, 0.342200526962543, 1, 0.0335378536112039,
                                      0.858752480786647, "<unicode> <unicode> Material<unicode><unicode><unicode>InjPress",
                                      0.00209114349880224, 0.00209114349880224, 1, 0.00020494551883179,
                                      0.988890269483188, "<unicode> <unicode> InjTemp<unicode><unicode><unicode>InjPress",
                                      10.2034116711698, 91.8307050405284, 9, "", "", "Error",
                                      1.76791075799493, 1.76791075799493, 1, 0.157038055243888, 0.702258218866732, "<unicode> Lack of fit",
                                      11.2578492853167, 90.0627942825334, 8, "", "", "<unicode> Pure error", "",
                                      460.478006896861, 15, "", "", "Total"))
})

test_that("46.2 Response Optimizer Factorial Manual Input - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-4.37814587750002, "", 0.891657355106339, 31.247556885468, "(Intercept)",
                                  -0.140111621959672, "", -6.52334568520829, -6.72962545875, 0.537140590257635,
                                  10.1676152659357, "Material1", -0.641580696612634, 162.111111111113,
                                  0.2816380375, 4.29316409625, 0.424553064221281, 0.336706460868775,
                                  "InjTemp", 0.836449757374164, 9.99999999999987, 0.0669973736666668,
                                  5.30679866375, 0.805010858794851, 0.263502536196682, "InjPress",
                                  0.25425703537312, 153.111111111115, 0.0294032285833329, 0.441048428750001,
                                  0.788670012907786, 0.106475931923969, "Material1<unicode>InjTemp",
                                  0.276149060656533, 153.111111111113, 0.00389986055, 0.29248954125,
                                  0.858752480786647, 0.0212951863847937, "Material1<unicode>InjPress",
                                  0.183133431167561, 10.0000000000001, 4.06480199999987e-05, 0.0228645112499974,
                                  0.988890269483179, 0.00283935818463916, "InjTemp<unicode>InjPress",
                                  0.0143159183719417, 162.111111111115))
})

test_that("46.3 Response Optimizer Factorial Manual Input - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Formula1", "Material1"))
})

test_that("46.4 Response Optimizer Factorial Manual Input - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Strength = -4.38 <unicode> 6.52 Material1 + 0.28 InjTemp + 0.07 InjPress + 0.03 Material1<unicode>InjTemp + 0 Material1<unicode>InjPress + 0 InjTemp<unicode>InjPress"
                                 ))
})

test_that("46.5 Response Optimizer Factorial Manual Input - Model Summary table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.667625439705684, 0.369719352330778, 0.80057526382341, 3.19427795771906
                                 ))
})

test_that("46.6 Response Optimizer Factorial Manual Input - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot46")
})

test_that("46.7 Response Optimizer Factorial Manual Input - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(100, 90, "Formula1", 24.55, 0.281009582520444))
})

test_that("46.8 Response Optimizer Factorial Manual Input - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Maximize", 1, 19.21893629, "Strength", 38.18213907, "", 1))
})

test_that("46.9 Response Optimizer Factorial Manual Input - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(150, 100, "Formula2", 37.44, 0.96102393083596))
})

## Factorial design, changing all options ####
options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- c("Strength", "Density")
options$fixedFactorsFactorial <- c("Material")
options$continuousFactorsFactorial <- c("InjPress", "InjTemp")
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- FALSE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Material"),
  list(components = "InjTemp"),
  list(components = "InjPress"),
  list(components = c("Material", "InjTemp")),
  list(components = c("Material", "InjPress")),
  list(components = c("InjPress", "InjTemp"))
)
options$responseOptimizerManualBounds <- TRUE
options$responseOptimizerManualTarget <- TRUE
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "maximize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 18,
    responseOptimizerTarget = 37,
    responseOptimizerUpperBound = 37,
    responseOptimizerWeight = 1.0,
    variable = "Strength"
  ),
  list(
    responseOptimizerGoal = "target",
    responseOptimizerImportance = 3,
    responseOptimizerLowerBound = 0.4,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.5,
    responseOptimizerWeight = 0.8,
    variable = "Density"
  )
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample1.csv", options)

test_that("47.1 Response Optimizer Factorial Changing All Options - ANOVA table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.282635417212939, 1.69581250327764, 6, 29.2340255777469, 2.06537456883308e-05,
                                      "Model", 0.549142488647137, 1.64742746594141, 3, 56.7998367552184,
                                      3.59393889660401e-06, "<unicode> Linear terms", 0.669433085778748,
                                      0.669433085778748, 1, 69.2419377062771, 1.61404212637586e-05,
                                      "<unicode> <unicode> Material", 0.0216428384881839, 0.0216428384881839,
                                      1, 2.23859875799617, 0.168820796228591, "<unicode> <unicode> InjTemp",
                                      0.956351541674477, 0.956351541674477, 1, 98.9189738013818, 3.74374736566879e-06,
                                      "<unicode> <unicode> InjPress", 0.0161283457787417, 0.0483850373362252,
                                      3, 1.66821440027544, 0.242389251650902, "<unicode> Interaction terms",
                                      0.0438625219544172, 0.0438625219544172, 1, 4.5368627235908,
                                      0.0620223667487924, "<unicode> <unicode> Material<unicode><unicode><unicode>InjTemp",
                                      0.00181674357385679, 0.00181674357385679, 1, 0.187912500952854,
                                      0.674864178734997, "<unicode> <unicode> Material<unicode><unicode><unicode>InjPress",
                                      0.0027057718079512, 0.0027057718079512, 1, 0.279867976282665,
                                      0.609585425025631, "<unicode> <unicode> InjTemp<unicode><unicode><unicode>InjPress",
                                      0.00966802934687458, 0.0870122641218712, 9, "", "", "Error",
                                      0.00114437119258799, 0.00114437119258799, 1, 0.106616911495005, 0.752407691342665, "<unicode> Lack of fit",
                                      0.0107334866161604, 0.0858678929292833, 8, "", "", "<unicode> Pure error",
                                      "", 1.78282476739951, 15, "", "", "Total"))
})

test_that("47.2 Response Optimizer Factorial Changing All Options - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1.234794588, "", 0.231291686578764, 0.961861059208525, "(Intercept)",
                                  1.28375566946858, "", 0.81833402642292, 0.4090944529625, 0.0280555349610261,
                                  0.312979130661761, "Material1", 2.61466004040793, 162.11111111111,
                                  -0.010105538445, -0.0735575259375, 0.355028857575443, 0.0103644849509566,
                                  "InjTemp", -0.975015979358171, 9.99999999999987, 0.00224259241000001,
                                  0.4889661393375, 0.788421173410997, 0.00811112463925603, "InjPress",
                                  0.276483534619399, 153.111111111115, -0.00698112709416669, -0.1047169064125,
                                  0.0620223667487917, 0.00327753792195615, "Material1<unicode>InjTemp",
                                  -2.12999124965123, 153.11111111111, 0.000284155166833333, 0.0213116375125001,
                                  0.674864178734998, 0.00065550758439123, "Material1<unicode>InjPress",
                                  0.433488755278442, 9.9999999999999, 4.62373633999999e-05, 0.0260085169125,
                                  0.609585425025632, 8.74010112521639e-05, "InjTemp<unicode>InjPress",
                                  0.52902549681718, 162.111111111116))
})

test_that("47.3 Response Optimizer Factorial Changing All Options - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Formula1", "Material1"))
})

test_that("47.4 Response Optimizer Factorial Changing All Options - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Density = 1.23 + 0.82 Material1 <unicode> 0.01 InjTemp + 0 InjPress <unicode> 0.01 Material1<unicode>InjTemp + 0 Material1<unicode>InjPress + 0 InjTemp<unicode>InjPress"
                                 ))
})

test_that("47.5 Response Optimizer Factorial Changing All Options - Model Summary table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.91865692980323, 0.845749437256495, 0.951194157881938, 0.0983261376586844
                                 ))
})

test_that("47.6 Response Optimizer Factorial Changing All Options - ANOVA table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(61.4412169760555, 368.647301856333, 6, 6.02163462145316, 0.00885308674084688,
                                      "Model", 122.50830510662, 367.52491531986, 3, 12.0066022086292,
                                      0.00168927803159426, "<unicode> Linear terms", 181.151435260225,
                                      181.151435260225, 1, 17.7540063165417, 0.00226090333532432,
                                      "<unicode> <unicode> Material", 73.7250318293203, 73.7250318293203,
                                      1, 7.22552752013658, 0.0248764942953091, "<unicode> <unicode> InjTemp",
                                      112.648448230315, 112.648448230315, 1, 11.0402727892091, 0.00890208646409141,
                                      "<unicode> <unicode> InjPress", 0.374128845490911, 1.12238653647273,
                                      3, 0.0366670342771749, 0.98996111449631, "<unicode> Interaction terms",
                                      0.778094866011386, 0.778094866011386, 1, 0.0762583037014891,
                                      0.788670012907781, "<unicode> <unicode> Material<unicode><unicode><unicode>InjTemp",
                                      0.342200526962543, 0.342200526962543, 1, 0.0335378536112039,
                                      0.858752480786647, "<unicode> <unicode> Material<unicode><unicode><unicode>InjPress",
                                      0.00209114349880224, 0.00209114349880224, 1, 0.00020494551883179,
                                      0.988890269483188, "<unicode> <unicode> InjTemp<unicode><unicode><unicode>InjPress",
                                      10.2034116711698, 91.8307050405284, 9, "", "", "Error",
                                      1.76791075799493, 1.76791075799493, 1, 0.157038055243888, 0.702258218866732, "<unicode> Lack of fit",
                                      11.2578492853167, 90.0627942825334, 8, "", "", "<unicode> Pure error", "",
                                      460.478006896861, 15, "", "", "Total"))
})

test_that("47.7 Response Optimizer Factorial Changing All Options - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-4.37814587750002, "", 0.891657355106339, 31.247556885468, "(Intercept)",
                                  -0.140111621959672, "", -6.52334568520829, -6.72962545875, 0.537140590257635,
                                  10.1676152659357, "Material1", -0.641580696612634, 162.111111111113,
                                  0.2816380375, 4.29316409625, 0.424553064221281, 0.336706460868775,
                                  "InjTemp", 0.836449757374164, 9.99999999999987, 0.0669973736666668,
                                  5.30679866375, 0.805010858794851, 0.263502536196682, "InjPress",
                                  0.25425703537312, 153.111111111115, 0.0294032285833329, 0.441048428750001,
                                  0.788670012907786, 0.106475931923969, "Material1<unicode>InjTemp",
                                  0.276149060656533, 153.111111111113, 0.00389986055, 0.29248954125,
                                  0.858752480786647, 0.0212951863847937, "Material1<unicode>InjPress",
                                  0.183133431167561, 10.0000000000001, 4.06480199999987e-05, 0.0228645112499974,
                                  0.988890269483179, 0.00283935818463916, "InjTemp<unicode>InjPress",
                                  0.0143159183719417, 162.111111111115))
})

test_that("47.8 Response Optimizer Factorial Changing All Options - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Formula1", "Material1"))
})

test_that("47.9 Response Optimizer Factorial Changing All Options - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Strength = -4.38 <unicode> 6.52 Material1 + 0.28 InjTemp + 0.07 InjPress + 0.03 Material1<unicode>InjTemp + 0 Material1<unicode>InjPress + 0 InjTemp<unicode>InjPress"
                                 ))
})

test_that("47.10 Response Optimizer Factorial Changing All Options - Model Summary table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.667625439705684, 0.369719352330778, 0.80057526382341, 3.19427795771906
                                 ))
})

test_that("47.11 Response Optimizer Factorial Changing All Options - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot47")
})

test_that("47.12 Response Optimizer Factorial Changing All Options - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.598, 75, 100, "Formula2", 32.41,
                                  0.87732801703988))
})

test_that("47.13 Response Optimizer Factorial Changing All Options - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Maximize", 1, 18, "Strength", 37, "", 1, "Target", 3, 0.4, "Density",
                                      0.5, 1.5, 0.8))
})

test_that("47.14 Response Optimizer Factorial Changing All Options - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.598, 75, 100, "Formula2", 32.41,
                                  0.87732801703988))
})

## Response Surface design, basic example, no squared terms ####
options("jaspRoundToPrecision" = function(x) signif(round(x, digits = 6), digits = 6))
options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- c("Syruploss")
options$fixedFactorsResponseSurface <- c("Nozzle")
options$continuousFactorsResponseSurface <- c("Speed", "Pressure")
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndInteractions"
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Syruploss"
  )
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("48.1 Response Optimizer Response Surface No Squares - ANOVA table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1362.15586419753, 12259.4027777778, 9, 0.370326171528586, 0.943148145471871,
                                      "Model", 700.006944444445, 2800.02777777778, 4, 0.190309272670681,
                                      0.94220591827776, "<unicode> Linear terms", 1406.25, 1406.25,
                                      1, 0.382313942478872, 0.539555179504656, "<unicode> <unicode> Speed",
                                      400, 400, 1, 0.108747076971768, 0.743139968831927, "<unicode> <unicode> Pressure",
                                      496.888888888891, 993.777777777781, 2, 0.135088035616041, 0.873999932388243,
                                      "<unicode> <unicode> Nozzle", 1891.87500000001, 9459.37500000003,
                                      5, 0.514339690614911, 0.763937635564742, "<unicode> Interaction terms",
                                      425.041666666657, 425.041666666657, 1, 0.115555097103019, 0.735523726381218,
                                      "<unicode> <unicode> Speed<unicode><unicode><unicode>Pressure",
                                      2006.08333333333, 4012.16666666666, 2, 0.545389246654451, 0.583483724168855,
                                      "<unicode> <unicode> Speed<unicode><unicode><unicode>Nozzle",
                                      2511.08333333333, 5022.16666666666, 2, 0.682682431331309, 0.510530747580814,
                                      "<unicode> <unicode> Pressure<unicode><unicode><unicode>Nozzle",
                                      3678.25978535353, 161843.430555556, 44, "", "", "Error", 8842.81944444444,
                                      150327.930555556, 17, 20.7334570795884, 3.01454506104249e-11,
                                      "<unicode> Lack of fit", 426.5, 11515.5, 27, "", "", "<unicode> Pure error",
                                      "", 174102.833333333, 53, "", "", "Total"))
})

test_that("48.2 Response Optimizer Response Surface No Squares - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 31.3055555555554, "", 0.89376424507658, 233.071765248208,
                                  "(Intercept)", 0.134317237105991, "", "B", -0.318749999999999,
                                  12.5, 0.869210643020835, 1.92452676159236, "Speed", -0.16562513255792,
                                  14.5000000000001, "C", -4.38333333333332, 6.66666666666667,
                                  0.771382909617207, 14.9927496623625, "Pressure", -0.292363537846373,
                                  55.0000000000007, "A1", -16.9444444444446, "", 0.861565905074579,
                                  96.6016630668738, "Nozzle1", -0.17540530780215, 91.3333333333336,
                                  "A2", 109.861111111111, "", 0.261585509858412, 96.6016630668739,
                                  "Nozzle2", 1.13725900386475, 91.3333333333336, "BC", 0.0420833333333333,
                                  8.41666666666666, 0.735523726381216, 0.123798555884037, "Speed<unicode>Pressure",
                                  0.339933959914306, 68.5000000000009, "BA1", -0.137499999999999,
                                  "", 0.848333934300153, 0.714751295649358, "Speed<unicode>Nozzle1",
                                  -0.192374607555036, 73.3333333333335, "BA2", -0.566666666666667,
                                  "", 0.432139014831718, 0.714751295649358, "Speed<unicode>Nozzle2",
                                  -0.792816564469247, 73.3333333333335, "CA1", 2.6, "", 0.368089968279074,
                                  2.85900518259743, "Pressure<unicode>Nozzle1", 0.909407235714725,
                                  19.3333333333334, "CA2", -3.11666666666667, "", 0.281593315476976,
                                  2.85900518259743, "Pressure<unicode>Nozzle2", -1.09012277614521,
                                  19.3333333333334))
})

test_that("48.3 Response Optimizer Response Surface No Squares - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1, "A1", 2, "A2"))
})

test_that("48.4 Response Optimizer Response Surface No Squares - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Syruploss = 31.31 <unicode> 0.32 A <unicode> 4.38 B <unicode> 16.94 C1 + 109.86 C2 + 0.04 AB <unicode> 0.14 AC1 <unicode> 0.57 AC2 + 2.6 BC1 <unicode> 3.12 BC2"
                                 ))
})

test_that("48.5 Response Optimizer Response Surface No Squares - Model Summary table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 0, 0.0704147229718324, 60.6486585618638))
})

test_that("48.6 Response Optimizer Response Surface No Squares - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot48")
})

test_that("48.7 Response Optimizer Response Surface No Squares - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(3, 10, 100, -19.653, 0.765607810781078))
})

test_that("48.8 Response Optimizer Response Surface No Squares - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Minimize", 1, "", "Syruploss", -67, 135, 1))
})

test_that("48.9 Response Optimizer Response Surface No Squares - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(3, 10, 100, -19.653, 0.765607810781078))
})

options("jaspRoundToPrecision" = NULL) # reset default

## Response Surface design, basic example, squared terms ####
options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- c("Syruploss")
options$fixedFactorsResponseSurface <- c("Nozzle")
options$continuousFactorsResponseSurface <- c("Speed", "Pressure")
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Syruploss"
  )
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("49.1 Response Optimizer Response Surface With Squares - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot49")
})

test_that("49.2 Response Optimizer Response Surface With Squares - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1, 10, 119.4, -67.12, 1))
})

test_that("49.3 Response Optimizer Response Surface With Squares - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Minimize", 1, "", "Syruploss", -67, 135, 1))
})

test_that("49.4 Response Optimizer Response Surface With Squares - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1, 10, 119.4, -67.12, 1))
})


## Response Surface design, multivariate example, no squared terms ####
options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- c("Syruploss", "Cost")
options$fixedFactorsResponseSurface <- c("Nozzle")
options$continuousFactorsResponseSurface <- c("Speed", "Pressure")
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndInteractions"
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Syruploss"
  ),
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Cost"
  )
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("50.1 Response Optimizer Response Surface Multivariate No Squares - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot50")
})

test_that("50.2 Response Optimizer Response Surface Multivariate No Squares - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(63.53, 1, 10, 100, -7.014, 0.74608569049605))
})

test_that("50.3 Response Optimizer Response Surface Multivariate No Squares - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Minimize", 1, "", "Syruploss", -67, 135, 1, "Minimize", 1, "",
                                      "Cost", 35, 172, 1))
})

test_that("50.4 Response Optimizer Response Surface Multivariate No Squares - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(63.53, 1, 10, 100, -7.014, 0.74608569049605))
})



## Response Surface design, multivariate example, with squared terms ####
options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- c("Syruploss", "Cost")
options$fixedFactorsResponseSurface <- c("Nozzle")
options$continuousFactorsResponseSurface <- c("Speed", "Pressure")
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Syruploss"
  ),
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Cost"
  )
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("51.1 Response Optimizer Response Surface Multivariate With Squares - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot51")
})

test_that("51.2 Response Optimizer Response Surface Multivariate With Squares - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(59.51, 1, 10, 117.04, -66.38, 0.904766993032571))
})

test_that("51.3 Response Optimizer Response Surface Multivariate With Squares - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Minimize", 1, "", "Syruploss", -67, 135, 1, "Minimize", 1, "",
                                      "Cost", 35, 172, 1))
})

test_that("51.4 Response Optimizer Response Surface Multivariate With Squares - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(59.51, 1, 10, 117.04, -66.38, 0.904766993032571))
})


## Response Surface design, manual input parameters ####
options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- c("Syruploss", "Cost")
options$fixedFactorsResponseSurface <- c("Nozzle")
options$continuousFactorsResponseSurface <- c("Speed", "Pressure")
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Syruploss"
  ),
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Cost"
  )
)
options$optimizationPlotCustomParameters <- TRUE
options$optimizationPlotCustomParameterValues <- list(
  list(value = 100, variable = c("Speed")),
  list(value = 15, variable = c("Pressure")),
  list(value = "2", variable = c("Nozzle"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("52.1 Response Optimizer Response Surface Manual Input Parameters - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot52")
})

test_that("52.2 Response Optimizer Response Surface Manual Input Parameters - Optimization Plot Summary (Manual Predictor Values) table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(120.57, 2, 15, 100, 65.89, 0.35836784018221))
})

test_that("52.3 Response Optimizer Response Surface Manual Input Parameters - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Minimize", 1, "", "Syruploss", -67, 135, 1, "Minimize", 1, "",
                                      "Cost", 35, 172, 1))
})

test_that("52.4 Response Optimizer Response Surface Manual Input Parameters - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(59.51, 1, 10, 117.04, -66.38, 0.904766993032571))
})

## Response Surface design, changing all options ####
options("jaspRoundToPrecision" = function(x) signif(round(x, digits = 6), digits = 6))
options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- c("Syruploss", "Cost")
options$fixedFactorsResponseSurface <- c("Nozzle")
options$continuousFactorsResponseSurface <- c("Speed", "Pressure")
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$responseOptimizerManualBounds <- TRUE
options$responseOptimizerManualTarget <- TRUE
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = -67,
    responseOptimizerUpperBound = 50,
    responseOptimizerWeight = 1.0,
    variable = "Syruploss"
  ),
  list(
    responseOptimizerGoal = "target",
    responseOptimizerImportance = 3,
    responseOptimizerLowerBound = 50,
    responseOptimizerTarget = 100,
    responseOptimizerUpperBound = 150,
    responseOptimizerWeight = 2,
    variable = "Cost"
  )
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample3.csv", options)

if (jaspTools:::getOS() == "windows") { # randomly fails on linux and mac
  test_that("53.1 Response Optimizer Response Surface Change All Options - Summary Plot matches", {
    plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "summary-plot53")
  })
}

test_that("53.2 Response Optimizer Response Surface Change All Options - Optimization Plot Summary table results match", {
  # the location of the optimum is only determined to about 3 digits (Speed 126.884 to 126.895), the desirability to 6
  row <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]][[1]]
  expect_equal(row[["Cost fit"]], 100, tolerance = 1e-3)
  expect_identical(as.character(row[["Nozzle"]]), "2")
  expect_equal(row[["Pressure"]], 19.219, tolerance = 1e-3)
  expect_equal(row[["Speed"]], 126.89, tolerance = 1e-3)
  expect_equal(row[["Syruploss fit"]], -38.968, tolerance = 1e-3)
  expect_equal(row[["desi"]], 0.933817, tolerance = 1e-5)
})

test_that("53.3 Response Optimizer Response Surface Change All Options - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Minimize", 1, "", "Syruploss", -67, 50, 1, "Target", 3, 50, "Cost",
                                      100, 150, 2))
})

test_that("53.4 Response Optimizer Response Surface Change All Options - Response Optimizer Solution table results match", {
  row <- results[["results"]][["tableRoSolution"]][["data"]][[1]]
  expect_equal(row[["Cost_fit"]], 100, tolerance = 1e-3)
  expect_identical(as.character(row[["Nozzle"]]), "2")
  expect_equal(row[["Pressure"]], 19.219, tolerance = 1e-3)
  expect_equal(row[["Speed"]], 126.89, tolerance = 1e-3)
  expect_equal(row[["Syruploss_fit"]], -38.968, tolerance = 1e-3)
  expect_equal(row[["desi"]], 0.933817, tolerance = 1e-5)
})

test_that("Stepwise marginality works without explicit data and preserves keep", {
  set.seed(1)
  model <- local({
    A <- runif(40, -1, 1)
    B <- runif(40, -1, 1)
    y <- 2 * A^2 + 0.5 * B + rnorm(40, sd = 0.3)

    stats::lm(y ~ I(A^2) + B)
  })
  model$keep <- list(aic = 1)

  out   <- jaspQualityControl:::.enforceSquaredTermMarginality(model)
  terms <- attr(stats::terms(out[["model"]]), "term.labels")

  expect_equal(out[["forcedMainEffects"]], "A")
  expect_true("A" %in% terms)
  expect_identical(out[["model"]][["keep"]], model[["keep"]])
})

test_that("Stepwise marginality leaves compliant models untouched", {
  set.seed(1)
  d <- data.frame(A = runif(40, -1, 1))
  d$y <- d$A + 2 * d$A^2 + rnorm(40, sd = 0.3)

  model <- stats::lm(y ~ A + I(A^2), data = d)
  out   <- jaspQualityControl:::.enforceSquaredTermMarginality(model)

  expect_length(out[["forcedMainEffects"]], 0)
  expect_identical(stats::coef(out[["model"]]), stats::coef(model))
})

## ANOVA group rows and Model row against independent references ####

# car::Anova table in the format used by doeAnalysis before the header rows are added
.doeTestCarAnova <- function(fit, type) {
  tab <- car::Anova(fit, type = type)
  if (type == 3)
    tab <- tab[-1, ]
  tab[["Mean Sq"]] <- tab[["Sum Sq"]] / tab[["Df"]]
  tab[c("Df", "Sum Sq", "Mean Sq", "F value", "Pr(>F)")]
}

.doeTestRow <- function(anovaTable, label) {
  anovaTable[trimws(gsub(" ", " ", rownames(anovaTable))) == label, ]
}

# unbalanced 2^3 factorial (runs dropped) with a covariate
.doeTestUnbalancedFit <- local({
  set.seed(1)
  d <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1), rep = 1:3)
  d <- d[-c(2, 7, 13, 20), ]
  d$X <- rnorm(nrow(d))
  d$y <- 5 + d$A + 0.5 * d$B - 0.3 * d$C + 0.8 * d$A * d$B + 0.4 * d$X + rnorm(nrow(d))
  stats::lm(y ~ A + B + C + A:B + A:C + X, data = d)
})

test_that("ANOVA group SS for single terms match car::Anova type II and III", {
  fit <- .doeTestUnbalancedFit
  for (type in 2:3) {
    tab <- .doeTestCarAnova(fit, type)
    for (i in seq_len(nrow(tab) - 1)) {
      group <- jaspQualityControl:::.doeAnovaGroupSumOfSquares(tab, i, fit, paste0("type", type))
      expect_equal(group[["ss"]], tab[["Sum Sq"]][i], tolerance = 1e-10, info = paste(type, rownames(tab)[i]))
      expect_equal(group[["df"]], tab[["Df"]][i], info = paste(type, rownames(tab)[i]))
    }
  }
})

test_that("ANOVA linear and interaction group rows match joint tests for type II and III", {
  fit  <- .doeTestUnbalancedFit
  d    <- stats::model.frame(fit)
  rows <- list(linear = c("A", "B", "C"), interaction = c("A:B", "A:C"))

  # type III: joint Wald test of all coefficients in the group
  tab3 <- .doeTestCarAnova(fit, 3)
  for (group in rows) {
    reference <- car::linearHypothesis(fit, paste(group, "= 0"))
    out       <- jaspQualityControl:::.doeAnovaGroupSumOfSquares(tab3, match(group, rownames(tab3)), fit, "type3")
    expect_equal(out[["ss"]], reference[["Sum of Sq"]][2], tolerance = 1e-10)
    expect_equal(out[["df"]], length(group))
  }

  # type II: linear terms are adjusted for X only (interactions contain them); interactions for all other terms
  tab2      <- .doeTestCarAnova(fit, 2)
  linearRef <- stats::anova(stats::lm(y ~ X, data = d), stats::lm(y ~ A + B + C + X, data = d))
  interRef  <- stats::anova(stats::lm(y ~ A + B + C + X, data = d), fit)
  linear    <- jaspQualityControl:::.doeAnovaGroupSumOfSquares(tab2, match(rows$linear, rownames(tab2)), fit, "type2")
  inter     <- jaspQualityControl:::.doeAnovaGroupSumOfSquares(tab2, match(rows$interaction, rownames(tab2)), fit, "type2")
  expect_equal(linear[["ss"]], linearRef[["Sum of Sq"]][2], tolerance = 1e-10)
  expect_equal(inter[["ss"]], interRef[["Sum of Sq"]][2], tolerance = 1e-10)
  expect_equal(c(linear[["df"]], inter[["df"]]), c(3, 2))
})

test_that("ANOVA Model and Total rows match the overall regression test for all SS types", {
  fit   <- .doeTestUnbalancedFit
  fstat <- summary(fit)$fstatistic
  y     <- stats::model.response(stats::model.frame(fit))
  for (type in 1:3) {
    tab <- if (type == 1) {
      a <- stats::anova(fit)
      a[["Mean Sq"]] <- a[["Sum Sq"]] / a[["Df"]]
      a[c("Df", "Sum Sq", "Mean Sq", "F value", "Pr(>F)")]
    } else {
      .doeTestCarAnova(fit, type)
    }
    out   <- jaspQualityControl:::.addModelHeaderTerms(tab, fit, paste0("type", type), "X")
    model <- .doeTestRow(out, "Model")
    total <- .doeTestRow(out, "Total")
    expect_equal(model[["Df"]], unname(fstat["numdf"]))
    expect_equal(model[["F value"]], unname(fstat["value"]), tolerance = 1e-10)
    expect_equal(total[["Sum Sq"]], sum((y - mean(y))^2), tolerance = 1e-10)
    expect_equal(total[["Df"]], length(y) - 1)
  }
})

test_that("ANOVA Model and group df follow the fit rank when coding aliases terms", {
  # coded squares of A and B coincide, so one squared term is aliased although the uncoded terms are not
  set.seed(1)
  d    <- data.frame(A = rep(0:4, 3), B = rep(c(8, 11, 10, 11, 12), 3), C = rnorm(15))
  d$y  <- 3 + d$C + d$A^2 + rnorm(15)
  d$Ac <- (d$A - 2) / 2
  d$Bc <- (d$B - 10) / 2
  fit  <- stats::lm(y ~ C + I(Ac^2) + I(Bc^2), data = d)

  # type II only: car::Anova refuses type III for aliased fits
  out     <- jaspQualityControl:::.addModelHeaderTerms(.doeTestCarAnova(fit, 2), fit, "type2", "")
  model   <- .doeTestRow(out, "Model")
  squared <- .doeTestRow(out, "Squared terms")
  expect_equal(model[["Df"]], fit$rank - 1)
  expect_equal(model[["F value"]], unname(summary(fit)$fstatistic["value"]), tolerance = 1e-10)
  expect_equal(squared[["Df"]], 1)
  expect_equal(squared[["Sum Sq"]], stats::anova(stats::lm(y ~ C, data = d), fit)[["Sum of Sq"]][2], tolerance = 1e-10)
  expect_equal(.doeTestRow(out, "Total")[["Df"]], nrow(d) - 1)
})

options("jaspRoundToPrecision" = NULL) # reset default

## Response optimizer bounds and targets ####

.doeTestOptimizerRow <- function(goal, lowerBound = 0, target = 0.5, upperBound = 1) {
  data.frame(
    variable                    = "y",
    responseOptimizerGoal       = goal,
    responseOptimizerTarget     = target,
    responseOptimizerLowerBound = lowerBound,
    responseOptimizerUpperBound = upperBound,
    responseOptimizerWeight     = 1,
    responseOptimizerImportance = 1
  )
}

.doeTestResolve <- function(dataset, roOptionsDf, manualBounds, manualTarget) {
  jaspQualityControl:::.doeResolveOptimizerSettings(roOptionsDf, dataset, manualBounds, manualTarget)
}

.doeTestDesirability <- function(values, roOptionsDf) {
  vapply(values, function(v) jaspQualityControl:::.calculateDesirability(c(y = v), roOptionsDf), numeric(1))
}

test_that("Optimizer target defaults to observed max/min, also with manual bounds", {
  # nothing manual: linear between observed min and max
  ro <- .doeTestResolve(data.frame(y = c(0, 10)), .doeTestOptimizerRow("maximize"), FALSE, FALSE)
  expect_equal(.doeTestDesirability(c(3, 5, 9), ro), c(0.3, 0.5, 0.9))

  # maximize, manual lower bound: the disabled Upper field (default 1) must not become the target
  ro <- .doeTestResolve(data.frame(y = c(0, 10)), .doeTestOptimizerRow("maximize", lowerBound = 2), TRUE, FALSE)
  expect_equal(.doeTestDesirability(c(1, 3, 5, 9, 10), ro), c(0, 0.125, 0.375, 0.875, 1))

  # minimize, manual upper bound: the disabled Lower field (default 0) must not become the target
  ro <- .doeTestResolve(data.frame(y = c(3, 13)), .doeTestOptimizerRow("minimize", upperBound = 12), TRUE, FALSE)
  expect_equal(.doeTestDesirability(c(3, 5, 8, 12), ro), c(1, 7 / 9, 4 / 9, 0))
})

test_that("Optimizer desirability is defined when a bound equals the target", {
  y <- data.frame(y = c(0, 10))
  # maximize, lower bound = observed max (= default target): step at 10, no 0/0
  ro <- .doeTestResolve(y, .doeTestOptimizerRow("maximize", lowerBound = 10), TRUE, FALSE)
  expect_equal(.doeTestDesirability(c(9, 10, 11), ro), c(0, 1, 1))
  # minimize, upper bound = target
  ro <- .doeTestResolve(y, .doeTestOptimizerRow("minimize", target = 4, upperBound = 4), TRUE, TRUE)
  expect_equal(.doeTestDesirability(c(3, 4, 5), ro), c(1, 1, 0))
  # target goal, one-sided: target = lower bound
  ro <- .doeTestResolve(y, .doeTestOptimizerRow("target", lowerBound = 0, target = 0, upperBound = 5), TRUE, FALSE)
  expect_equal(.doeTestDesirability(c(0, 2, 5, 6), ro), c(1, 0.6, 0, 0))
  # constant response, nothing manual
  ro <- .doeTestResolve(data.frame(y = c(4, 4)), .doeTestOptimizerRow("maximize"), FALSE, FALSE)
  expect_equal(.doeTestDesirability(c(3, 4, 5), ro), c(0, 1, 1))
})

test_that("Optimizer settings without a defined desirability give errors, a target outside the data range a footnote", {
  y <- data.frame(y = c(0, 10))
  errors <- function(ro, manualBounds) jaspQualityControl:::.doeOptimizerSettingsErrors(ro, manualBounds)
  notes  <- function(ro, manualBounds) jaspQualityControl:::.doeOptimizerTargetOutsideRangeNotes(ro, manualBounds)

  # maximize, manual lower bound above the observed max (default target)
  expect_length(errors(.doeTestResolve(y, .doeTestOptimizerRow("maximize", lowerBound = 12), TRUE, FALSE), TRUE), 1)
  # minimize, manual target above the observed max (bounds from data)
  expect_length(errors(.doeTestResolve(y, .doeTestOptimizerRow("minimize", target = 11), FALSE, TRUE), FALSE), 1)
  # target goal: lower above upper, and target outside manual bounds
  expect_length(errors(.doeTestResolve(y, .doeTestOptimizerRow("target", lowerBound = 6, target = 7, upperBound = 5), TRUE, FALSE), TRUE), 1)
  expect_length(errors(.doeTestResolve(y, .doeTestOptimizerRow("target", lowerBound = 0, target = 7, upperBound = 5), TRUE, FALSE), TRUE), 1)
  # equality is allowed
  expect_length(errors(.doeTestResolve(y, .doeTestOptimizerRow("maximize", lowerBound = 10), TRUE, FALSE), TRUE), 0)
  expect_length(errors(.doeTestResolve(y, .doeTestOptimizerRow("minimize", upperBound = 0), TRUE, FALSE), TRUE), 0)
  expect_length(errors(.doeTestResolve(y, .doeTestOptimizerRow("target", lowerBound = 5, target = 5, upperBound = 5), TRUE, FALSE), TRUE), 0)
  # close values stay distinguishable in the message
  expect_match(errors(.doeTestResolve(y, .doeTestOptimizerRow("maximize", lowerBound = 10.004), TRUE, FALSE), TRUE), "(10.004)", fixed = TRUE)

  # target goal outside bounds from the data: no error, a footnote, and the optimizer moves towards the target
  ro <- .doeTestResolve(y, .doeTestOptimizerRow("target", target = 15), FALSE, FALSE)
  expect_length(errors(ro, FALSE), 0)
  expect_length(notes(ro, FALSE), 1)
  expect_equal(.doeTestDesirability(c(5, 10, 11), ro), c(1 / 3, 2 / 3, 0))
  expect_length(notes(.doeTestResolve(y, .doeTestOptimizerRow("target", target = 5), FALSE, FALSE), FALSE), 0)
})

test_that("Response optimizer shows an error for a lower bound above the target", {
  options <- analysisOptions("doeAnalysis")
  options$dependentFactorial <- c("Strength")
  options$fixedFactorsFactorial <- c("Material")
  options$continuousFactorsFactorial <- c("InjPress", "InjTemp")
  options$codeFactors <- FALSE
  options$codeFactorsMethod <- "automatic"
  options$highestOrder <- FALSE
  options$modelTerms <- list(
    list(components = "Material"),
    list(components = "InjTemp"),
    list(components = "InjPress")
  )
  options$responsesResponseOptimizer <- list(
    list(
      responseOptimizerGoal       = "maximize",
      responseOptimizerImportance = 1.0,
      responseOptimizerLowerBound = 100,
      responseOptimizerTarget     = 0.5,
      responseOptimizerUpperBound = 1.0,
      responseOptimizerWeight     = 1.0,
      variable                    = "Strength"
    )
  )
  options$responseOptimizerManualBounds <- TRUE
  options$responseOptimizerManualTarget <- FALSE
  options$optimizationSolutionTable <- TRUE
  options$optimizationPlot <- TRUE
  set.seed(123)
  results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample1.csv", options)

  expect_identical(results[["status"]], "complete")
  settings <- results[["results"]][["tableRoSettings"]]
  expect_identical(settings[["status"]], "error")
  expect_match(settings[["error"]][["errorMessage"]], "lower bound")
  expect_null(results[["results"]][["tableRoSolution"]])
  expect_null(results[["results"]][["plotRo"]])
})

.doeTestOptimizerSolution <- function(lowerBound, target) {
  options <- analysisOptions("doeAnalysis")
  options$dependentFactorial <- c("Strength")
  options$fixedFactorsFactorial <- c("Material")
  options$continuousFactorsFactorial <- c("InjPress", "InjTemp")
  options$codeFactors <- FALSE
  options$codeFactorsMethod <- "automatic"
  options$highestOrder <- FALSE
  options$modelTerms <- list(
    list(components = "Material"),
    list(components = "InjTemp"),
    list(components = "InjPress")
  )
  options$responsesResponseOptimizer <- list(
    list(
      responseOptimizerGoal       = "maximize",
      responseOptimizerImportance = 1.0,
      responseOptimizerLowerBound = lowerBound,
      responseOptimizerTarget     = target,
      responseOptimizerUpperBound = 1.0,
      responseOptimizerWeight     = 1.0,
      variable                    = "Strength"
    )
  )
  options$responseOptimizerManualBounds <- TRUE
  options$responseOptimizerManualTarget <- TRUE
  options$optimizationSolutionTable <- TRUE
  options$optimizationPlot <- FALSE
  set.seed(123)
  results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample1.csv", options)
  results[["results"]][["tableRoSolution"]]
}

test_that("Response optimizer leaves a flat desirability region around the first run", {
  # the first run predicts 21.5, far below the lower bound; a single start there stalled at desirability 0
  table <- .doeTestOptimizerSolution(lowerBound = 36.8, target = 37.8)
  jaspTools::expect_equal_tables(table[["data"]], list(150, 100, "Formula2", 37.798, 0.998364696249993))
  notes <- vapply(table[["footnotes"]], function(note) note[["text"]], character(1))
  expect_false(any(grepl("No acceptable setting was found|optimization runs failed", notes)))
})

test_that("Response optimizer flags a solution with desirability 0", {
  table <- .doeTestOptimizerSolution(lowerBound = 50, target = 60)
  jaspTools::expect_equal_tables(table[["data"]], list(75, 85, "Formula1", 21.469, 0))
  notes <- vapply(table[["footnotes"]], function(note) note[["text"]], character(1))
  expect_true(any(grepl("No acceptable setting was found", notes, fixed = TRUE)))
})

.doeTestOptimizerOneDesign <- function(continuous, discrete, goal, target = 0.5, custom = NULL) {
  options <- analysisOptions("doeAnalysis")
  options$dependentFactorial <- "Strength"
  if (length(continuous)) options$continuousFactorsFactorial <- continuous
  if (length(discrete)) options$fixedFactorsFactorial <- discrete
  options$codeFactors <- FALSE
  options$codeFactorsMethod <- "automatic"
  options$highestOrder <- FALSE
  options$modelTerms <- lapply(c(continuous, discrete), function(v) list(components = v))
  options$responsesResponseOptimizer <- list(
    list(
      responseOptimizerGoal       = goal,
      responseOptimizerImportance = 1.0,
      responseOptimizerLowerBound = 0.0,
      responseOptimizerTarget     = target,
      responseOptimizerUpperBound = 1.0,
      responseOptimizerWeight     = 1.0,
      variable                    = "Strength"
    )
  )
  options$optimizationSolutionTable <- TRUE
  options$optimizationPlot <- TRUE
  options$optimizationIntervals <- TRUE
  if (!is.null(custom)) {
    options$optimizationPlotCustomParameters <- TRUE
    options$optimizationPlotCustomParameterValues <- custom
  }
  set.seed(123)
  runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample1.csv", options)
}

test_that("Response optimizer works with a single continuous predictor", {
  results <- .doeTestOptimizerOneDesign("InjPress", character(0), "maximize")
  expect_identical(results[["status"]], "complete")
  jaspTools::expect_equal_tables(results[["results"]][["tableRoSolution"]][["data"]], list(150, 32.287, 0.689125870790799))
  jaspTools::expect_equal_tables(results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]], list(150, 32.287, 0.689125870790799))
  expect_length(results[["results"]][["tableRoPrediction"]][["data"]], 1)

  results <- .doeTestOptimizerOneDesign("InjPress", character(0), "maximize", custom = list(list(value = 100, variable = "InjPress")))
  expect_identical(results[["status"]], "complete")
  jaspTools::expect_equal_tables(results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]], list(100, 28.749, 0.50256108967879))
})

test_that("Response optimizer works with a single discrete predictor", {
  results <- .doeTestOptimizerOneDesign(character(0), "Material", "minimize")
  expect_identical(results[["status"]], "complete")
  jaspTools::expect_equal_tables(results[["results"]][["tableRoSolution"]][["data"]], list("Formula1", 26.269, 0.628236767317847))
  expect_length(results[["results"]][["tableRoPrediction"]][["data"]], 1)
})

test_that("Response optimizer settings footnote does not call an entered target estimated", {
  results <- .doeTestOptimizerOneDesign(c("InjPress", "InjTemp"), "Material", "target", target = 30)
  footnotes <- vapply(results[["results"]][["tableRoSettings"]][["footnotes"]], function(f) f[["text"]], character(1))
  expect_identical(footnotes, "The lower and upper bounds are estimated from data.")
})

test_that("Response optimizer error names data-derived values only when some are", {
  options <- analysisOptions("doeAnalysis")
  options$dependentFactorial <- "Strength"
  options$fixedFactorsFactorial <- "Material"
  options$continuousFactorsFactorial <- c("InjPress", "InjTemp")
  options$codeFactors <- FALSE
  options$codeFactorsMethod <- "automatic"
  options$highestOrder <- FALSE
  options$modelTerms <- list(list(components = "Material"), list(components = "InjTemp"), list(components = "InjPress"))
  options$responseOptimizerManualBounds <- TRUE
  options$responseOptimizerManualTarget <- FALSE
  options$responsesResponseOptimizer <- list(
    list(
      responseOptimizerGoal       = "target",
      responseOptimizerImportance = 1.0,
      responseOptimizerLowerBound = 0.0,
      responseOptimizerTarget     = 7,
      responseOptimizerUpperBound = 5,
      responseOptimizerWeight     = 1.0,
      variable                    = "Strength"
    )
  )
  # goal target with manual bounds: every value is entered
  set.seed(123)
  results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample1.csv", options)
  expect_identical(results[["results"]][["tableRoSettings"]][["error"]][["errorMessage"]],
                   "Strength: the target (7) is outside the bounds (0 to 5).")

  # maximize: the target comes from the data
  options$responsesResponseOptimizer[[1]]$responseOptimizerGoal       <- "maximize"
  options$responsesResponseOptimizer[[1]]$responseOptimizerLowerBound <- 100
  set.seed(123)
  results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample1.csv", options)
  expect_match(results[["results"]][["tableRoSettings"]][["error"]][["errorMessage"]], "not set manually are the observed", fixed = TRUE)
})

test_that("Response optimizer optimum on the design boundary is not flagged as extrapolation", {
  # L-BFGS-B returned A = 1 + 2e-16 here, which the plot summary reported as outside the design space
  options <- analysisOptions("doeAnalysis")
  options$dependentFactorial <- "Result"
  options$continuousFactorsFactorial <- "A"
  options$covariates <- "Covariate"
  options$codeFactors <- FALSE
  options$codeFactorsMethod <- "automatic"
  options$highestOrder <- FALSE
  options$modelTerms <- list(list(components = "A"))
  options$responsesResponseOptimizer <- list(
    list(
      responseOptimizerGoal       = "maximize",
      responseOptimizerImportance = 1.0,
      responseOptimizerLowerBound = 0.0,
      responseOptimizerTarget     = 0.5,
      responseOptimizerUpperBound = 1.0,
      responseOptimizerWeight     = 1.0,
      variable                    = "Result"
    )
  )
  options$optimizationSolutionTable <- TRUE
  options$optimizationPlot <- TRUE
  set.seed(123)
  results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/2level5facFullCovariate.csv", options)
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]]
  jaspTools::expect_equal_tables(table[["data"]], list(1, 104.04, 0.598558434916087))
  expect_length(table[["footnotes"]], 0)
})

### Factorial plots ####

#### Data example 1 (factorial plots, two outcomes) ####
options <- analysisOptions("doeAnalysis")
options$designType <- "factorialDesign"
options$dependentFactorial <- c("Density", "Strength")
options$fixedFactorsFactorial <- c("Material")
options$continuousFactorsFactorial <- c("InjPress", "InjTemp")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Material"),
  list(components = "InjTemp"),
  list(components = "InjPress"),
  list(components = c("Material", "InjTemp")),
  list(components = c("Material", "InjPress")),
  list(components = c("InjPress", "InjTemp"))
)
options$mainEffectsPlot <- TRUE
options$mainEffectsPlotCi <- TRUE
options$interactionPlot <- TRUE
options$interactionPlotCi <- TRUE
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample1.csv", options)

test_that("54.1 Data example 1 (factorial plots, two outcomes) - Density ANOVA table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.282635417212939, 1.69581250327764, 6, 29.2340255777469, 2.06537456883309e-05,
                                      "Model", 0.549142488647137, 1.64742746594141, 3, 56.7998367552183,
                                      3.59393889660403e-06, "<unicode> Linear terms", 0.669433085778748,
                                      0.669433085778748, 1, 69.2419377062769, 1.61404212637588e-05,
                                      "<unicode> <unicode> Material", 0.0216428384881839, 0.0216428384881839,
                                      1, 2.23859875799617, 0.168820796228592, "<unicode> <unicode> InjTemp",
                                      0.956351541674477, 0.956351541674477, 1, 98.9189738013817, 3.74374736566881e-06,
                                      "<unicode> <unicode> InjPress", 0.0161283457787417, 0.0483850373362251,
                                      3, 1.66821440027543, 0.242389251650904, "<unicode> Interaction terms",
                                      0.0438625219544171, 0.0438625219544171, 1, 4.53686272359078,
                                      0.0620223667487927, "<unicode> <unicode> Material<unicode><unicode><unicode>InjTemp",
                                      0.0018167435738568, 0.0018167435738568, 1, 0.187912500952855,
                                      0.674864178734996, "<unicode> <unicode> Material<unicode><unicode><unicode>InjPress",
                                      0.0027057718079512, 0.0027057718079512, 1, 0.279867976282664,
                                      0.609585425025631, "<unicode> <unicode> InjTemp<unicode><unicode><unicode>InjPress",
                                      0.0096680293468746, 0.0870122641218714, 9, "", "", "Error",
                                      0.0011443711925881, 0.0011443711925881, 1, 0.106616911495015,
                                      0.752407691342653, "<unicode> Lack of fit", 0.0107334866161604,
                                      0.0858678929292833, 8, "", "", "<unicode> Pure error", "", 1.78282476739951,
                                      15, "", "", "Total"))
})

test_that("54.2 Data example 1 (factorial plots, two outcomes) - Density Coded Coefficients table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 1.03348149084375, "", 1.21507749788964e-11, 0.0245815344146712,
                                      "(Intercept)", 42.0430016047709, "", "A", -0.20454722648125,
                                      -0.4090944529625, 1.61404212637588e-05, 0.0245815344146712,
                                      "Material", -8.32117405816492, 1, "C", -0.03677876296875, -0.0735575259375,
                                      0.168820796228592, 0.0245815344146712, "InjTemp", -1.49619475938,
                                      1, "B", 0.24448306966875, 0.4889661393375, 3.74374736566881e-06,
                                      0.0245815344146712, "InjPress", 9.94580181792206, 1, "AC", 0.05235845320625,
                                      0.1047169064125, 0.0620223667487927, 0.0245815344146712, "Material<unicode>InjTemp",
                                      2.12999124965122, 1, "AB", -0.01065581875625, -0.0213116375125001,
                                      0.674864178734996, 0.0245815344146712, "Material<unicode>InjPress",
                                      -0.433488755278444, 1, "CB", 0.01300425845625, 0.0260085169125,
                                      0.609585425025631, 0.0245815344146712, "InjTemp<unicode>InjPress",
                                      0.52902549681718, 1))
})

test_that("54.3 Data example 1 (factorial plots, two outcomes) - Density Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Density = 1.03 <unicode> 0.2 A <unicode> 0.037 C + 0.24 B + 0.052 AC <unicode> 0.011 AB + 0.013 CB"
                                 ))
})

test_that("54.4 Data example 1 (factorial plots, two outcomes) - Density Model Summary table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.91865692980323, 0.845749437256495, 0.951194157881938, 0.0983261376586846
                                 ))
})

test_that("54.11 Data example 1 (factorial plots, two outcomes) - Strength ANOVA table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(61.4412169760555, 368.647301856333, 6, 6.02163462145317, 0.00885308674084683,
                                      "Model", 122.50830510662, 367.52491531986, 3, 12.0066022086292,
                                      0.00168927803159425, "<unicode> Linear terms", 181.151435260225,
                                      181.151435260225, 1, 17.7540063165417, 0.00226090333532432,
                                      "<unicode> <unicode> Material", 73.7250318293204, 73.7250318293204,
                                      1, 7.22552752013659, 0.024876494295309, "<unicode> <unicode> InjTemp",
                                      112.648448230315, 112.648448230315, 1, 11.0402727892092, 0.00890208646409138,
                                      "<unicode> <unicode> InjPress", 0.374128845490906, 1.12238653647272,
                                      3, 0.0366670342771745, 0.98996111449631, "<unicode> Interaction terms",
                                      0.778094866011372, 0.778094866011372, 1, 0.0762583037014878,
                                      0.788670012907783, "<unicode> <unicode> Material<unicode><unicode><unicode>InjTemp",
                                      0.342200526962543, 0.342200526962543, 1, 0.033537853611204,
                                      0.858752480786647, "<unicode> <unicode> Material<unicode><unicode><unicode>InjPress",
                                      0.00209114349880224, 0.00209114349880224, 1, 0.00020494551883179,
                                      0.988890269483188, "<unicode> <unicode> InjTemp<unicode><unicode><unicode>InjPress",
                                      10.2034116711698, 91.8307050405283, 9, "", "", "Error", 1.76791075799488,
                                      1.76791075799488, 1, 0.157038055243884, 0.702258218866735, "<unicode> Lack of fit",
                                      11.2578492853167, 90.0627942825334, 8, "", "", "<unicode> Pure error",
                                      "", 460.478006896861, 15, "", "", "Total"))
})

test_that("54.12 Data example 1 (factorial plots, two outcomes) - Strength Coded Coefficients table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 29.633570586875, "", 3.71582056009637e-11, 0.798569489429763,
                                      "(Intercept)", 37.1083180350849, "", "A", 3.364812729375, 6.72962545875,
                                      0.00226090333532432, 0.798569489429763, "Material", 4.21355032206116,
                                      1, "C", 2.146582048125, 4.29316409625, 0.024876494295309, 0.798569489429763,
                                      "InjTemp", 2.68803413671341, 1, "B", 2.653399331875, 5.30679866375,
                                      0.00890208646409137, 0.798569489429763, "InjPress", 3.32269059486573,
                                      1, "AC", -0.220524214375001, -0.441048428750001, 0.788670012907782,
                                      0.798569489429764, "Material<unicode>InjTemp", -0.276149060656538,
                                      1, "AB", -0.146244770625, -0.29248954125, 0.858752480786647,
                                      0.798569489429763, "Material<unicode>InjPress", -0.183133431167561,
                                      1, "CB", 0.0114322556249987, 0.0228645112499974, 0.98889026948318,
                                      0.798569489429763, "InjTemp<unicode>InjPress", 0.0143159183719405,
                                      1))
})

test_that("54.13 Data example 1 (factorial plots, two outcomes) - Strength Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Strength = 29.63 + 3.36 A + 2.15 C + 2.65 B <unicode> 0.22 AC <unicode> 0.15 AB + 0.011 CB"
                                 ))
})

test_that("54.14 Data example 1 (factorial plots, two outcomes) - Strength Model Summary table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.667625439705684, 0.369719352330779, 0.80057526382341, 3.19427795771905
                                 ))
})

test_that("54.5 Data example 1 (factorial plots, two outcomes) - Density Interaction: InjPress x InjTemp plot matches", {
  plotName <- results[["results"]][["Density"]][["collection"]][["Density_factorialPlots"]][["collection"]][["Density_factorialPlots_interactionEffect"]][["collection"]][["Density_factorialPlots_interactionEffect_interaction_InjPress_x_InjTemp"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-injpress-x-injtemp-54-05")
})

test_that("54.6 Data example 1 (factorial plots, two outcomes) - Density Interaction: Material x InjPress plot matches", {
  plotName <- results[["results"]][["Density"]][["collection"]][["Density_factorialPlots"]][["collection"]][["Density_factorialPlots_interactionEffect"]][["collection"]][["Density_factorialPlots_interactionEffect_interaction_InjPress_x_Material"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-material-x-injpress-54-06")
})

test_that("54.7 Data example 1 (factorial plots, two outcomes) - Density Interaction: Material x InjTemp plot matches", {
  plotName <- results[["results"]][["Density"]][["collection"]][["Density_factorialPlots"]][["collection"]][["Density_factorialPlots_interactionEffect"]][["collection"]][["Density_factorialPlots_interactionEffect_interaction_InjTemp_x_Material"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-material-x-injtemp-54-07")
})

test_that("54.8 Data example 1 (factorial plots, two outcomes) - Density Main Effect: InjPress plot matches", {
  plotName <- results[["results"]][["Density"]][["collection"]][["Density_factorialPlots"]][["collection"]][["Density_factorialPlots_mainEffect"]][["collection"]][["Density_factorialPlots_mainEffect_mainEffect_InjPress"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-injpress-54-08")
})

test_that("54.9 Data example 1 (factorial plots, two outcomes) - Density Main Effect: InjTemp plot matches", {
  plotName <- results[["results"]][["Density"]][["collection"]][["Density_factorialPlots"]][["collection"]][["Density_factorialPlots_mainEffect"]][["collection"]][["Density_factorialPlots_mainEffect_mainEffect_InjTemp"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-injtemp-54-09")
})

test_that("54.10 Data example 1 (factorial plots, two outcomes) - Density Main Effect: Material plot matches", {
  plotName <- results[["results"]][["Density"]][["collection"]][["Density_factorialPlots"]][["collection"]][["Density_factorialPlots_mainEffect"]][["collection"]][["Density_factorialPlots_mainEffect_mainEffect_Material"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-material-54-10")
})

test_that("54.15 Data example 1 (factorial plots, two outcomes) - Strength Interaction: InjPress x InjTemp plot matches", {
  plotName <- results[["results"]][["Strength"]][["collection"]][["Strength_factorialPlots"]][["collection"]][["Strength_factorialPlots_interactionEffect"]][["collection"]][["Strength_factorialPlots_interactionEffect_interaction_InjPress_x_InjTemp"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-injpress-x-injtemp-54-15")
})

test_that("54.16 Data example 1 (factorial plots, two outcomes) - Strength Interaction: Material x InjPress plot matches", {
  plotName <- results[["results"]][["Strength"]][["collection"]][["Strength_factorialPlots"]][["collection"]][["Strength_factorialPlots_interactionEffect"]][["collection"]][["Strength_factorialPlots_interactionEffect_interaction_InjPress_x_Material"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-material-x-injpress-54-16")
})

test_that("54.17 Data example 1 (factorial plots, two outcomes) - Strength Interaction: Material x InjTemp plot matches", {
  plotName <- results[["results"]][["Strength"]][["collection"]][["Strength_factorialPlots"]][["collection"]][["Strength_factorialPlots_interactionEffect"]][["collection"]][["Strength_factorialPlots_interactionEffect_interaction_InjTemp_x_Material"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-material-x-injtemp-54-17")
})

test_that("54.18 Data example 1 (factorial plots, two outcomes) - Strength Main Effect: InjPress plot matches", {
  plotName <- results[["results"]][["Strength"]][["collection"]][["Strength_factorialPlots"]][["collection"]][["Strength_factorialPlots_mainEffect"]][["collection"]][["Strength_factorialPlots_mainEffect_mainEffect_InjPress"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-injpress-54-18")
})

test_that("54.19 Data example 1 (factorial plots, two outcomes) - Strength Main Effect: InjTemp plot matches", {
  plotName <- results[["results"]][["Strength"]][["collection"]][["Strength_factorialPlots"]][["collection"]][["Strength_factorialPlots_mainEffect"]][["collection"]][["Strength_factorialPlots_mainEffect_mainEffect_InjTemp"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-injtemp-54-19")
})

test_that("54.20 Data example 1 (factorial plots, two outcomes) - Strength Main Effect: Material plot matches", {
  plotName <- results[["results"]][["Strength"]][["collection"]][["Strength_factorialPlots"]][["collection"]][["Strength_factorialPlots_mainEffect"]][["collection"]][["Strength_factorialPlots_mainEffect_mainEffect_Material"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-material-54-20")
})

#### Data example 2 (factorial plots, one outcome) ####
options <- analysisOptions("doeAnalysis")
options$designType <- "factorialDesign"
options$dependentFactorial <- c("Distance")
options$fixedFactorsFactorial <- c("Ball")
options$continuousFactorsFactorial <- c("Angle", "Vertical")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Ball"),
  list(components = "Angle"),
  list(components = "Vertical"),
  list(components = c("Ball", "Angle")),
  list(components = c("Angle", "Vertical")),
  list(components = c("Ball", "Vertical"))
)
options$mainEffectsPlot <- TRUE
options$mainEffectsPlotCi <- TRUE
options$interactionPlot <- TRUE
options$interactionPlotCi <- TRUE
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample2.csv", options)

test_that("55.1 Data example 2 (factorial plots, one outcome) - ANOVA table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(3442.47916666667, 20654.875, 6, 28.3445022585625, 2.35137006826626e-05,
                                      "Model", 6758.22916666667, 20274.6875, 3, 55.6455486305678,
                                      3.9217489127851e-06, "<unicode> Linear terms", 826.5625, 826.5625,
                                      1, 6.80570644405055, 0.0283276128893302, "<unicode> <unicode> Ball",
                                      4257.5625, 4257.5625, 1, 35.055692149351, 0.000223251267369552,
                                      "<unicode> <unicode> Angle", 15190.5625, 15190.5625, 1, 125.075247298302,
                                      1.39986713911565e-06, "<unicode> <unicode> Vertical", 126.729166666667,
                                      380.1875, 3, 1.04345588655727, 0.419334533008106, "<unicode> Interaction terms",
                                      85.5624999999998, 85.5624999999998, 1, 0.704499971410599, 0.423009692024339,
                                      "<unicode> <unicode> Ball<unicode><unicode><unicode>Angle",
                                      280.5625, 280.5625, 1, 2.31008062210533, 0.162858010109754,
                                      "<unicode> <unicode> Angle<unicode><unicode><unicode>Vertical",
                                      14.0625, 14.0625, 1, 0.115787066155869, 0.741456839635441, "<unicode> <unicode> Ball<unicode><unicode><unicode>Vertical",
                                      121.451388888889, 1093.0625, 9, "", "", "Error", 162.5625, 162.5625,
                                      1, 1.39763567974207, 0.271064359803789, "<unicode> Lack of fit",
                                      116.3125, 930.5, 8, "", "", "<unicode> Pure error", "", 21747.9375,
                                      15, "", "", "Total"))
})

test_that("55.2 Data example 2 (factorial plots, one outcome) - Coded Coefficients table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 260.4375, "", 8.41437497943459e-15, 2.75512464428663,
                                      "(Intercept)", 94.5283911347079, "", "A", -7.1875, -14.375,
                                      0.0283276128893302, 2.75512464428663, "Ball", -2.60877489332647,
                                      1, "B", 16.3125, 32.625, 0.000223251267369552, 2.75512464428663,
                                      "Angle", 5.92078475789747, 1, "C", 30.8125, 61.625, 1.39986713911565e-06,
                                      2.75512464428663, "Vertical", 11.1837045426952, 1, "AB", -2.3125,
                                      -4.62499999999999, 0.42300969202434, 2.75512464428663, "Ball<unicode>Angle",
                                      -0.839344965678951, 1, "BC", 4.1875, 8.37500000000001, 0.162858010109754,
                                      2.75512464428664, "Angle<unicode>Vertical", 1.51989493785108,
                                      1, "AC", 0.937500000000003, 1.87500000000001, 0.74145683963544,
                                      2.75512464428663, "Ball<unicode>Vertical", 0.340274986086063,
                                      1))
})

test_that("55.3 Data example 2 (factorial plots, one outcome) - Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Distance = 260.44 <unicode> 7.19 A + 16.31 B + 30.81 C <unicode> 2.31 AB + 4.19 BC + 0.94 AC"
                                 ))
})

test_that("55.4 Data example 2 (factorial plots, one outcome) - Model Summary table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.916232477984023, 0.841151958251185, 0.949739486790414, 11.0204985771465
                                 ))
})

test_that("55.5 Data example 2 (factorial plots, one outcome) - Interaction: Angle x Vertical plot matches", {
  plotName <- results[["results"]][["Distance"]][["collection"]][["Distance_factorialPlots"]][["collection"]][["Distance_factorialPlots_interactionEffect"]][["collection"]][["Distance_factorialPlots_interactionEffect_interaction_Angle_x_Vertical"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-angle-x-vertical-55-05")
})

test_that("55.6 Data example 2 (factorial plots, one outcome) - Interaction: Ball x Angle plot matches", {
  plotName <- results[["results"]][["Distance"]][["collection"]][["Distance_factorialPlots"]][["collection"]][["Distance_factorialPlots_interactionEffect"]][["collection"]][["Distance_factorialPlots_interactionEffect_interaction_Angle_x_Ball"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-angle-x-ball-55-06")
})

test_that("55.7 Data example 2 (factorial plots, one outcome) - Interaction: Ball x Vertical plot matches", {
  plotName <- results[["results"]][["Distance"]][["collection"]][["Distance_factorialPlots"]][["collection"]][["Distance_factorialPlots_interactionEffect"]][["collection"]][["Distance_factorialPlots_interactionEffect_interaction_Vertical_x_Ball"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-vertical-x-ball-55-07")
})

test_that("55.8 Data example 2 (factorial plots, one outcome) - Main Effect: Angle plot matches", {
  plotName <- results[["results"]][["Distance"]][["collection"]][["Distance_factorialPlots"]][["collection"]][["Distance_factorialPlots_mainEffect"]][["collection"]][["Distance_factorialPlots_mainEffect_mainEffect_Angle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-angle-55-08")
})

test_that("55.9 Data example 2 (factorial plots, one outcome) - Main Effect: Ball plot matches", {
  plotName <- results[["results"]][["Distance"]][["collection"]][["Distance_factorialPlots"]][["collection"]][["Distance_factorialPlots_mainEffect"]][["collection"]][["Distance_factorialPlots_mainEffect_mainEffect_Ball"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-ball-55-09")
})

test_that("55.10 Data example 2 (factorial plots, one outcome) - Main Effect: Vertical plot matches", {
  plotName <- results[["results"]][["Distance"]][["collection"]][["Distance_factorialPlots"]][["collection"]][["Distance_factorialPlots_mainEffect"]][["collection"]][["Distance_factorialPlots_mainEffect_mainEffect_Vertical"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-vertical-55-10")
})

#### Data example 3 (response surface, two outcomes, factorial plots) ####
options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- c("Syruploss", "Cost")
options$fixedFactorsResponseSurface <- c("Nozzle")
options$continuousFactorsResponseSurface <- c("Speed", "Pressure")
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$mainEffectsPlot <- TRUE
options$mainEffectsPlotCi <- TRUE
options$interactionPlot <- TRUE
options$interactionPlotCi <- TRUE
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("56.1 Data example 3 (response surface, two outcomes) - Cost ANOVA table results match", {
  table <- results[["results"]][["Cost"]][["collection"]][["Cost_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(3125.91414141414, 34385.0555555555, 11, 6.11326630415483, 7.23467695403443e-06,
                                      "Model", 2325.06481481481, 9300.25925925924, 4, 4.54706679210107,
                                      0.00384181340693249, "<unicode> Linear terms", 6833.77777777778,
                                      6833.77777777778, 1, 13.3646356006667, 0.000707563847967094,
                                      "<unicode> <unicode> Speed", 2116, 2116, 1, 4.13820435059667,
                                      0.0482724014451911, "<unicode> <unicode> Pressure", 175.240740740741,
                                      350.481481481482, 2, 0.34271360857047, 0.711807922788335, "<unicode> <unicode> Nozzle",
                                      12021.8703703704, 24043.7407407407, 2, 23.5108488983817, 1.40871056018262e-07,
                                      "<unicode> Squared terms", 4306.7037037037, 4306.7037037037,
                                      1, 8.4225047275035, 0.00587968269999727, "<unicode> <unicode> Speed^2",
                                      19737.037037037, 19737.037037037, 1, 38.59919306926, 1.96212230408649e-07,
                                      "<unicode> <unicode> Pressure^2", 208.211111111111, 1041.05555555555,
                                      5, 0.407192876107072, 0.84107276526268, "<unicode> Interaction terms",
                                      0.166666666667879, 0.166666666667879, 1, 0.000325945522261088,
                                      0.985681300491247, "<unicode> <unicode> Speed<unicode><unicode><unicode>Pressure",
                                      130.361111111111, 260.722222222223, 2, 0.254943722660026, 0.776150679069542,
                                      "<unicode> <unicode> Speed<unicode><unicode><unicode>Nozzle",
                                      390.083333333334, 780.166666666668, 2, 0.762875494846526, 0.472675794131356,
                                      "<unicode> <unicode> Pressure<unicode><unicode><unicode>Nozzle",
                                      511.332892416226, 21475.9814814815, 42, "", "", "Error", 784.998765432099,
                                      11774.9814814815, 15, 2.18482287049445, 0.0373729716277226,
                                      "<unicode> Lack of fit", 359.296296296296, 9701, 27, "", "",
                                      "<unicode> Pure error", "", 55861.037037037, 53, "", "", "Total"
                                 ))
})

test_that("56.2 Data example 3 (response surface, two outcomes) - Cost Uncoded Coefficients table results match", {
  table <- results[["results"]][["Cost"]][["collection"]][["Cost_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 325.648148148162, "", 0.204046185282406, 252.405013309973,
                                      "(Intercept)", 1.29018098284855, "", "B", -10.690277777778,
                                      27.5555555555556, 0.0103445869391715, 3.98181749804874, "Speed",
                                      -2.68477341892657, 446.499999999983, "C", 50.0999999999997,
                                      15.3333333333333, 5.43884056833538e-06, 9.62330859388601, "Pressure",
                                      5.20610967747931, 162.999999999999, "A1", -45.0462962962947,
                                      "", 0.217976561749922, 36.0176413208199, "Nozzle1", -1.25067313250898,
                                      91.3333333333335, "A2", 28.5092592592587, "", 0.433078949880629,
                                      36.0176413208199, "Nozzle2", 0.791535986638275, 91.3333333333334,
                                      "B^2", 0.0473611111111117, "", 0.00587968269999673, 0.016319289653662,
                                      "Speed^2", 2.90215518666795, 432.999999999985, "C^2", -1.62222222222222,
                                      "", 1.96212230408646e-07, 0.26110863445859, "Pressure^2", -6.2128248864152,
                                      109.000000000001, "BC", 0.000833333333334677, 0.166666666666667,
                                      0.985681300491276, 0.0461579215130072, "Speed<unicode>Pressure",
                                      0.0180539614007499, 68.499999999998, "BA1", 0.19027777777777,
                                      "", 0.479172295252194, 0.266492884107683, "Speed<unicode>Nozzle1",
                                      0.714006974013173, 73.3333333333335, "BA2", -0.0930555555555526,
                                      "", 0.728694435426281, 0.266492884107683, "Speed<unicode>Nozzle2",
                                      -0.349185892400606, 73.3333333333335, "CA1", 1.24999999999997,
                                      "", 0.247548766895022, 1.06597153643073, "Pressure<unicode>Nozzle1",
                                      1.17263919089756, 19.3333333333334, "CA2", -0.983333333333321,
                                      "", 0.361549407955619, 1.06597153643073, "Pressure<unicode>Nozzle2",
                                      -0.922476163506097, 19.3333333333334))
})

test_that("56.3 Data example 3 (response surface, two outcomes) - Cost Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Cost"]][["collection"]][["Cost_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1, "A1", 2, "A2"))
})

test_that("56.4 Data example 3 (response surface, two outcomes) - Cost Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Cost"]][["collection"]][["Cost_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Cost = 325.65 <unicode> 10.69 B + 50.1 C <unicode> 45.05 A1 + 28.51 A2 + 0.047 B^2 <unicode> 1.62 C^2 + 0.00083 BC + 0.19 BA1 <unicode> 0.093 BA2 + 1.25 CA1 <unicode> 0.98 CA2"
                                 ))
})

test_that("56.5 Data example 3 (response surface, two outcomes) - Cost Model Summary table results match", {
  table <- results[["results"]][["Cost"]][["collection"]][["Cost_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.514856065416552, 0.376163467067314, 0.615546315990475, 22.6126710588604
                                 ))
})

test_that("56.6 Data example 3 (response surface, two outcomes) - Syruploss ANOVA table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(12795.3472222222, 140748.819444444, 11, 16.1121412590272, 1.00856773498586e-11,
                                      "Model", 700.00694444444, 2800.02777777776, 4, 0.881461876360868,
                                      0.483254093111331, "<unicode> Linear terms", 1406.25, 1406.25,
                                      1, 1.7707763808204, 0.190465743220121, "<unicode> <unicode> Speed",
                                      400, 400, 1, 0.503687503877802, 0.481806138664332, "<unicode> <unicode> Pressure",
                                      496.888888888887, 993.777777777774, 2, 0.625691810372645, 0.539802621440337,
                                      "<unicode> <unicode> Nozzle", 64244.7083333333, 128489.416666667,
                                      2, 80.8981419444353, 3.93653054109426e-15, "<unicode> Squared terms",
                                      59784.0833333333, 59784.0833333333, 1, 75.281239264473, 6.50260075783081e-11,
                                      "<unicode> <unicode> Speed^2", 68705.3333333333, 68705.3333333333,
                                      1, 86.5150446243976, 9.31517935208926e-12, "<unicode> <unicode> Pressure^2",
                                      1891.875, 9459.375, 5, 2.38228449099704, 0.054479280277804,
                                      "<unicode> Interaction terms", 425.041666666664, 425.041666666664,
                                      1, 0.535220440318483, 0.468482798511171, "<unicode> <unicode> Speed<unicode><unicode><unicode>Pressure",
                                      2006.08333333333, 4012.16666666666, 2, 2.52609776684382, 0.0920571112118067,
                                      "<unicode> <unicode> Speed<unicode><unicode><unicode>Nozzle",
                                      2511.08333333333, 5022.16666666666, 2, 3.16200324048954, 0.0525791409765416,
                                      "<unicode> <unicode> Pressure<unicode><unicode><unicode>Nozzle",
                                      794.143187830688, 33354.0138888889, 42, "", "", "Error", 1455.90092592593,
                                      21838.5138888889, 15, 3.41360123312058, 0.00268930379712531,
                                      "<unicode> Lack of fit", 426.5, 11515.5, 27, "", "", "<unicode> Pure error",
                                      "", 174102.833333333, 53, "", "", "Total"))
})

test_that("56.7 Data example 3 (response surface, two outcomes) - Syruploss Uncoded Coefficients table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 1894.69444444448, "", 3.67539211300177e-07, 314.554222132801,
                                      "(Intercept)", 6.02342715859196, "", "B", -42.6687500000005,
                                      12.5, 8.30873548420183e-11, 4.96225288613952, "Speed", -8.59866495703636,
                                      446.499999999983, "C", 86.4166666666658, 6.66666666666668, 7.39436893500888e-09,
                                      11.9928376595922, "Pressure", 7.205689689091, 162.999999999999,
                                      "A1", -16.9444444444391, "", 0.707704590783008, 44.8861969901336,
                                      "Nozzle1", -0.377497885333517, 91.3333333333335, "A2", 109.861111111109,
                                      "", 0.0186453946980925, 44.8861969901337, "Nozzle2", 2.44754776474508,
                                      91.3333333333334, "B^2", 0.176458333333335, "", 6.50260075782852e-11,
                                      0.0203375574654827, "Speed^2", 8.67647620088218, 432.999999999985,
                                      "C^2", -3.02666666666666, "", 9.31517935208782e-12, 0.325400919447723,
                                      "Pressure^2", -9.30134638772251, 109.000000000001, "BC", 0.0420833333333381,
                                      8.41666666666667, 0.468482798511116, 0.0575232991864556, "Speed<unicode>Pressure",
                                      0.731587616296651, 68.499999999998, "BA1", -0.137500000000027,
                                      "", 0.680967457018566, 0.332110922699755, "Speed<unicode>Nozzle1",
                                      -0.414018301121443, 73.3333333333335, "BA2", -0.566666666666656,
                                      "", 0.0953454884663746, 0.332110922699755, "Speed<unicode>Nozzle2",
                                      -1.70625724098497, 73.3333333333335, "CA1", 2.59999999999989,
                                      "", 0.0569946813000773, 1.32844369079902, "Pressure<unicode>Nozzle1",
                                      1.95717742348271, 19.3333333333334, "CA2", -3.11666666666663,
                                      "", 0.0237654640924297, 1.32844369079902, "Pressure<unicode>Nozzle2",
                                      -2.34610370635434, 19.3333333333334))
})

test_that("56.8 Data example 3 (response surface, two outcomes) - Syruploss Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1, "A1", 2, "A2"))
})

test_that("56.9 Data example 3 (response surface, two outcomes) - Syruploss Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Syruploss = 1894.69 <unicode> 42.67 B + 86.42 C <unicode> 16.94 A1 + 109.86 A2 + 0.18 B^2 <unicode> 3.03 C^2 + 0.042 BC <unicode> 0.14 BA1 <unicode> 0.57 BA2 + 2.6 CA1 <unicode> 3.12 CA2"
                                 ))
})

test_that("56.10 Data example 3 (response surface, two outcomes) - Syruploss Model Summary table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.75824868470439, 0.698777409935859, 0.808423485992158, 28.1805462656542
                                 ))
})

test_that("56.11 Data example 3 (response surface, two outcomes) - Cost Interaction: Pressure x Nozzle plot matches", {
  plotName <- results[["results"]][["Cost"]][["collection"]][["Cost_factorialPlots"]][["collection"]][["Cost_factorialPlots_interactionEffect"]][["collection"]][["Cost_factorialPlots_interactionEffect_interaction_Pressure_x_Nozzle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-pressure-x-nozzle-56-11")
})

test_that("56.12 Data example 3 (response surface, two outcomes) - Cost Interaction: Speed x Nozzle plot matches", {
  plotName <- results[["results"]][["Cost"]][["collection"]][["Cost_factorialPlots"]][["collection"]][["Cost_factorialPlots_interactionEffect"]][["collection"]][["Cost_factorialPlots_interactionEffect_interaction_Speed_x_Nozzle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-speed-x-nozzle-56-12")
})

test_that("56.13 Data example 3 (response surface, two outcomes) - Cost Interaction: Speed x Pressure plot matches", {
  plotName <- results[["results"]][["Cost"]][["collection"]][["Cost_factorialPlots"]][["collection"]][["Cost_factorialPlots_interactionEffect"]][["collection"]][["Cost_factorialPlots_interactionEffect_interaction_Speed_x_Pressure"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-speed-x-pressure-56-13")
})

test_that("56.14 Data example 3 (response surface, two outcomes) - Cost Main Effect: Nozzle plot matches", {
  plotName <- results[["results"]][["Cost"]][["collection"]][["Cost_factorialPlots"]][["collection"]][["Cost_factorialPlots_mainEffect"]][["collection"]][["Cost_factorialPlots_mainEffect_mainEffect_Nozzle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-nozzle-56-14")
})

test_that("56.15 Data example 3 (response surface, two outcomes) - Cost Main Effect: Pressure plot matches", {
  plotName <- results[["results"]][["Cost"]][["collection"]][["Cost_factorialPlots"]][["collection"]][["Cost_factorialPlots_mainEffect"]][["collection"]][["Cost_factorialPlots_mainEffect_mainEffect_Pressure"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-pressure-56-15")
})

test_that("56.16 Data example 3 (response surface, two outcomes) - Cost Main Effect: Speed plot matches", {
  plotName <- results[["results"]][["Cost"]][["collection"]][["Cost_factorialPlots"]][["collection"]][["Cost_factorialPlots_mainEffect"]][["collection"]][["Cost_factorialPlots_mainEffect_mainEffect_Speed"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-speed-56-16")
})

test_that("56.17 Data example 3 (response surface, two outcomes) - Syruploss Interaction: Pressure x Nozzle plot matches", {
  plotName <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_factorialPlots"]][["collection"]][["Syruploss_factorialPlots_interactionEffect"]][["collection"]][["Syruploss_factorialPlots_interactionEffect_interaction_Pressure_x_Nozzle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-pressure-x-nozzle-56-17")
})

test_that("56.18 Data example 3 (response surface, two outcomes) - Syruploss Interaction: Speed x Nozzle plot matches", {
  plotName <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_factorialPlots"]][["collection"]][["Syruploss_factorialPlots_interactionEffect"]][["collection"]][["Syruploss_factorialPlots_interactionEffect_interaction_Speed_x_Nozzle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-speed-x-nozzle-56-18")
})

test_that("56.19 Data example 3 (response surface, two outcomes) - Syruploss Interaction: Speed x Pressure plot matches", {
  plotName <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_factorialPlots"]][["collection"]][["Syruploss_factorialPlots_interactionEffect"]][["collection"]][["Syruploss_factorialPlots_interactionEffect_interaction_Speed_x_Pressure"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-speed-x-pressure-56-19")
})

test_that("56.20 Data example 3 (response surface, two outcomes) - Syruploss Main Effect: Nozzle plot matches", {
  plotName <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_factorialPlots"]][["collection"]][["Syruploss_factorialPlots_mainEffect"]][["collection"]][["Syruploss_factorialPlots_mainEffect_mainEffect_Nozzle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-nozzle-56-20")
})

test_that("56.21 Data example 3 (response surface, two outcomes) - Syruploss Main Effect: Pressure plot matches", {
  plotName <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_factorialPlots"]][["collection"]][["Syruploss_factorialPlots_mainEffect"]][["collection"]][["Syruploss_factorialPlots_mainEffect_mainEffect_Pressure"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-pressure-56-21")
})

test_that("56.22 Data example 3 (response surface, two outcomes) - Syruploss Main Effect: Speed plot matches", {
  plotName <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_factorialPlots"]][["collection"]][["Syruploss_factorialPlots_mainEffect"]][["collection"]][["Syruploss_factorialPlots_mainEffect_mainEffect_Speed"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-speed-56-22")
})


## Contour plot ####

options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- c("A", "B", "C")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$contourSurfacePlot <- TRUE
options$contourSurfacePlotType <- "contourPlot"
options$contourSurfacePlotVariables <- c("A", "B")
options$contourSurfacePlotResponseDivision <- 5
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/RSM3contCCD.csv", options)

test_that("57.1 Contour plot matches", {
  plotName <- results[["results"]][["Result"]][["collection"]][["Result_contourSurfacePlot"]][["collection"]][["Result_contourSurfacePlot_Contour plot of Result vs A and B"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "contour-plot57")
})

## Effects: 2 x coefficient for main effects and interactions of every order ####
# Data: plasma etch experiment, 2^4 design with 4 center points (Table 13.18) in
# Montgomery, D. C. (2020). Introduction to statistical quality control (8th ed.). John Wiley & Sons.
# Reference effects: Minitab output in the book for the model with main effects and two-way interactions
# (book reports them rounded to 2 decimals). Minitab also fits a center point term, which changes the constant
# and the standard errors, but not the effects and coefficients of the factorial terms.

etchTerms <- c("Gap", "Pressure", "Flow", "Power")
etchData <- data.frame(
  Gap      = c(rep(c(-1, 1), 8), 0, 0, 0, 0),
  Pressure = c(rep(rep(c(-1, 1), each = 2), 4), 0, 0, 0, 0),
  Flow     = c(rep(rep(c(-1, 1), each = 4), 2), 0, 0, 0, 0),
  Power    = c(rep(c(-1, 1), each = 8), 0, 0, 0, 0),
  EtchRate = c(550, 669, 604, 650, 633, 642, 601, 635, 1037, 749, 1052, 868, 1075, 860, 1063, 729, 706, 764, 780, 761)
)
# order: A, B, C, D, AB, AC, AD, BC, BD, CD
etchMinitabEffects <- c(-101.625, -1.625, 7.375, 306.125, -7.875, -24.875, -153.625, -43.875, -0.625, -2.125)

# same runs in physical units (levels chosen for this test)
etchDataUncoded <- transform(etchData, Gap = 1 + 0.2 * Gap, Pressure = 450 + 50 * Pressure, Flow = 162.5 + 37.5 * Flow, Power = 300 + 25 * Power)

# factorial runs with text labels (center points dropped): once with distinct labels per factor, once with the same labels for all factors
etchFactorial <- etchData[1:16, ]
etchDataDistinct <- data.frame(
  Gap      = ifelse(etchFactorial$Gap == 1, "wide", "narrow"),
  Pressure = ifelse(etchFactorial$Pressure == 1, "high", "low"),
  Flow     = ifelse(etchFactorial$Flow == 1, "fast", "slow"),
  Power    = ifelse(etchFactorial$Power == 1, "strong", "weak"),
  EtchRate = etchFactorial$EtchRate
)
etchDataShared <- data.frame(lapply(etchFactorial[etchTerms], function(x) ifelse(x == 1, "hi", "lo")), EtchRate = etchFactorial$EtchRate)

etchOptions <- function(continuous = character(0), discrete = character(0), coded) {
  options <- analysisOptions("doeAnalysis")
  options$dependentFactorial         <- "EtchRate"
  options$continuousFactorsFactorial <- continuous
  options$fixedFactorsFactorial      <- discrete
  options$codeFactors                <- coded
  options$codeFactorsMethod          <- "automatic"
  options$highestOrder               <- FALSE
  options$modelTerms <- lapply(c(as.list(etchTerms), combn(etchTerms, 2, simplify = FALSE)), function(x) list(components = x))
  options
}

etchTableColumn <- function(results, column) {
  rows <- results[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]][["data"]]
  vapply(rows[-1], function(row) as.numeric(row[[column]]), numeric(1)) # drop intercept
}

set.seed(123)
resultsEtchCoded    <- runAnalysis("doeAnalysis", etchData, etchOptions(continuous = etchTerms, coded = TRUE))
resultsEtchUncoded  <- runAnalysis("doeAnalysis", etchDataUncoded, etchOptions(continuous = etchTerms, coded = FALSE))
resultsEtchDistinct <- runAnalysis("doeAnalysis", etchDataDistinct, etchOptions(discrete = etchTerms, coded = FALSE))
resultsEtchShared   <- runAnalysis("doeAnalysis", etchDataShared, etchOptions(discrete = etchTerms, coded = FALSE))

test_that("Effects match Minitab for continuous predictors in coded units", {
  expect_equal(etchTableColumn(resultsEtchCoded, "effects"), etchMinitabEffects)
  expect_equal(etchTableColumn(resultsEtchCoded, "effects"), 2 * etchTableColumn(resultsEtchCoded, "coef"))
})

test_that("Effects match Minitab for continuous predictors in uncoded units", {
  expect_equal(etchTableColumn(resultsEtchUncoded, "effects"), etchMinitabEffects)
})

test_that("Effects match Minitab for 2-level discrete predictors", {
  # all factors have level "hi" as first level (+1 in sum-to-zero contrasts), so signs match Minitab
  expect_equal(etchTableColumn(resultsEtchShared, "effects"), etchMinitabEffects)
  expect_equal(etchTableColumn(resultsEtchShared, "effects"), 2 * etchTableColumn(resultsEtchShared, "coef"))
})

test_that("Effects do not depend on the labels of discrete predictor levels", {
  expect_equal(abs(etchTableColumn(resultsEtchDistinct, "effects")), abs(etchMinitabEffects))
  expect_equal(etchTableColumn(resultsEtchDistinct, "effects"), 2 * etchTableColumn(resultsEtchDistinct, "coef"))
})

test_that("Effects are 2 x coefficient for -1/+1 terms and missing for squared, multi-level and excluded terms", {
  set.seed(1)
  toy <- data.frame(F = factor(rep(c("a", "b", "c"), 8)), X = rep(c(-1, 0, 1), each = 8), Z = rep(c(-1, 1), 12), Cov = rnorm(24))
  contrasts(toy$F) <- "contr.sum"
  toy$y <- rnorm(24)
  fit <- stats::lm(y ~ X * Z + F + F:X + I(X^2) + Cov, data = toy)

  effects <- jaspQualityControl:::.doeCoefficientEffects(fit, excludeVars = "Cov")
  names(effects) <- names(stats::coef(fit))
  defined <- c("X", "Z", "X:Z")
  expect_equal(effects[defined], 2 * stats::coef(fit)[defined])
  expect_true(all(is.na(effects[setdiff(names(effects), defined)]))) # intercept, F1, F2, I(X^2), Cov, X:F1, X:F2

  expect_true(is.na(jaspQualityControl:::.doeCoefficientEffects(stats::lm(y ~ 1, data = toy))))
})


## Confidence intervals, lack of fit and prediction intervals (jasp-issues#4640) ####
# Plasma etch data from above. References come from independent lm() fits: confint() for the coefficients (effect
# intervals: 2 x the interval of the coefficient in coded units), predict() for fitted values with confidence and
# prediction intervals, and the F-test of the model against the cell-means model (one mean per distinct setting),
# which is the lack-of-fit test.

doeTableColumn <- function(table, column) {
  vapply(table[["data"]], function(row) {
    value <- row[[column]]
    if (is.null(value) || identical(value, "")) NA_real_ else as.numeric(value)
  }, numeric(1))
}
doeTableTerms <- function(table) vapply(table[["data"]], function(row) as.character(row[["terms"]]), character(1))
doeAnovaRow   <- function(table, label) table[["data"]][[which(doeTableTerms(table) == label)]]

etchCiOptions <- function(...) {
  options <- etchOptions(...)
  options$tableCoefficientsCi      <- TRUE
  options$tableCoefficientsCiLevel <- 0.9
  options
}

etchFitCoded   <- stats::lm(EtchRate ~ (Gap + Pressure + Flow + Power)^2, data = etchData)
etchFitUncoded <- stats::lm(EtchRate ~ (Gap + Pressure + Flow + Power)^2, data = etchDataUncoded)

set.seed(123)
resultsEtchCiCoded   <- runAnalysis("doeAnalysis", etchData, etchCiOptions(continuous = etchTerms, coded = TRUE))
resultsEtchCiUncoded <- runAnalysis("doeAnalysis", etchDataUncoded, etchCiOptions(continuous = etchTerms, coded = FALSE))

test_that("Coefficient and effect confidence intervals match confint() in coded units", {
  table <- resultsEtchCiCoded[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]]
  ref   <- stats::confint(etchFitCoded, level = 0.9)
  expect_equal(doeTableColumn(table, "coefLower"), unname(ref[, 1]))
  expect_equal(doeTableColumn(table, "coefUpper"), unname(ref[, 2]))
  expect_equal(doeTableColumn(table, "effectsLower")[-1], 2 * unname(ref[-1, 1]))
  expect_equal(doeTableColumn(table, "effectsUpper")[-1], 2 * unname(ref[-1, 2]))
  expect_true(is.na(doeTableColumn(table, "effectsLower")[1])) # no effect for the intercept
  overtitles <- vapply(table[["schema"]][["fields"]], function(field) if (is.null(field[["overTitle"]])) "" else field[["overTitle"]], character(1))
  expect_true(all(c("90% CI for effect", "90% CI for coefficient") %in% overtitles))
})

test_that("Coefficient and effect confidence intervals match confint() in uncoded units", {
  table <- resultsEtchCiUncoded[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]]
  ref   <- stats::confint(etchFitUncoded, level = 0.9)
  expect_equal(doeTableColumn(table, "coefLower"), unname(ref[, 1]))
  expect_equal(doeTableColumn(table, "coefUpper"), unname(ref[, 2]))
  # effects are defined in coded units, and so are their intervals
  refCoded <- stats::confint(etchFitCoded, level = 0.9)
  expect_equal(doeTableColumn(table, "effectsLower")[-1], 2 * unname(refCoded[-1, 1]))
  expect_equal(doeTableColumn(table, "effectsUpper")[-1], 2 * unname(refCoded[-1, 2]))
})

test_that("No confidence interval columns by default", {
  fields <- resultsEtchCoded[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]][["schema"]][["fields"]]
  expect_false(any(c("coefLower", "effectsLower") %in% vapply(fields, `[[`, character(1), "name")))
})

test_that("Lack of fit and pure error match the test against the cell-means model", {
  table <- resultsEtchCiCoded[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableAnova"]]
  ref   <- stats::anova(etchFitCoded, stats::lm(EtchRate ~ factor(paste(Gap, Pressure, Flow, Power)), data = etchData))
  lof   <- doeAnovaRow(table, "\u00A0 Lack of fit")
  pure  <- doeAnovaRow(table, "\u00A0 Pure error")
  error <- doeAnovaRow(table, "Error")
  expect_equal(c(lof[["df"]], lof[["adjss"]], lof[["fval"]], lof[["pval"]]),
               c(ref[["Df"]][2], ref[["Sum of Sq"]][2], ref[["F"]][2], ref[["Pr(>F)"]][2]))
  expect_equal(c(pure[["df"]], pure[["adjss"]]), c(ref[["Res.Df"]][2], ref[["RSS"]][2]))
  centerRuns <- etchData$EtchRate[17:20]
  expect_equal(c(pure[["df"]], pure[["adjss"]]), c(3, sum((centerRuns - mean(centerRuns))^2))) # the 4 center points
  expect_equal(lof[["df"]] + pure[["df"]], error[["df"]])
  expect_equal(lof[["adjss"]] + pure[["adjss"]], error[["adjss"]])
})

test_that("Center point indicator: effect interval and lack of fit after the curvature term", {
  # 0/1 center point indicator as a discrete factor: its effect is the difference between center point and factorial mean
  etchDataCenter <- transform(etchData, Center = ifelse(Gap == 0, "1", "0"))
  options <- etchCiOptions(continuous = etchTerms, discrete = "Center", coded = TRUE)
  options$modelTerms <- c(options$modelTerms, list(list(components = "Center")))
  set.seed(123)
  results    <- runAnalysis("doeAnalysis", etchDataCenter, options)
  coefTable  <- results[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]]
  anovaTable <- results[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableAnova"]]

  refData <- transform(etchDataCenter, Center = ifelse(Center == "1", 1, -1))
  refFit  <- stats::lm(EtchRate ~ (Gap + Pressure + Flow + Power)^2 + Center, data = refData)
  center  <- which(doeTableTerms(coefTable) == "Center")
  expect_equal(doeTableColumn(coefTable, "effects")[center], 2 * unname(stats::coef(refFit)["Center"]))
  expect_equal(c(doeTableColumn(coefTable, "effectsLower")[center], doeTableColumn(coefTable, "effectsUpper")[center]),
               2 * unname(stats::confint(refFit, level = 0.9)["Center", ]))

  ref <- stats::anova(refFit, stats::lm(EtchRate ~ factor(paste(Gap, Pressure, Flow, Power)), data = refData))
  lof <- doeAnovaRow(anovaTable, "\u00A0 Lack of fit")
  expect_equal(c(lof[["df"]], lof[["adjss"]], lof[["fval"]], lof[["pval"]]),
               c(ref[["Df"]][2], ref[["Sum of Sq"]][2], ref[["F"]][2], ref[["Pr(>F)"]][2]))
})

test_that("No lack of fit split without replicates or without degrees of freedom for lack of fit", {
  colNames <- c("Df", "Sum Sq", "Mean Sq", "F value", "Pr(>F)")
  set.seed(1)
  design     <- expand.grid(A = c(-1, 1), B = c(-1, 1))
  replicated <- transform(rbind(design, design), y = rnorm(8))
  single     <- transform(design, y = rnorm(4))
  expect_null(jaspQualityControl:::.doeAnovaLackOfFitRows(stats::lm(y ~ A + B, data = single), colNames))     # no replicates
  expect_null(jaspQualityControl:::.doeAnovaLackOfFitRows(stats::lm(y ~ A * B, data = replicated), colNames)) # one coefficient per setting
  rows <- jaspQualityControl:::.doeAnovaLackOfFitRows(stats::lm(y ~ A + B, data = replicated), colNames)
  expect_equal(rows[["Df"]], c(1, 4))
  expect_equal(rownames(rows), c("\u00A0 Lack of fit", "\u00A0 Pure error"))
})

test_that("Lack of fit groups the runs on the variables, not on the model terms", {
  # with I(A^2) but not A in the model, the runs at A = -a and A = +a are distinct settings, not replicates
  colNames <- c("Df", "Sum Sq", "Mean Sq", "F value", "Pr(>F)")
  squares  <- data.frame(A = rep(c(-2, -1, 1, 2), each = 2))
  squares$y <- squares$A + rep(c(-0.1, 0.1), 4)
  fit  <- stats::lm(y ~ I(A^2), data = squares)
  ref  <- stats::anova(fit, stats::lm(y ~ factor(A), data = squares))
  rows <- jaspQualityControl:::.doeAnovaLackOfFitRows(fit, colNames, squares)
  expect_equal(rows[["Df"]], c(ref[["Df"]][2], ref[["Res.Df"]][2]))
  expect_equal(c(rows[["Sum Sq"]][1], rows[["F value"]][1], rows[["Pr(>F)"]][1]),
               c(ref[["Sum of Sq"]][2], ref[["F"]][2], ref[["Pr(>F)"]][2]))
})

test_that("Lack of fit in factorial designs does not depend on the coding", {
  # The factorial ANOVA uses the continuous predictors in coded units also when the results are shown in uncoded units,
  # so 3-level continuous predictors have 1 df each in both and the split of Error is the same.
  set.seed(1)
  grid    <- expand.grid(A = c(100, 150, 200), B = c(1, 2, 3))
  lofData <- rbind(grid, grid[c(1, 3, 5, 9), ])
  lofData$y <- round(10 + 0.02 * lofData$A + 3 * lofData$B - 2 * (lofData$B - 2)^2 + rnorm(nrow(lofData)), 2)
  lofOptions <- function(coded) {
    options <- analysisOptions("doeAnalysis")
    options$dependentFactorial         <- "y"
    options$continuousFactorsFactorial <- c("A", "B")
    options$codeFactors                <- coded
    options$codeFactorsMethod          <- "automatic"
    options$highestOrder               <- FALSE
    options$modelTerms                 <- list(list(components = "A"), list(components = "B"))
    options
  }
  cellMeans <- stats::lm(y ~ factor(paste(A, B)), data = lofData)
  ref <- stats::anova(stats::lm(y ~ A + B, data = lofData), cellMeans)
  for (coding in c("uncoded", "coded")) {
    set.seed(123)
    results <- runAnalysis("doeAnalysis", lofData, lofOptions(coded = coding == "coded"))
    table   <- results[["results"]][["y"]][["collection"]][["y_tableAnova"]]
    lof     <- doeAnovaRow(table, "  Lack of fit")
    pure    <- doeAnovaRow(table, "  Pure error")
    expect_equal(c(lof[["df"]], lof[["adjss"]], lof[["fval"]], lof[["pval"]]),
                 c(ref[["Df"]][2], ref[["Sum of Sq"]][2], ref[["F"]][2], ref[["Pr(>F)"]][2]), label = coding)
    expect_equal(c(pure[["df"]], pure[["adjss"]]), c(ref[["Res.Df"]][2], ref[["RSS"]][2]), label = coding)
  }
  expect_equal(ref[["Df"]][2], 6)
})

test_that("Squared terms without their linear terms are rejected", {
  # Uncoded, the effects come from a fit on coded continuous predictors. Here the coded A^2 and B^2 coincide, so that
  # fit has one coefficient less and one more error df than the uncoded fit: it is another model, so no effects.
  set.seed(3)
  sqData <- data.frame(A = c(0, 2, 1, 0, 2, 1, 0, 2, 1, 0),
                       B = c(10, 12, 11, 12, 10, 11, 10, 10, 11, 12),
                       C = c(-1, -1, -1, 1, 1, 1, 0, 0, 1, -1))
  sqData$y <- round(5 + sqData$C + 0.3 * sqData$A^2 + 0.01 * sqData$B^2 + rnorm(10, sd = 0.2), 2)
  options <- analysisOptions("doeAnalysis")
  options$designType                       <- "responseSurfaceDesign"
  options$dependentResponseSurface         <- "y"
  options$continuousFactorsResponseSurface <- c("A", "B", "C")
  options$rsmPredefinedModel               <- FALSE
  options$modelTerms                       <- list(list(components = "C"))
  options$squaredTerms                     <- c("A", "B")
  options$codeFactors                      <- FALSE
  options$codeFactorsMethod                <- "automatic"
  options$tableCoefficientsCi              <- TRUE
  options$tableCoefficientsCiLevel         <- 0.95
  set.seed(123)
  results <- runAnalysis("doeAnalysis", sqData, options)
  summary <- results[["results"]][["y"]][["collection"]][["y_tableSummary"]]
  expect_match(summary[["error"]][["errorMessage"]], "omits lower-order terms")
  expect_length(summary[["data"]], 0)
})

etchOptimizerOptions <- function(...) {
  options <- etchOptions(...)
  options$responsesResponseOptimizer <- list(list(
    responseOptimizerGoal       = "maximize",
    responseOptimizerImportance = 1,
    responseOptimizerLowerBound = 0,
    responseOptimizerTarget     = 0.5,
    responseOptimizerUpperBound = 1,
    responseOptimizerWeight     = 1,
    variable                    = "EtchRate"
  ))
  options$optimizationIntervals      <- TRUE
  options$optimizationIntervalsLevel <- 0.9
  options
}

doePredictionReference <- function(fit, newdata, level) {
  ci <- stats::predict(fit, newdata, interval = "confidence", level = level)
  pi <- stats::predict(fit, newdata, interval = "prediction", level = level)
  c(fit = ci[1, "fit"], se = stats::predict(fit, newdata, se.fit = TRUE)[["se.fit"]][[1]],
    ciLower = ci[1, "lwr"], ciUpper = ci[1, "upr"], piLower = pi[1, "lwr"], piUpper = pi[1, "upr"])
}

doePredictionRow <- function(table) {
  row <- table[["data"]][[1]]
  vapply(c("fit", "se", "ciLower", "ciUpper", "piLower", "piUpper"), function(column) as.numeric(row[[column]]), numeric(1))
}

test_that("Prediction table at the optimal solution matches predict()", {
  # discrete predictors only, so the optimal settings are exact factor levels
  set.seed(123)
  results  <- runAnalysis("doeAnalysis", etchDataShared, etchOptimizerOptions(discrete = etchTerms, coded = FALSE))
  solution <- results[["results"]][["tableRoSolution"]][["data"]][[1]]
  newdata  <- as.data.frame(lapply(stats::setNames(etchTerms, etchTerms), function(term) factor(solution[[term]], levels = c("hi", "lo"))))

  refData <- etchDataShared
  for (term in etchTerms) {
    refData[[term]] <- factor(refData[[term]], levels = c("hi", "lo"))
    contrasts(refData[[term]]) <- "contr.sum"
  }
  refFit <- stats::lm(EtchRate ~ (Gap + Pressure + Flow + Power)^2, data = refData)

  prediction <- results[["results"]][["tableRoPrediction"]]
  expect_equal(prediction[["data"]][[1]][["response"]], "EtchRate")
  expect_equal(doePredictionRow(prediction), doePredictionReference(refFit, newdata, 0.9))
  expect_equal(doePredictionRow(prediction)[["fit"]], as.numeric(solution[["EtchRate_fit"]]), tolerance = 1e-3)
})

test_that("Prediction table at manually set factor levels matches predict()", {
  options <- etchOptimizerOptions(continuous = etchTerms, coded = FALSE)
  options$optimizationPlotCustomParameters      <- TRUE
  options$optimizationPlotCustomParameterValues <- list(
    list(value = 1.1, variable = "Gap"),
    list(value = 420, variable = "Pressure"),
    list(value = 150, variable = "Flow"),
    list(value = 310, variable = "Power")
  )
  set.seed(123)
  results    <- runAnalysis("doeAnalysis", etchDataUncoded, options)
  prediction <- results[["results"]][["plotRo"]][["collection"]][["plotRo_predictionTable"]]
  newdata    <- data.frame(Gap = 1.1, Pressure = 420, Flow = 150, Power = 310)
  expect_equal(doePredictionRow(prediction), doePredictionReference(etchFitUncoded, newdata, 0.9))
  expect_false(is.null(results[["results"]][["tableRoPrediction"]])) # the table for the optimal solution is shown as well
})

test_that("Predictions average over blocks and hold covariates at their mean", {
  blockData <- read.csv("datasets/doeAnalysis/fourBlocksFactorial.csv")
  blockData$Block <- factor(blockData$Blocks)
  contrasts(blockData$Block) <- "contr.sum"
  set.seed(1)
  blockData$Cov <- rnorm(nrow(blockData))
  fit <- stats::lm(Result ~ A + B + Cov + Block, data = blockData)

  prediction <- jaspQualityControl:::.doePredictionWithIntervals(fit, list(A = 1, B = -1), blockData, 0.95, blocks = "Block", covariates = "Cov")
  perBlock   <- data.frame(A = 1, B = -1, Cov = mean(blockData$Cov), Block = factor(levels(blockData$Block), levels = levels(blockData$Block)))
  x          <- colMeans(stats::model.matrix(~ A + B + Cov + Block, perBlock, contrasts.arg = list(Block = "contr.sum")))
  expect_equal(prediction[["fit"]], mean(stats::predict(fit, perBlock)))
  expect_equal(prediction[["se"]], sqrt(drop(t(x) %*% stats::vcov(fit) %*% x)))
})

test_that("Response optimizer averages over blocks and holds covariates at their mean", {
  # The optimizer used to add every block and covariate coefficient in full (as if each was 1)
  blockData <- read.csv("datasets/doeAnalysis/fourBlocksFactorial.csv")
  set.seed(1)
  blockData$Cov <- round(rnorm(nrow(blockData), mean = 10), 2)

  options <- analysisOptions("doeAnalysis")
  options$dependentFactorial         <- "Result"
  options$continuousFactorsFactorial <- c("A", "B")
  options$blocksFactorial            <- "Blocks"
  options$covariates                 <- "Cov"
  options$codeFactors                <- TRUE
  options$codeFactorsMethod          <- "automatic"
  options$highestOrder               <- FALSE
  options$modelTerms                 <- list(list(components = "A"), list(components = "B"))
  options$responsesResponseOptimizer <- list(list(
    responseOptimizerGoal       = "maximize",
    responseOptimizerImportance = 1,
    responseOptimizerLowerBound = 0,
    responseOptimizerTarget     = 0.5,
    responseOptimizerUpperBound = 1,
    responseOptimizerWeight     = 1,
    variable                    = "Result"
  ))
  options$optimizationPlot           <- TRUE
  options$optimizationIntervals      <- TRUE
  options$optimizationIntervalsLevel <- 0.95
  set.seed(123)
  results <- runAnalysis("doeAnalysis", blockData, options)

  refData <- blockData
  refData$Block <- factor(refData$Blocks)
  contrasts(refData$Block) <- "contr.sum"
  refFit <- stats::lm(Result ~ A + B + Block + Cov, data = refData)

  solution <- results[["results"]][["tableRoSolution"]][["data"]][[1]]
  perBlock <- data.frame(A = as.numeric(solution[["A"]]), B = as.numeric(solution[["B"]]), Cov = mean(blockData$Cov),
                         Block = factor(levels(refData$Block), levels = levels(refData$Block)))
  expected <- mean(stats::predict(refFit, perBlock))

  plotSummary <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]][[1]]
  prediction  <- results[["results"]][["tableRoPrediction"]][["data"]][[1]]
  expect_equal(as.numeric(solution[["Result_fit"]]), expected, tolerance = 1e-3)
  expect_equal(as.numeric(plotSummary[["Result fit"]]), expected, tolerance = 1e-3)
  expect_equal(as.numeric(prediction[["fit"]]), expected, tolerance = 1e-3)
})

test_that("Response optimizer predicts every level of several discrete factors (jasp-issues#4665)", {
  # Merging the factor levels used to drop the contribution of the last Strain level (D) and of Conc 1 and 2.
  # The data make D / 1 the optimum, so the solution table, the summary plot and its table all hit those levels.
  set.seed(1)
  levelData <- expand.grid(Strain = c("A", "B", "C", "D"), Conc = c("1", "2", "3"), Rep = 1:2, stringsAsFactors = FALSE)
  levelData$Yield <- 80 + c(A = -15, B = -8, C = 5, D = 18)[levelData$Strain] + c(20, 2, -22)[as.integer(levelData$Conc)] +
    round(rnorm(nrow(levelData), sd = 3), 2)
  levelData$Rep <- NULL

  options <- analysisOptions("doeAnalysis")
  options$dependentFactorial    <- "Yield"
  options$fixedFactorsFactorial <- c("Strain", "Conc")
  options$codeFactors           <- FALSE
  options$highestOrder          <- FALSE
  options$modelTerms            <- list(list(components = "Strain"), list(components = "Conc"))
  options$responsesResponseOptimizer <- list(list(
    responseOptimizerGoal       = "maximize",
    responseOptimizerImportance = 1,
    responseOptimizerLowerBound = 0,
    responseOptimizerTarget     = 0.5,
    responseOptimizerUpperBound = 1,
    responseOptimizerWeight     = 1,
    variable                    = "Yield"
  ))
  options$optimizationPlot <- TRUE

  refData <- levelData
  refData$Strain <- factor(refData$Strain)
  refData$Conc   <- factor(refData$Conc)
  refFit <- stats::lm(Yield ~ Strain + Conc, data = refData, contrasts = list(Strain = "contr.sum", Conc = "contr.sum"))
  refPredict <- function(strain, conc)
    unname(stats::predict(refFit, data.frame(Strain = factor(strain, levels(refData$Strain)), Conc = factor(conc, levels(refData$Conc)))))

  # summary plot: subplots in column-major order, row 1 composite desirability and row 2 the response
  # ($subplots, not [["subplots"]]: the plot object defines its own [[)
  plotResponses <- function(results) {
    plot <- results[["state"]][["figures"]][[results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]]][["obj"]]
    lapply(plot$subplots[c(2, 4)], function(p) stats::setNames(p[["data"]][["y"]], as.character(p[["data"]][["x"]])))
  }

  set.seed(123)
  results  <- runAnalysis("doeAnalysis", levelData, options)
  solution <- results[["results"]][["tableRoSolution"]][["data"]][[1]]
  expect_equal(c(solution[["Strain"]], solution[["Conc"]]), c("D", "1"))
  expect_equal(as.numeric(solution[["Yield_fit"]]), refPredict("D", "1"), tolerance = 1e-3)
  plotSummary <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]][[1]]
  expect_equal(as.numeric(plotSummary[["Yield fit"]]), refPredict("D", "1"), tolerance = 1e-3)
  responses <- plotResponses(results)
  expect_equal(unname(responses[[1]][c("A", "B", "C", "D")]), refPredict(c("A", "B", "C", "D"), "1"))
  expect_equal(unname(responses[[2]][c("1", "2", "3")]), refPredict("D", c("1", "2", "3")))

  # manual predictor values
  options$optimizationPlotCustomParameters      <- TRUE
  options$optimizationPlotCustomParameterValues <- list(list(value = "D", variable = "Strain"), list(value = "2", variable = "Conc"))
  set.seed(123)
  results     <- runAnalysis("doeAnalysis", levelData, options)
  plotSummary <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]][[1]]
  expect_equal(as.numeric(plotSummary[["Yield fit"]]), refPredict("D", "2"), tolerance = 1e-3)
  responses <- plotResponses(results)
  expect_equal(unname(responses[[1]][c("A", "B", "C", "D")]), refPredict(c("A", "B", "C", "D"), "2"))
  expect_equal(unname(responses[[2]][c("1", "2", "3")]), refPredict("D", c("1", "2", "3")))
})

test_that("Blocks without runs are dropped, so predictions still average over the blocks", {
  # All responses of the last block are missing. Its level used to make lm() fall back to treatment contrasts, so the
  # optimizer and the prediction table predicted at the first block instead of averaging over the blocks.
  blockData <- read.csv("datasets/doeAnalysis/fourBlocksFactorial.csv")
  blockData$Result[blockData$Blocks == max(blockData$Blocks)] <- NA

  options <- analysisOptions("doeAnalysis")
  options$dependentFactorial         <- "Result"
  options$continuousFactorsFactorial <- c("A", "B")
  options$blocksFactorial            <- "Blocks"
  options$codeFactors                <- TRUE
  options$codeFactorsMethod          <- "automatic"
  options$highestOrder               <- FALSE
  options$modelTerms                 <- list(list(components = "A"), list(components = "B"))
  options$responsesResponseOptimizer <- list(list(
    responseOptimizerGoal       = "maximize",
    responseOptimizerImportance = 1,
    responseOptimizerLowerBound = 0,
    responseOptimizerTarget     = 0.5,
    responseOptimizerUpperBound = 1,
    responseOptimizerWeight     = 1,
    variable                    = "Result"
  ))
  options$optimizationIntervals      <- TRUE
  options$optimizationIntervalsLevel <- 0.95
  set.seed(123)
  results <- runAnalysis("doeAnalysis", blockData, options)

  refData <- stats::na.omit(blockData)
  refData$Block <- factor(refData$Blocks)
  refFit <- stats::lm(Result ~ A + B + Block, data = refData, contrasts = list(Block = "contr.sum"))

  solution   <- results[["results"]][["tableRoSolution"]][["data"]][[1]]
  prediction <- results[["results"]][["tableRoPrediction"]]
  perBlock   <- data.frame(A = as.numeric(solution[["A"]]), B = as.numeric(solution[["B"]]),
                           Block = factor(levels(refData$Block), levels = levels(refData$Block)))
  expected   <- mean(stats::predict(refFit, perBlock))
  expect_equal(as.numeric(solution[["Result_fit"]]), expected, tolerance = 1e-3)
  expect_equal(as.numeric(prediction[["data"]][[1]][["fit"]]), expected)

  # the prediction interval is for a run in an average block
  notes <- vapply(prediction[["footnotes"]], function(note) note[["text"]], character(1))
  expect_true(any(grepl("the prediction interval excludes variation between blocks", notes, fixed = TRUE)))
})

test_that("Contour plot averages over the blocks and holds covariates at their mean", {
  # rsm::contour.lm averages the predictions over all factor levels (here the blocks), like the prediction table
  blockData <- read.csv("datasets/doeAnalysis/fourBlocksFactorial.csv")
  set.seed(1)
  blockData$Cov <- round(rnorm(nrow(blockData), mean = 10), 2)

  options <- analysisOptions("doeAnalysis")
  options$dependentFactorial          <- "Result"
  options$continuousFactorsFactorial  <- c("A", "B")
  options$blocksFactorial             <- "Blocks"
  options$covariates                  <- "Cov"
  options$codeFactors                 <- TRUE
  options$codeFactorsMethod           <- "automatic"
  options$highestOrder                <- FALSE
  options$modelTerms                  <- list(list(components = "A"), list(components = "B"))
  options$contourSurfacePlot          <- TRUE
  options$contourSurfacePlotType      <- "contourPlot"
  options$contourSurfacePlotVariables <- c("A", "B")
  set.seed(123)
  results  <- runAnalysis("doeAnalysis", blockData, options)
  plots    <- results[["results"]][["Result"]][["collection"]][["Result_contourSurfacePlot"]][["collection"]]
  plotData <- results[["state"]][["figures"]][[plots[[1]][["data"]]]][["obj"]][["data"]] # x = A, y = B

  refData <- blockData
  refData$Block <- factor(refData$Blocks)
  refFit  <- stats::lm(Result ~ A + B + Block + Cov, data = refData, contrasts = list(Block = "contr.sum"))
  blocks  <- factor(levels(refData$Block), levels = levels(refData$Block))
  grid    <- data.frame(point = rep(seq_len(nrow(plotData)), each = length(blocks)),
                        A = rep(plotData$x, each = length(blocks)), B = rep(plotData$y, each = length(blocks)),
                        Block = rep(blocks, nrow(plotData)), Cov = mean(blockData$Cov))
  expected <- as.vector(tapply(stats::predict(refFit, grid), grid$point, mean))
  expect_equal(plotData$z, expected)

  # the plots say which slice they show
  note <- results[["results"]][["Result"]][["collection"]][["Result_contourSurfacePlot"]][["collection"]][["Result_contourSurfacePlot_sliceNote"]][["text"]]
  expect_equal(trimws(gsub("</?p>", "", note)),
               paste0("Continuous predictors that are not on the axes of a plot are held at their mean (see \"Slice at\" in the plot). ",
                      "The prediction is averaged over the levels of the discrete factors and blocks (Block)."))
})

test_that("Contour and surface plots state the slice they show", {
  # response surface, 3 continuous factors and a discrete factor
  sliceNote <- function(options, file) {
    options$contourSurfacePlot <- TRUE
    set.seed(123)
    results <- runAnalysis("doeAnalysis", file, options)
    note <- results[["results"]][[options$dependentResponseSurface]][["collection"]][[paste0(options$dependentResponseSurface, "_contourSurfacePlot")]][["collection"]][[paste0(options$dependentResponseSurface, "_contourSurfacePlot_sliceNote")]][["text"]]
    trimws(gsub("</?p>", "", note))
  }
  held <- "Continuous predictors that are not on the axes of a plot are held at their mean (see \"Slice at\" in the plot)."
  options <- analysisOptions("doeAnalysis")
  options$designType <- "responseSurfaceDesign"
  options$dependentResponseSurface <- "Result"
  options$continuousFactorsResponseSurface <- c("A", "B", "C")
  options$codeFactors <- FALSE
  options$rsmPredefinedModel <- TRUE
  options$rsmPredefinedTerms <- "linearAndSquared"
  for (type in c("contourPlot", "surfacePlot")) {
    options$contourSurfacePlotType <- type
    for (variables in list(c("A", "B"), c("A", "B", "C")))  { # with three selected, each is off the axes in one plot
      options$contourSurfacePlotVariables <- variables
      expect_equal(sliceNote(options, "datasets/doeAnalysis/RSM3contCCD.csv"), held)
    }
  }

  # nothing is held when the plot shows both continuous factors, but the discrete factor is averaged
  options$dependentResponseSurface <- "Syruploss"
  options$continuousFactorsResponseSurface <- c("Speed", "Pressure")
  options$fixedFactorsResponseSurface <- "Nozzle"
  options$contourSurfacePlotType <- "contourPlot"
  options$contourSurfacePlotVariables <- c("Speed", "Pressure")
  expect_equal(sliceNote(options, "datasets/doeAnalysis/doe_realDataExample3.csv"),
               "The prediction is averaged over the levels of the discrete factors and blocks (Nozzle).")
})

test_that("The slice note ignores selected variables that are not in the model", {
  data <- data.frame(A = rep(c(-1, 1), 4), B = rep(c(-1, -1, 1, 1), 2), C = rep(c(-1, -1, -1, -1, 1, 1, 1, 1)), y = c(5, 7, 6, 9, 5.5, 7.4, 6.2, 8.7))
  fit  <- stats::lm(y ~ A + B, data = data)
  fit[["data"]] <- data
  # C was removed from the model: only the A-B plot is drawn, and nothing is held
  expect_identical(jaspQualityControl:::.doeContourSliceNote(fit, c("A", "B", "C")), "")
  # fewer than two plottable variables: no plots, no note
  expect_identical(jaspQualityControl:::.doeContourSliceNote(fit, c("A", "C")), "")
})

test_that("Prediction table at manual values outside the design space notes the extrapolation", {
  options <- etchOptimizerOptions(continuous = etchTerms, coded = FALSE)
  options$optimizationPlotCustomParameters      <- TRUE
  options$optimizationPlotCustomParameterValues <- list(
    list(value = 1.1, variable = "Gap"),
    list(value = 420, variable = "Pressure"),
    list(value = 150, variable = "Flow"),
    list(value = 350, variable = "Power") # design space: 275 to 325
  )
  set.seed(123)
  results    <- runAnalysis("doeAnalysis", etchDataUncoded, options)
  prediction <- results[["results"]][["plotRo"]][["collection"]][["plotRo_predictionTable"]]
  newdata    <- data.frame(Gap = 1.1, Pressure = 420, Flow = 150, Power = 350)
  expect_equal(doePredictionRow(prediction), doePredictionReference(etchFitUncoded, newdata, 0.9))
  notes <- vapply(prediction[["footnotes"]], function(note) note[["text"]], character(1))
  expect_true(any(grepl("outside the observed factor ranges", notes, fixed = TRUE)))
})

### Discrete factor with 3 levels, coded units (verified against lm) ####
# In coded units, a discrete factor with more than 2 levels must stay a factor (2 df),
# not become a numeric -1/0/1 column (1 df)

#### Factorial design, aliases ####
options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$continuousFactorsFactorial <- "Concentration"
options$fixedFactorsFactorial <- c("Membrane", "Filtration")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Concentration"),
  list(components = "Membrane"),
  list(components = "Filtration")
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/1cont2disc3levelText.csv", options)

test_that("55.1 Discrete factor with 3 levels (factorial, coded) - ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(4.26627977083333, 17.0651190833333, 4, 565.636988239056, 1.83181953949558e-19,
                                      "Model", 4.26627977083333, 17.0651190833333, 4, 565.636988239056,
                                      1.83181953949558e-19, "<unicode> Linear terms", 6.3099015, 6.3099015,
                                      1, 836.586879497579, 3.5719845881329e-17, "<unicode> <unicode> Filtration",
                                      0.0893039999999998, 0.0893039999999998, 1, 11.8402093418814,
                                      0.00273843312405768, "<unicode> <unicode> Concentration", 5.33295679166667,
                                      10.6659135833333, 2, 707.060432058383, 1.45704320902351e-18,
                                      "<unicode> <unicode> Membrane", 0.00754243421052632, 0.14330625,
                                      19, "", "", "Error", 0.00838589285714287, 0.0587012500000001,
                                      7, 1.18941805195573, 0.377292763165702, "<unicode> Lack of fit",
                                      0.00705041666666667, 0.084605, 12, "", "", "<unicode> Pure error",
                                      "", 17.2084253333333, 23, "", "", "Total"))
})

test_that("55.2 Discrete factor with 3 levels (factorial, coded) - Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 2.01933333333333, "", 2.11184257497373e-28, 0.0177276081890723,
                                      "(Intercept)", 113.908955556571, "", "B", 0.51275, 1.0255, 3.57198458813293e-17,
                                      0.0177276081890723, "Filtration", 28.9238116350107, 1, "C",
                                      0.0609999999999999, 0.122, 0.00273843312405767, 0.0177276081890723,
                                      "Concentration", 3.44096052605685, 1, "A1", 0.624291666666667,
                                      "", 5.73040409359199e-16, 0.0250706239294224, "Membrane1", 24.9013214997817,
                                      1.33333333333333, "A2", 0.299666666666667, "", 2.7687505985309e-10, 0.0250706239294224,
                                      "Membrane2", 11.9529002353621, 1.33333333333333))
})

test_that("55.3 Discrete factor with 3 levels (factorial, coded) - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("PES", "A1", "PTFE", "A2"))
})

test_that("55.4 Discrete factor with 3 levels (factorial, coded) - Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Result = 2.019 + 0.513 B + 0.061 C + 0.624 A1 + 0.3 A2"))
})

test_that("55.5 Discrete factor with 3 levels (factorial, coded) - Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.989919124877389, 0.986712622264019, 0.991672320550887,
                                      0.0868471888464234))
})

#### Response surface design, no aliases ####
options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- "Result"
options$continuousFactorsResponseSurface <- "Concentration"
options$fixedFactorsResponseSurface <- c("Membrane", "Filtration")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- FALSE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linear"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/1cont2disc3levelText.csv", options)

test_that("56.1 Discrete factor with 3 levels (response surface, coded) - ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(4.26627977083333, 17.0651190833333, 4, 565.636988239057, 1.83181953949557e-19,
                                      "Model", 4.26627977083333, 17.0651190833333, 4, 565.636988239057,
                                      1.83181953949557e-19, "<unicode> Linear terms", 0.0893040000000006,
                                      0.0893040000000006, 1, 11.8402093418815, 0.00273843312405758,
                                      "<unicode> <unicode> Concentration", 5.33295679166667, 10.6659135833333,
                                      2, 707.060432058383, 1.45704320902351e-18, "<unicode> <unicode> Membrane",
                                      6.30990150000001, 6.30990150000001, 1, 836.58687949758, 3.57198458813288e-17,
                                      "<unicode> <unicode> Filtration", 0.00754243421052632, 0.14330625,
                                      19, "", "", "Error", 0.00838589285714286, 0.05870125, 7, 1.18941805195573,
                                      0.377292763165703, "<unicode> Lack of fit", 0.00705041666666667,
                                      0.084605, 12, "", "", "<unicode> Pure error", "", 17.2084253333333,
                                      23, "", "", "Total"))
})

test_that("56.2 Discrete factor with 3 levels (response surface, coded) - Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(2.01933333333333, "", 2.1118425749737e-28, 0.0177276081890723,
                                      "(Intercept)", 113.908955556571, "", 0.0610000000000002, 0.122,
                                      0.00273843312405758, 0.0177276081890723, "Concentration", 3.44096052605687,
                                      1, 0.624291666666667, "", 5.73040409359199e-16, 0.0250706239294224,
                                      "Membrane1", 24.9013214997817, 1.33333333333333, 0.299666666666667, "", 2.76875059853089e-10,
                                      0.0250706239294224, "Membrane2", 11.9529002353621, 1.33333333333333, 0.51275,
                                      1.0255, 3.57198458813288e-17, 0.0177276081890723, "Filtration",
                                      28.9238116350107, 1))
})

test_that("56.3 Discrete factor with 3 levels (response surface, coded) - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("PES", "Membrane1", "PTFE", "Membrane2"))
})

test_that("56.4 Discrete factor with 3 levels (response surface, coded) - Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.989919124877389, 0.986712622264019, 0.991672320550887,
                                      0.0868471888464234))
})

options$codeFactors <- FALSE
set.seed(123)
resultsUncoded <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/1cont2disc3levelText.csv", options)

test_that("56.5 Discrete factor with 3 levels - coded and uncoded ANOVA and Model Summary tables are identical", {
  for (tableName in c("Result_tableAnova", "Result_tableSummary")) {
    expect_equal(results[["results"]][["Result"]][["collection"]][[tableName]][["data"]],
                 resultsUncoded[["results"]][["Result"]][["collection"]][[tableName]][["data"]])
  }
})

#### Response surface design, forward stepwise ####
options$codeFactors <- TRUE
options$stepwiseMethodResponseSurface <- "forward"
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/1cont2disc3levelText.csv", options)

test_that("56.6 Discrete factor with 3 levels (response surface, coded, forward stepwise) keeps 2 df for the factor", {
  anovaTable <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  dfs <- vapply(anovaTable, function(row) as.numeric(row[["df"]]), numeric(1))
  terms <- vapply(anovaTable, function(row) row[["terms"]], character(1))
  expect_equal(unname(dfs[grepl("Membrane", terms)]), 2)
  expect_equal(length(results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]][["data"]]), 2)
})

### Discrete factors with more than 2 levels, manual low/high ####
# The form hides the low/high fields of these factors, so their (default) -1/1 entries must be ignored. Levels are
# counted including levels without runs, as in the form: a factor with 3 levels of which 1 has no runs stays a factor.
options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$continuousFactorsFactorial <- "Concentration"
options$fixedFactorsFactorial <- c("Membrane", "Filtration")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "Concentration", lowValue = "22", highValue = "44"),
  list(predictors = "Membrane",      lowValue = "-1", highValue = "1"),
  list(predictors = "Filtration",    lowValue = "1",  highValue = "3")
)
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Concentration"),
  list(components = "Membrane"),
  list(components = "Filtration")
)

membraneDf <- function(results) {
  anovaTable <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  dfs   <- vapply(anovaTable, function(row) as.numeric(row[["df"]]), numeric(1))
  terms <- vapply(anovaTable, function(row) row[["terms"]], character(1))
  unname(dfs[grepl("Membrane", terms)])
}

set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/1cont2disc3levelText.csv", options)

test_that("57.1 Discrete factor with 3 levels (manual low/high) ignores its low/high and keeps 2 df", {
  expect_identical(results[["status"]], "complete")
  expect_equal(membraneDf(results), 2)
})

dataNoRunsPVDF <- read.csv("datasets/doeAnalysis/1cont2disc3levelText.csv")
dataNoRunsPVDF$Result[dataNoRunsPVDF$Membrane == "PVDF"] <- NA
set.seed(123)
results <- runAnalysis("doeAnalysis", dataNoRunsPVDF, options)

test_that("57.2 Discrete factor with 3 levels, one without runs (manual low/high) stays a factor with 1 df", {
  expect_identical(results[["status"]], "complete")
  expect_equal(membraneDf(results), 1)
  errorDf <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  errorDf <- as.numeric(Filter(function(row) row[["terms"]] == "Error", errorDf)[[1]][["df"]])
  expect_equal(errorDf, 12)
})

test_that("57.3 Discrete factor with 3 levels, one without runs - no effect, footnote names the level without runs", {
  coefTable <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  membraneRow <- Filter(function(row) row[["terms"]] == "Membrane1", coefTable[["data"]])[[1]]
  expect_identical(membraneRow[["effects"]], "")
  footnotes <- vapply(coefTable[["footnotes"]], function(note) note[["text"]], character(1))
  expect_true(any(grepl("left out of the model: Membrane (PVDF).", footnotes, fixed = TRUE)))
})

### Discrete Predictor Levels legend with two discrete factors of more than 2 levels, model terms not in list order ####
# Each legend row must name the level of its own coefficient (sum-to-zero contrast k belongs to level k)
legendData <- expand.grid(Material = c("aluminium", "brass", "steel"), Machine = c("lathe", "mill", "press"), replicate = 1:2,
                          stringsAsFactors = FALSE)
legendData$Result <- c(aluminium = 0, brass = 1, steel = 2)[legendData$Material] +
  c(lathe = 0, mill = 10, press = 20)[legendData$Machine] + rep(c(-0.1, 0.05, 0.1, -0.05), length.out = nrow(legendData))
legendData$replicate <- NULL

options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Result"
options$fixedFactorsFactorial <- c("Material", "Machine")
options$highestOrder <- FALSE
options$tableAlias <- FALSE
options$modelTerms <- list(
  list(components = "Machine"),
  list(components = "Material")
)

for (codeFactors in c(TRUE, FALSE)) {
  options$codeFactors <- codeFactors
  set.seed(123)
  results <- runAnalysis("doeAnalysis", legendData, options)

  test_that(paste0("57.4 Discrete Predictor Levels legend follows the coefficients (codeFactors = ", codeFactors, ")"), {
    legend <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]][["data"]]
    legendLevels <- setNames(vapply(legend, function(row) row[["factorLevel"]], character(1)),
                             vapply(legend, function(row) row[["factorName"]], character(1)))
    expect_equal(legendLevels, c(Machine1 = "lathe", Machine2 = "mill", Material1 = "aluminium", Material2 = "brass"))
    # Machine1 is the lathe deviation from the mean (0 - 10), Material1 the aluminium deviation (0 - 1)
    coefs <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
    coefs <- setNames(vapply(coefs, function(row) row[["coef"]], numeric(1)), vapply(coefs, function(row) row[["terms"]], character(1)))
    expect_equal(unname(round(coefs[c("Machine1", "Material1")])), c(-10, -1))
  })
}

# Aliased contrasts and coding-independent ANOVA (jasp-stats/INTERNAL-jasp#3377, #3178) ####

# ANOVA rows by source; sources without indentation and with ":" between the variables of an interaction
doeAnovaSources <- function(results, dep) {
  rows <- results[["results"]][[dep]][["collection"]][[paste0(dep, "_tableAnova")]][["data"]]
  data.frame(
    source = vapply(rows, function(row) gsub("^:|:$", "", gsub("[^A-Za-z0-9]+", ":", row[["terms"]])), character(1)),
    df     = vapply(rows, function(row) as.numeric(row[["df"]]), numeric(1)),
    ss     = vapply(rows, function(row) as.numeric(row[["adjss"]]), numeric(1))
  )
}
doeSummaryFootnotes <- function(results, dep) {
  table <- results[["results"]][[dep]][["collection"]][[paste0(dep, "_tableSummary")]]
  vapply(table[["footnotes"]], function(footnote) footnote[["text"]], character(1))
}

## Discrete factors with a level that only occurs at the center points ####
# Plasma etch data with the factors entered as discrete factors with levels -1, 0 and 1. Level 0 only occurs in the 4
# center runs, where all factors are 0, so the level-0 contrasts of the factors are aliased with each other. Only these
# contrasts are dropped, not the whole terms: the model is the factorial model plus one center point contrast.
etchDataDiscrete <- data.frame(lapply(etchData[etchTerms], factor), EtchRate = etchData$EtchRate)
etchTwoWayTerms  <- c(etchTerms, vapply(combn(etchTerms, 2, simplify = FALSE), paste, character(1), collapse = ":"))
etchSsOptions    <- function(ssType, ...) {
  options <- etchOptions(...)
  options$sumOfSquaresType <- ssType
  options
}

set.seed(123)
resultsEtchDiscrete      <- runAnalysis("doeAnalysis", etchDataDiscrete, etchSsOptions("type2", discrete = etchTerms, coded = FALSE))
resultsEtchDiscreteCoded <- runAnalysis("doeAnalysis", etchDataDiscrete, etchSsOptions("type2", discrete = etchTerms, coded = TRUE))
resultsEtchDiscreteIII   <- runAnalysis("doeAnalysis", etchDataDiscrete, etchSsOptions("type3", discrete = etchTerms, coded = FALSE))

test_that("58.1 Discrete factors with a shared center level keep their estimable contrasts", {
  anova     <- doeAnovaSources(resultsEtchDiscrete, "EtchRate")
  centerFit <- stats::lm(EtchRate ~ (Gap + Pressure + Flow + Power)^2 + I(Gap == 0), data = etchData)
  expect_equal(anova[["df"]][anova[["source"]] %in% c("Model", "Error")], c(11, 8))
  expect_equal(anova[["ss"]][anova[["source"]] == "Error"], sum(stats::residuals(centerFit)^2))
  # each factorial term has 1 df and the SS of a -1/+1 term in 16 factorial runs: 16 * (effect / 2)^2
  terms <- anova[match(etchTwoWayTerms, anova[["source"]]), ]
  expect_equal(terms[["df"]], rep(1, 10))
  expect_equal(terms[["ss"]], 4 * etchMinitabEffects^2)
})

test_that("58.2 Discrete factors with a shared center level - coded and uncoded ANOVA are identical", {
  expect_equal(doeAnovaSources(resultsEtchDiscreteCoded, "EtchRate"), doeAnovaSources(resultsEtchDiscrete, "EtchRate"))
})

test_that("58.3 Discrete factors with a shared center level - aliased contrasts are left out and named in footnotes", {
  coefs <- resultsEtchDiscrete[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]][["data"]]
  expect_length(coefs, 12) # intercept, 2 Gap contrasts, 1 contrast of each other main effect and interaction
  notes <- doeSummaryFootnotes(resultsEtchDiscrete, "EtchRate")
  expect_true(any(grepl("Some contrasts of the following terms are aliased", notes) & grepl("Pressure, Flow, Power", notes)))
  expect_true(any(grepl("Gap, Pressure, Flow, Power. To estimate one effect per factor, enter these factors as continuous predictors.", notes, fixed = TRUE)))
  expect_false(any(grepl("were removed", notes)))
})

test_that("58.4 Discrete factors with a shared center level - Type III sums of squares fall back to Type II with a footnote", {
  anovaFootnotes <- function(results) {
    table <- results[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableAnova"]]
    vapply(table[["footnotes"]], function(footnote) footnote[["text"]], character(1))
  }
  collection <- resultsEtchDiscreteIII[["results"]][["EtchRate"]][["collection"]]
  expect_null(collection[["EtchRate_tableAnova"]][["error"]])
  expect_equal(doeAnovaSources(resultsEtchDiscreteIII, "EtchRate"), doeAnovaSources(resultsEtchDiscrete, "EtchRate"))
  # the sums of squares footnote is followed by the note on the units of the ANOVA
  footnotes <- anovaFootnotes(resultsEtchDiscreteIII)
  expect_true(any(startsWith(footnotes, "Type II sums of squares instead of the selected Type III: Type III sums of squares are not available when some coefficients are aliased.")))
  expect_false(any(startsWith(footnotes, "Type III sums of squares.")))
  # Type II selected: the usual footnote only
  expect_true(any(startsWith(anovaFootnotes(resultsEtchDiscrete), "Type II sums of squares.")))
  expect_length(collection[["EtchRate_tableCoefficients"]][["data"]], 12)
})

## Interaction with one aliased contrast ####
# A is constant within level c of F, so only one contrast of A x F is aliased; the term keeps the other (1 df).
afData <- data.frame(
  F = rep(c("a", "b", "c"), each = 4),
  A = c(-1, 1, -1, 1, -1, 1, -1, 1, -1, -1, -1, -1),
  y = c(12.1, 15.9, 11.7, 16.4, 11.2, 14.8, 11.9, 15.1, 12.6, 13.3, 12.9, 13.1)
)

test_that("58.5 Partially aliased interaction keeps its estimable contrast", {
  options <- analysisOptions("doeAnalysis")
  options$dependentFactorial         <- "y"
  options$continuousFactorsFactorial <- "A"
  options$fixedFactorsFactorial      <- "F"
  options$codeFactors                <- FALSE
  options$codeFactorsMethod          <- "automatic"
  options$highestOrder               <- FALSE
  options$sumOfSquaresType           <- "type2"
  options$modelTerms <- list(list(components = "A"), list(components = "F"), list(components = c("A", "F")))
  set.seed(123)
  results <- runAnalysis("doeAnalysis", afData, options)
  # type II references from nested models: SS and df are the differences in residual SS and residual df
  fitRef <- function(formula) stats::lm(formula, data = afData)
  nested <- function(smaller, larger) c(df = smaller$df.residual - larger$df.residual, ss = stats::deviance(smaller) - stats::deviance(larger))
  ref <- rbind(nested(fitRef(y ~ F), fitRef(y ~ A + F)),
               nested(fitRef(y ~ A), fitRef(y ~ A + F)),
               nested(fitRef(y ~ A + F), fitRef(y ~ A * F)))
  anova <- doeAnovaSources(results, "y")
  terms <- anova[match(c("A", "F", "A:F"), anova[["source"]]), ]
  expect_equal(terms[["df"]], unname(ref[, "df"]))
  expect_equal(terms[["df"]][3], 1)
  expect_equal(terms[["ss"]], unname(ref[, "ss"]))
  notes <- doeSummaryFootnotes(results, "y")
  expect_true(any(grepl("Some contrasts of the following terms are aliased", notes)))
  expect_false(any(grepl("enter these factors as continuous predictors", notes)))
})

## ANOVA in uncoded units equals the coded one ####
# The factorial ANOVA uses the continuous predictors in coded units, whatever units the results are shown in.

test_that("59.1 Uncoded ANOVA with a continuous predictor with many values equals the coded one (jasp-stats/INTERNAL-jasp#3178)", {
  options <- analysisOptions("doeAnalysis")
  options$dependentFactorial         <- "contNormal"
  options$continuousFactorsFactorial <- "contcor1"
  options$fixedFactorsFactorial      <- "facExperim"
  options$codeFactorsMethod          <- "automatic"
  options$highestOrder               <- TRUE
  options$order                      <- 2
  anova <- lapply(c(uncoded = FALSE, coded = TRUE), function(coded) {
    options$codeFactors <- coded
    set.seed(123)
    doeAnovaSources(runAnalysis("doeAnalysis", "debug.csv", options), "contNormal")
  })
  expect_equal(anova[["uncoded"]], anova[["coded"]])
  expect_equal(anova[["uncoded"]][["df"]][anova[["uncoded"]][["source"]] %in% c("Model", "Error")], c(3, 96))
})

test_that("59.2 Uncoded ANOVA of continuous predictors with center points equals the coded one", {
  anova <- doeAnovaSources(resultsEtchUncoded, "EtchRate")
  expect_equal(anova, doeAnovaSources(resultsEtchCoded, "EtchRate"))
  expect_equal(anova[["df"]][anova[["source"]] %in% c("Model", "Error")], c(10, 9))
})

## Aliased contrasts: coefficients, predictions and the fit of the ANOVA ####

doeTable    <- function(results, dep, name) results[["results"]][[dep]][["collection"]][[paste0(dep, "_", name)]]
doeFootnotes <- function(table) vapply(table[["footnotes"]], function(footnote) footnote[["text"]], character(1))
doeTestOptions <- function(dependent, continuous, discrete, terms, coded = FALSE, ssType = "type2") {
  options <- analysisOptions("doeAnalysis")
  options$dependentFactorial         <- dependent
  options$continuousFactorsFactorial <- continuous
  options$fixedFactorsFactorial      <- discrete
  options$codeFactors                <- coded
  options$codeFactorsMethod          <- "automatic"
  options$highestOrder               <- FALSE
  options$sumOfSquaresType           <- ssType
  options$modelTerms                 <- lapply(terms, function(x) list(components = x))
  options
}
afTerms <- list("A", "F", c("A", "F"))

test_that("60.1 Coefficients that depend on the order of the factor levels are not shown", {
  # A x F with one aliased contrast: each coefficient changes when the levels of F are reordered (e.g. A 1.7 vs 2.125)
  for (levelOrder in list(c("a", "b", "c"), c("b", "a", "c"))) {
    data <- transform(afData, F = factor(F, levels = levelOrder))
    set.seed(123)
    results   <- runAnalysis("doeAnalysis", data, doeTestOptions("y", "A", "F", afTerms))
    coefTable <- doeTable(results, "y", "tableCoefficients")
    expect_true(all(is.na(doeTableColumn(coefTable, "coef"))), label = paste(levelOrder, collapse = ""))
    expect_true(all(is.na(doeTableColumn(coefTable, "effects"))))
    expect_true(any(grepl("Values left empty depend on which aliased contrasts are left out", doeFootnotes(coefTable), fixed = TRUE)))
    equation <- doeTable(results, "y", "tableEquation")
    expect_length(equation[["data"]], 0)
    expect_true(any(grepl("the coefficients of the equation are not unique", doeFootnotes(equation), fixed = TRUE)))
  }
  # Interaction-only specifications are now rejected, even if individual coefficients were previously estimable.
  data <- data.frame(A = c(0, 2, 2, 0, 0, 2, 2, 0), F = c("a", "a", "b", "c", "a", "a", "b", "c"), y = c(10, 12, 15, 17, 10.3, 11.8, 15.1, 16.6))
  set.seed(123)
  results <- runAnalysis("doeAnalysis", data, doeTestOptions("y", "A", "F", list(c("A", "F"))))
  expect_match(doeTable(results, "y", "tableSummary")[["error"]][["errorMessage"]], "omits lower-order terms")
})

test_that("60.2 Partial aliasing with Type I sums of squares", {
  set.seed(123)
  results <- runAnalysis("doeAnalysis", etchDataDiscrete, etchSsOptions("type1", discrete = etchTerms, coded = FALSE))
  anova   <- doeAnovaSources(results, "EtchRate")
  ref     <- stats::anova(stats::lm(EtchRate ~ (Gap + Pressure + Flow + Power)^2, data = etchDataDiscrete))
  terms   <- anova[match(etchTwoWayTerms, anova[["source"]]), ]
  expect_equal(terms[["ss"]], ref[["Sum Sq"]][1:10])
  expect_equal(terms[["df"]], ref[["Df"]][1:10])
  expect_equal(anova[["df"]][anova[["source"]] %in% c("Model", "Error")], c(11, 8))
})

test_that("60.3 Interaction-only models are rejected in both display units", {
  data <- data.frame(A = c(0, 2, 2, 0), F = c("a", "a", "b", "c"), y = c(10, 12, 15, 17))
  for (coded in c(FALSE, TRUE)) {
    results <- runAnalysis("doeAnalysis", data, doeTestOptions("y", "A", "F", list(c("A", "F")), coded = coded, ssType = "type1"))
    expect_match(doeTable(results, "y", "tableSummary")[["error"]][["errorMessage"]], "omits lower-order terms")
    expect_length(doeTable(results, "y", "tableAnova")[["data"]], 0)
  }
})

test_that("60.4 An interaction missing one main effect gives an explanatory error", {
  results <- runAnalysis("doeAnalysis", etchDataUncoded, doeTestOptions("EtchRate", c("Gap", "Power"), character(0), list("Gap", c("Gap", "Power")), ssType = "type3"))
  expect_match(doeTable(results, "EtchRate", "tableSummary")[["error"]][["errorMessage"]], "omits lower-order terms: Power", fixed = TRUE)
  expect_length(doeTable(results, "EtchRate", "tableAnova")[["data"]], 0)
})

test_that("60.5 Changing units cannot expose a different aliased interaction-only fit", {
  data <- data.frame(A = c(0, 2, 2, 0, 0, 2, 2, 0), F = c("a", "a", "b", "c", "a", "a", "b", "c"), y = c(10, 12, 15, 17, 10.3, 11.8, 15.1, 16.6))
  for (coded in c(FALSE, TRUE)) {
    results <- runAnalysis("doeAnalysis", data, doeTestOptions("y", "A", "F", list(c("A", "F")), coded = coded))
    expect_match(doeTable(results, "y", "tableSummary")[["error"]][["errorMessage"]], "omits lower-order terms")
    expect_length(doeTable(results, "y", "tableCoefficients")[["data"]], 0)
  }
})

test_that("60.28 Type III sums of squares fall back to Type II for a partially aliased interaction, in coded and uncoded units", {
  # only one contrast of A x F is aliased (see 58.5); the result is the Type II table, with the footnote
  for (coded in c(FALSE, TRUE)) {
    set.seed(123)
    type3 <- runAnalysis("doeAnalysis", afData, doeTestOptions("y", "A", "F", afTerms, coded = coded, ssType = "type3"))
    set.seed(123)
    type2 <- runAnalysis("doeAnalysis", afData, doeTestOptions("y", "A", "F", afTerms, coded = coded, ssType = "type2"))
    expect_null(doeTable(type3, "y", "tableAnova")[["error"]])
    expect_equal(doeAnovaSources(type3, "y"), doeAnovaSources(type2, "y"))
    expect_true(any(startsWith(doeFootnotes(doeTable(type3, "y", "tableAnova")), "Type II sums of squares instead of the selected Type III")))
    expect_false(any(grepl("instead of the selected", doeFootnotes(doeTable(type2, "y", "tableAnova")))))
  }
})

test_that("60.6 Saturated model: sequential sums of squares are labelled Type I, also with aliasing and Type III", {
  etchFour  <- c(as.list(etchTerms), combn(etchTerms, 2, simplify = FALSE), combn(etchTerms, 3, simplify = FALSE), list(etchTerms))
  set.seed(123)
  saturated <- runAnalysis("doeAnalysis", etchData[1:16, ], doeTestOptions("EtchRate", etchTerms, character(0), etchFour, ssType = "type3"))
  expect_true(any(startsWith(doeFootnotes(doeTable(saturated, "EtchRate", "tableAnova")), "Type I (sequential) sums of squares, whatever type is selected")))
  set.seed(123)
  aliased <- runAnalysis("doeAnalysis", afData[c(1, 2, 5, 6, 9), ], doeTestOptions("y", "A", "F", afTerms, ssType = "type3"))
  expect_null(doeTable(aliased, "y", "tableAnova")[["error"]]) # no Type III error: no type but Type I is shown anyway
  expect_true(any(startsWith(doeFootnotes(doeTable(aliased, "y", "tableAnova")), "Type I (sequential) sums of squares, whatever type is selected")))
})

test_that("60.7 Fully aliased terms are removed with a footnote", {
  # half fraction: C = A x B
  data   <- data.frame(A = rep(c(-1, 1, -1, 1), 2), B = rep(c(-1, -1, 1, 1), 2), y = c(5, 7, 6, 9, 5.5, 7.4, 6.2, 8.7))
  data$C <- data$A * data$B
  set.seed(123)
  results <- runAnalysis("doeAnalysis", data, doeTestOptions("y", c("A", "B", "C"), character(0), list("A", "B", "C", c("A", "B"))))
  expect_true(any(grepl("^The following aliased terms were removed; their effects are assumed to be zero: A[^,]+B \\(aliased with C\\)[.]$",
                        doeSummaryFootnotes(results, "y"))))
  expect_false("A:B" %in% doeAnovaSources(results, "y")[["source"]])

  # factors in real units: the partner is still only C (the uncoded columns are also combinations of the intercept and main effects)
  real <- transform(data, A = 15 + 5 * A, B = 150 + 50 * B, C = 6 + C)
  set.seed(123)
  results <- runAnalysis("doeAnalysis", real, doeTestOptions("y", c("A", "B", "C"), character(0), list("A", "B", "C", c("A", "B"))))
  expect_true(any(grepl("zero: A[^,]+B \\(aliased with C\\)[.]$", doeSummaryFootnotes(results, "y"))))

  # a squared term of a two-level factor is aliased with the intercept
  twoLevel <- lm(y ~ A + I(A^2), data = data.frame(A = c(-1, 1, -1, 1), y = c(1, 3, 1.2, 2.9)))
  expect_identical(jaspQualityControl:::.doeAliasedWith(twoLevel, "I(A^2)"), "the intercept")

  # 2^(4-1) with D = A x B x C and all two-factor interactions: three of them are aliased with another
  fraction   <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1))
  fraction$D <- fraction$A * fraction$B * fraction$C
  fraction$y <- c(8.9, 12.1, 9.7, 14.2, 7.4, 10.6, 9.1, 15.0)
  twoFactor  <- combn(c("A", "B", "C", "D"), 2, simplify = FALSE)
  set.seed(123)
  results <- runAnalysis("doeAnalysis", fraction, doeTestOptions("y", c("A", "B", "C", "D"), character(0), c(as.list(c("A", "B", "C", "D")), twoFactor)))
  expect_true(any(grepl("their effects are assumed to be zero: B[^,]+C \\(aliased with A[^,]+D\\), B[^,]+D \\(aliased with A[^,]+C\\), C[^,]+D \\(aliased with A[^,]+B\\)[.]$",
                        doeSummaryFootnotes(results, "y"))))
})

## Response optimizer and predictions with aliased contrasts ####
etchAliasedOptimizerOptions <- function(terms = etchTerms, manual = NULL) {
  options <- etchSsOptions("type2", discrete = terms, coded = FALSE)
  options$modelTerms <- lapply(c(as.list(terms), combn(terms, 2, simplify = FALSE)), function(x) list(components = x))
  options$responsesResponseOptimizer <- list(list(responseOptimizerGoal = "target", responseOptimizerImportance = 1, responseOptimizerLowerBound = 0,
                                                  responseOptimizerTarget = 700, responseOptimizerUpperBound = 1100, responseOptimizerWeight = 1,
                                                  variable = "EtchRate"))
  options$responseOptimizerManualBounds <- TRUE
  options$responseOptimizerManualTarget <- TRUE
  options$optimizationIntervals         <- TRUE
  if (!is.null(manual)) {
    options$optimizationPlotCustomParameters      <- TRUE
    options$optimizationPlotCustomParameterValues <- lapply(names(manual), function(v) list(value = manual[[v]], variable = v))
  }
  options
}
etchRunSettings <- unique(apply(etchDataDiscrete[etchTerms], 1, paste, collapse = "/"))

test_that("60.8 Response optimizer only considers settings with a unique prediction", {
  # most combinations of the -1/0/1 levels were never run and have no unique prediction; their predictions also
  # change with the order of the model terms
  solutions <- lapply(list(etchTerms, rev(etchTerms)), function(terms) {
    set.seed(123)
    results  <- runAnalysis("doeAnalysis", etchDataDiscrete, etchAliasedOptimizerOptions(terms))
    solution <- results[["results"]][["tableRoSolution"]]
    expect_true(any(grepl("These settings are left out", doeFootnotes(solution), fixed = TRUE)))
    row <- solution[["data"]][[1]]
    list(setting = paste(unlist(row[etchTerms]), collapse = "/"), fit = row[["EtchRate_fit"]])
  })
  expect_true(solutions[[1]][["setting"]] %in% etchRunSettings)
  expect_equal(solutions[[1]], solutions[[2]], tolerance = 1e-3)
})

test_that("60.9 Prediction table leaves out the response at a setting without a unique prediction", {
  manual <- list(Gap = "1", Pressure = "0", Flow = "1", Power = "0") # never run
  set.seed(123)
  results    <- runAnalysis("doeAnalysis", etchDataDiscrete, etchAliasedOptimizerOptions(manual = manual))
  prediction <- results[["results"]][["plotRo"]][["collection"]][["plotRo_predictionTable"]]
  expect_true(is.na(doeTableColumn(prediction, "fit")))
  expect_true(any(grepl("the data cannot estimate the response at these settings", doeFootnotes(prediction), fixed = TRUE)))
})

test_that("60.10 Contour plot with aliased contrasts in its slice gives an error", {
  set.seed(5)
  data   <- data.frame(F = rep(c("a", "b", "c"), each = 4), A = c(-1, -1, -1, -1, -1, 1, -1, 1, -1, 1, -1, 1), B = rep(c(-1, -1, 1, 1), 3))
  data$y <- round(10 + data$A + data$B + stats::rnorm(12, 0, 0.3), 2)
  options <- doeTestOptions("y", c("A", "B"), "F", list("A", "B", "F", c("A", "F")))
  options$contourSurfacePlot          <- TRUE
  options$contourSurfacePlotVariables <- c("A", "B")
  set.seed(123)
  results <- runAnalysis("doeAnalysis", data, options)
  plots   <- results[["results"]][["y"]][["collection"]][["y_contourSurfacePlot"]][["collection"]]
  expect_match(plots[[1]][["error"]][["errorMessage"]], "some contrasts of the model are aliased")
})

test_that("60.11 ANOVA identifies coded tests in both coefficient displays", {
  for (coded in c(FALSE, TRUE)) {
    results <- runAnalysis("doeAnalysis", etchDataUncoded, etchOptions(continuous = etchTerms, coded = coded))
    expect_true(any(grepl("ANOVA tests use coded units.", doeFootnotes(doeTable(results, "EtchRate", "tableAnova")), fixed = TRUE)))
  }
})

test_that("60.12 Coded and uncoded fits are compared as models, not by their fit to the response", {
  # a response exactly linear in Gap fits Gap + Gap:Power and its coded version equally well (same rank and RSS), but
  # the two are different models
  data <- transform(etchDataUncoded, EtchRate = 500 + 300 * Gap)
  fitU <- stats::lm(EtchRate ~ Gap + Gap:Power, data = data)
  fitC <- stats::lm(EtchRate ~ Gap + Gap:Power, data = etchData)
  expect_equal(fitU$rank, fitC$rank)
  expect_false(jaspQualityControl:::.doeSameColumnSpace(stats::model.matrix(fitU), stats::model.matrix(fitC)))
  expect_true(jaspQualityControl:::.doeSameColumnSpace(stats::model.matrix(stats::lm(EtchRate ~ Gap * Power, data = data)),
                                                       stats::model.matrix(stats::lm(EtchRate ~ Gap * Power, data = etchData))))
})

test_that("60.13 Estimability does not depend on the units of the predictors", {
  # A is constant within level c of F: the response at A = +1 and F = c has no unique prediction, at A = -1 it has
  for (unit in c(1, 1e6)) {
    data <- transform(afData, A = A * unit, F = factor(F))
    contrasts(data[["F"]]) <- "contr.sum"
    fit  <- stats::lm(y ~ A * F, data = data)
    rows <- stats::model.matrix(stats::delete.response(stats::terms(fit)),
                                data.frame(A = c(1, -1) * unit, F = factor("c", levels = levels(data[["F"]]))),
                                contrasts.arg = fit[["contrasts"]])
    expect_equal(unname(jaspQualityControl:::.doeEstimable(fit, rows)), c(FALSE, TRUE), label = paste("unit", unit))
  }
})

test_that("60.14 Optimizer falls back to a start point with a unique prediction", {
  # A is constant (-1) within level c of F, so at F = c only A = -1 has a unique prediction. All desirabilities are 0
  # (predictions below the lower bound), so the search stays at its first start point A = +1, which has none.
  data <- transform(afData, F = factor(F))
  contrasts(data[["F"]]) <- "contr.sum"
  models <- list(fits = list(y = stats::lm(y ~ A * F, data = data)), dataset = data, blocks = "", covariates = "")
  roOptionsDf <- data.frame(variable = "y", responseOptimizerGoal = "maximize", responseOptimizerLowerBound = 20,
                            responseOptimizerTarget = 25, responseOptimizerUpperBound = 30, responseOptimizerWeight = 1,
                            responseOptimizerImportance = 1)
  startPoints <- matrix(c(1, -1), ncol = 1, dimnames = list(NULL, "A"))
  result <- jaspQualityControl:::.doeOptimizeContinuous(startPoints, lower = c(A = -1), upper = c(A = 1), continuousPredictors = "A",
                                                        discretePredictors = "F", currentDiscreteLevels = factor("c", levels = levels(data[["F"]])),
                                                        models = models, dependent = "y", roOptionsDf = roOptionsDf, responseScale = c(y = 1))
  expect_equal(unname(result[["par"]]), -1)
  expect_equal(result[["value"]], 0)
})

test_that("60.15 Response optimizer shows an error when no setting has a unique prediction averaged over the blocks", {
  # hard-to-change factor A, held constant within blocks: a block contrast is aliased with A, so averaged over the
  # blocks no setting of A has a unique prediction
  data <- data.frame(Block = factor(rep(1:4, each = 4)), A = rep(c(-1, 1), each = 8), B = rep(c(-1, 1), 8))
  data$y <- c(10.2, 12.1, 9.8, 12.4, 10.9, 12.6, 10.4, 13.1, 14.8, 18.9, 15.3, 19.2, 14.1, 18.4, 15.0, 19.6)
  options <- doeTestOptions("y", c("A", "B"), character(0), list("A", "B", c("A", "B")))
  options$blocksFactorial <- "Block"
  options$responsesResponseOptimizer <- list(list(responseOptimizerGoal = "maximize", responseOptimizerImportance = 1, responseOptimizerLowerBound = 0,
                                                  responseOptimizerTarget = 0.5, responseOptimizerUpperBound = 1, responseOptimizerWeight = 1,
                                                  variable = "y"))
  options$optimizationIntervals <- TRUE
  set.seed(123)
  results <- runAnalysis("doeAnalysis", data, options)
  expect_identical(results[["status"]], "complete")
  notEstimable <- "The response optimizer cannot be used with this model"
  expect_match(results[["results"]][["tableRoSolution"]][["error"]][["errorMessage"]], notEstimable)
  expect_match(results[["results"]][["tableRoPrediction"]][["error"]][["errorMessage"]], notEstimable)
  expect_match(results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["error"]][["errorMessage"]], notEstimable)
  expect_length(doeTable(results, "y", "tableAnova")[["data"]], 11) # the analysis itself is unaffected
})

test_that("60.16 Effect plots without any unique effect show an error", {
  options <- etchSsOptions("type2", discrete = etchTerms, coded = FALSE)
  options$plotPareto        <- TRUE
  options$normalEffectsPlot <- TRUE
  set.seed(123)
  results    <- runAnalysis("doeAnalysis", etchDataDiscrete, options)
  collection <- results[["results"]][["EtchRate"]][["collection"]]
  expect_match(collection[["EtchRate_plotPareto"]][["error"]][["errorMessage"]], "No effects to plot")
  expect_match(collection[["EtchRate_normalEffectsPlot"]][["error"]][["errorMessage"]], "No effects to plot")
})

test_that("60.17 Effect plots show an error when only a covariate has a unique estimate", {
  # the covariate keeps a unique estimate, but it is left out of the effect plots, so no effect is left to plot
  data     <- etchDataDiscrete
  set.seed(7)
  data$Cov <- round(stats::rnorm(nrow(data)), 2)
  options <- etchSsOptions("type2", discrete = etchTerms, coded = FALSE)
  options$covariates        <- "Cov"
  options$plotPareto        <- TRUE
  options$normalEffectsPlot <- TRUE
  set.seed(123)
  results    <- runAnalysis("doeAnalysis", data, options)
  collection <- results[["results"]][["EtchRate"]][["collection"]]
  expect_match(collection[["EtchRate_plotPareto"]][["error"]][["errorMessage"]], "No effects to plot")
  expect_match(collection[["EtchRate_normalEffectsPlot"]][["error"]][["errorMessage"]], "No effects to plot")
})

# factor A held constant within blocks (as in 60.15): the optimizer finds no setting with a unique prediction
blockedAData   <- data.frame(Block = factor(rep(1:4, each = 4)), A = rep(c(-1, 1), each = 8), B = rep(c(-1, 1), 8))
blockedAData$y <- c(10.2, 12.1, 9.8, 12.4, 10.9, 12.6, 10.4, 13.1, 14.8, 18.9, 15.3, 19.2, 14.1, 18.4, 15.0, 19.6)
blockedAOptions <- function() {
  options <- doeTestOptions("y", c("A", "B"), character(0), list("A", "B", c("A", "B")))
  options$blocksFactorial <- "Block"
  options$responsesResponseOptimizer <- list(list(responseOptimizerGoal = "maximize", responseOptimizerImportance = 1, responseOptimizerLowerBound = 0,
                                                  responseOptimizerTarget = 0.5, responseOptimizerUpperBound = 1, responseOptimizerWeight = 1,
                                                  variable = "y"))
  options
}

test_that("60.18 Response optimizer without a solution keeps the settings table and shows no unchecked solution table", {
  options <- blockedAOptions()
  options$optimizationSolutionTable <- FALSE
  set.seed(123)
  results <- runAnalysis("doeAnalysis", blockedAData, options)
  expect_null(results[["results"]][["tableRoSolution"]])
  expect_null(results[["results"]][["tableRoSettings"]])

  options$optimizationSolutionTable <- TRUE
  set.seed(123)
  results <- runAnalysis("doeAnalysis", blockedAData, options)
  expect_length(results[["results"]][["tableRoSettings"]][["data"]], 1)
  expect_match(results[["results"]][["tableRoSolution"]][["error"]][["errorMessage"]], "The response optimizer cannot be used with this model")
})

test_that("60.19 Optimization plot with manual settings that have a unique prediction, although the optimizer found none", {
  # averaged over the blocks, the prediction is unique at A = 0 (the mean of A over the blocks), not at A = -1 or 1
  options <- blockedAOptions()
  options$optimizationPlot                      <- TRUE
  options$optimizationPlotCustomParameters      <- TRUE
  options$optimizationPlotCustomParameterValues <- list(list(variable = "A", value = "0"), list(variable = "B", value = "1"))
  options$optimizationIntervals                 <- TRUE
  set.seed(123)
  results <- runAnalysis("doeAnalysis", blockedAData, options)
  expect_match(results[["results"]][["tableRoPrediction"]][["error"]][["errorMessage"]], "The response optimizer cannot be used with this model")
  collection <- results[["results"]][["plotRo"]][["collection"]]
  expect_identical(collection[["plotRo_plot"]][["status"]], "complete")
  # reference: the same model without the A column, which is aliased with the blocks
  reference <- mean(stats::predict(stats::lm(y ~ Block + B + A:B, data = blockedAData),
                                   newdata = data.frame(Block = factor(1:4), A = 0, B = 1)))
  expect_equal(collection[["plotRo_predictionTable"]][["data"]][[1]][["fit"]], reference)
  # the reference is 15.7875 up to float noise, i.e. on a rounding boundary: round(reference, 3) is 15.787 or 15.788 depending on the platform
  expect_equal(collection[["plotRo_table"]][["data"]][[1]][["y fit"]], reference, tolerance = 1e-4)
})

test_that("60.20 Saturated model with aliased coefficients: Type III shows the sequential sums of squares of Type I", {
  # afData runs of 60.6: 5 runs, rank 5 (A is constant within level c of F, so one contrast of A x F is aliased)
  data      <- afData[c(1, 2, 5, 6, 9), ]
  resultsOf <- function(ssType) {
    set.seed(123)
    runAnalysis("doeAnalysis", data, doeTestOptions("y", "A", "F", afTerms, ssType = ssType))
  }
  results3 <- resultsOf("type3")
  expect_equal(doeTable(results3, "y", "tableAnova")[["data"]], doeTable(resultsOf("type1"), "y", "tableAnova")[["data"]])
  # sequential SS and df of the terms, from an independent fit
  reference <- suppressWarnings(stats::anova(stats::lm(y ~ A + F + A:F, data = data))) # warns about the perfect fit
  anova     <- doeAnovaSources(results3, "y")
  terms     <- anova[match(c("A", "F", "A:F"), anova[["source"]]), ]
  expect_equal(terms[["df"]], unname(reference[c("A", "F", "A:F"), "Df"]))
  expect_equal(terms[["ss"]], unname(reference[c("A", "F", "A:F"), "Sum Sq"]))
})


## Saturated designs: effect plots with Lenth's pseudo standard error ####

### Saturated 2^2 design ####
options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Response"
options$continuousFactorsFactorial <- c("Fac1", "Fac2")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$normalEffectsPlot <- TRUE
options$plotPareto <- TRUE
options$modelTerms <- list(
  list(components = "Fac1"),
  list(components = "Fac2"),
  list(components = c("Fac1", "Fac2"))
)
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExampleSaturated.csv", options)

test_that("61.1 Saturated design - Pareto Chart of Effects matches", {
  plot <- results[["results"]][["Response"]][["collection"]][["Response_plotPareto"]]
  expect_equal(plot[["title"]], "Pareto Chart of Effects (Lenth screening, \u03b1 = .05)")
  testPlot <- results[["state"]][["figures"]][[plot[["data"]]]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "pareto-chart-of-effects61")
})

test_that("61.2 Saturated design - Normal Plot of Effects matches", {
  plot <- results[["results"]][["Response"]][["collection"]][["Response_normalEffectsPlot"]]
  expect_equal(plot[["title"]], "Normal Plot of Effects (Lenth screening, \u03b1 = .05)")
  testPlot <- results[["state"]][["figures"]][[plot[["data"]]]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "normal-plot-of-effects61")
})

test_that("61.3 Saturated design - effects and Lenth's margin of error", {
  # effects 3.5, -6.5, -4.5: PSE = 1.5 * median(|effects|) = 6.75 (no effect exceeds 2.5 * s0), ME = t(0.975, 3 / 3) * PSE
  plotName <- results[["results"]][["Response"]][["collection"]][["Response_plotPareto"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  expect_equal(testPlot[["data"]][["t"]], c(3.5, 4.5, 6.5))
  expect_equal(ggplot2::layer_data(testPlot, 2)[["yintercept"]], qt(0.975, 1) * 6.75)
})

test_that("61.4 Saturated design - ANOVA table results match", {
  # SS of each term = n * effect^2 / 4 = effect^2 (3.5, -6.5, -4.5); no error df
  table <- results[["results"]][["Response"]][["collection"]][["Response_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(24.9166666666667, 74.75, 3, "", "", "Model", 27.25, 54.5, 2, "", "",
                                      "<unicode> Linear terms", 12.25, 12.25, 1, "", "", "<unicode> <unicode> Fac1",
                                      42.25, 42.25, 1, "", "", "<unicode> <unicode> Fac2", 20.25, 20.25, 1, "", "",
                                      "<unicode> Interaction terms", 20.25, 20.25, 1, "", "",
                                      "<unicode> <unicode> Fac1<unicode><unicode><unicode>Fac2", 0, 0, 0, "", "",
                                      "Error", "", 74.75, 3, "", "", "Total"))
})

test_that("61.5 Saturated design - Coded Coefficients table results match", {
  table <- results[["results"]][["Response"]][["collection"]][["Response_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 8.75, "", "", "", "(Intercept)", "", "", "A", 1.75, 3.5, "", "",
                                      "Fac1", "", 1, "B", -3.25, -6.5, "", "", "Fac2", "", 1, "AB", -2.25, -4.5,
                                      "", "", "Fac1<unicode>Fac2", "", 1))
})

### Unreplicated 2^4 design (Montgomery, 2017, Example 6.2, filtration rate) ####
options <- analysisOptions("doeAnalysis")
options$dependentFactorial <- "Rate"
options$continuousFactorsFactorial <- c("A", "B", "C", "D")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableAlias <- TRUE
options$highestOrder <- TRUE
options$order <- 4
options$normalEffectsPlot <- TRUE
options$plotPareto <- TRUE
options$modelTerms <- lapply(unlist(lapply(1:4, function(k) combn(c("A", "B", "C", "D"), k, simplify = FALSE)), recursive = FALSE),
                             function(x) list(components = x))
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_filtrationRate.csv", options)

test_that("62.1 Unreplicated 2^4 design - Lenth's margin of error and significant effects match Montgomery", {
  # Montgomery (2017), Section 6.5: PSE = 2.625, ME = t(0.975, 15 / 3) * PSE = 6.75; A, C, D, AC and AD are significant
  plotName <- results[["results"]][["Rate"]][["collection"]][["Rate_plotPareto"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  expect_equal(ggplot2::layer_data(testPlot, 2)[["yintercept"]], qt(0.975, 5) * 2.625)

  plotName <- results[["results"]][["Rate"]][["collection"]][["Rate_normalEffectsPlot"]][["data"]]
  plotData <- results[["state"]][["figures"]][[plotName]][["obj"]][["data"]]
  expect_setequal(plotData[["fac"]][plotData[["significant"]] == "S"], c("A", "C", "D", "AC", "AD"))
  expect_equal(plotData[["value"]][match(c("A", "C", "D", "AC", "AD"), plotData[["fac"]])],
               c(21.625, 9.875, 14.625, -18.125, 16.625))
})

test_that("62.2 Unreplicated 2^4 design - normal plot ranks effects by value", {
  plotName <- results[["results"]][["Rate"]][["collection"]][["Rate_normalEffectsPlot"]][["data"]]
  plotData <- results[["state"]][["figures"]][[plotName]][["obj"]][["data"]]
  expect_equal(plotData[["percentile"]], (rank(plotData[["value"]]) - 0.3) / (15 + 0.4))
  expect_equal(plotData[["fac"]][which.max(plotData[["percentile"]])], "A")
  expect_equal(plotData[["fac"]][which.min(plotData[["percentile"]])], "AC")
})

test_that("62.3 Unreplicated 2^4 design - same effects and margin of error in uncoded units", {
  filtrationData <- read.csv("datasets/doeAnalysis/doe_filtrationRate.csv")
  filtrationData <- transform(filtrationData, A = 10 + 5 * A, B = 200 + 50 * B) # uncoded units: A in 5/15, B in 150/250
  options$codeFactors <- FALSE
  results <- runAnalysis("doeAnalysis", filtrationData, options)
  plotName <- results[["results"]][["Rate"]][["collection"]][["Rate_plotPareto"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  expect_equal(ggplot2::layer_data(testPlot, 2)[["yintercept"]], qt(0.975, 5) * 2.625)
  expect_equal(sort(testPlot[["data"]][["t"]], decreasing = TRUE)[1:5], c(21.625, 18.125, 16.625, 14.625, 9.875))
})

test_that("62.4 Lenth's pseudo standard error follows Lenth (1989)", {
  # s0 = 1.5 * median(|effects|) = 4.5; the 7 effects below 2.5 * s0 = 11.25 have median 2, so PSE = 3; 9 effects -> 3 df
  lenth <- jaspQualityControl:::.doeLenthMarginOfError(c(1, -2, 3, 4, -20, 30, 2, -3, 1))
  expect_equal(lenth[["pse"]], 3)
  expect_equal(lenth[["df"]], 3)
  expect_equal(lenth[["me"]], qt(0.975, 3) * 3)
  # strict inequality in the trimming step: s0 = 1.5, so 3.75 (= 2.5 * s0) is left out and PSE = 1.5 * median(0.5, 1),
  # while 3.7 is kept and PSE = 1.5 * median(0.5, 1, 3.7)
  expect_equal(jaspQualityControl:::.doeLenthMarginOfError(c(0.5, 1, 3.75))[["pse"]], 1.125)
  expect_equal(jaspQualityControl:::.doeLenthMarginOfError(c(0.5, 1, 3.7))[["pse"]], 1.5)
  expect_null(jaspQualityControl:::.doeLenthMarginOfError(c(0, 0, 0, 5)))
  expect_null(jaspQualityControl:::.doeLenthMarginOfError(c(1e-15, -1e-15, 2e-15, 10), zeroTolerance = 1e-12))
  expect_equal(jaspQualityControl:::.doeLenthMarginOfError(c(1e-15, -1e-15, 2e-15, 10))[["pse"]], 1.5e-15)
  expect_null(jaspQualityControl:::.doeLenthMarginOfError(numeric(0)))
})

saturatedPlotErrors <- function(data, options, dependent) {
  options$plotPareto <- TRUE
  options$normalEffectsPlot <- TRUE
  set.seed(123)
  results <- runAnalysis("doeAnalysis", data, options)
  collection <- results[["results"]][[dependent]][["collection"]]
  vapply(paste0(dependent, c("_plotPareto", "_normalEffectsPlot")),
         function(plot) collection[[plot]][["error"]][["errorMessage"]], character(1), USE.NAMES = FALSE)
}

saturatedFactorialOptions <- function(dependent, continuous = NULL, fixed = NULL, terms, codeFactors = TRUE) {
  options <- analysisOptions("doeAnalysis")
  options$dependentFactorial <- dependent
  if (!is.null(continuous))
    options$continuousFactorsFactorial <- continuous
  if (!is.null(fixed))
    options$fixedFactorsFactorial <- fixed
  options$codeFactors <- codeFactors
  options$codeFactorsMethod <- "automatic"
  options$highestOrder <- FALSE
  options$modelTerms <- lapply(terms, function(x) list(components = x))
  options
}

test_that("62.5 Saturated model with a discrete factor of more than two levels gives a plot error (no Lenth's method)", {
  # Minitab draws no effect plots for saturated general full factorial models
  errors <- saturatedPlotErrors(data.frame(F = c("a", "b", "c"), y = c(1, 4, 2)),
                                saturatedFactorialOptions("y", fixed = "F", terms = list("F")), "y")
  expect_identical(errors, rep("The model is saturated (no error degrees of freedom). Lenth's method for assessing its effects applies to two-level factorial terms only, but the model has squared terms or terms of discrete factors with more than two levels.", 2))
})

test_that("62.6 Saturated full quadratic response surface model gives a plot error (no Lenth's method)", {
  # Minitab draws no effect plots for saturated response surface models
  options <- analysisOptions("doeAnalysis")
  options$designType <- "responseSurfaceDesign"
  options$dependentResponseSurface <- "y"
  options$continuousFactorsResponseSurface <- c("A", "B")
  options$codeFactors <- TRUE
  options$codeFactorsMethod <- "automatic"
  options$rsmPredefinedModel <- TRUE
  options$rsmPredefinedTerms <- "fullQuadratic"
  options$modelTerms <- NULL
  errors <- saturatedPlotErrors(data.frame(A = c(-1, 0, 1, -1, 0, -1), B = c(-1, -1, -1, 0, 0, 1), y = c(1, 4, 2, 7, 5, 9)), options, "y")
  expect_identical(errors, rep("The model is saturated (no error degrees of freedom). Lenth's method for assessing its effects applies to two-level factorial terms only, but the model has squared terms or terms of discrete factors with more than two levels.", 2))
})

test_that("62.7 Saturated non-orthogonal designs do not use Lenth's method", {
  options <- saturatedFactorialOptions("y", c("A", "B"), terms = list("A", "B"))
  errors <- saturatedPlotErrors(data.frame(A = c(-1, 1, -1), B = c(-1, -1, 1), y = c(3, 7, 4)), options, "y")
  expect_identical(errors, rep("Lenth's method requires orthogonal two-level effects with equal precision.", 2))
})

test_that("62.8 Saturated interaction-only models are rejected before effect plots", {
  options <- saturatedFactorialOptions("y", c("A", "B"), terms = list(c("A", "B")), codeFactors = FALSE)
  options$plotPareto <- TRUE
  options$normalEffectsPlot <- TRUE
  results <- runAnalysis("doeAnalysis", data.frame(A = c(1, 2), B = c(3, 5), y = c(1, 4)), options)
  expect_match(doeTable(results, "y", "tableSummary")[["error"]][["errorMessage"]], "omits lower-order terms")
  expect_identical(doeTable(results, "y", "plotPareto")[["status"]], "error")
  expect_identical(doeTable(results, "y", "normalEffectsPlot")[["status"]], "error")
})

test_that("62.9 Saturated model with only one nonzero effect gives a plot error (PSE = 0)", {
  data <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1))
  data$y <- 10 + 5 * data$A # all effects but A are 0 (up to rounding)
  terms <- unlist(lapply(1:3, function(k) combn(c("A", "B", "C"), k, simplify = FALSE)), recursive = FALSE)
  errors <- saturatedPlotErrors(data, saturatedFactorialOptions("y", c("A", "B", "C"), terms = terms), "y")
  expect_identical(errors, rep("The model is saturated (no error degrees of freedom) and Lenth's pseudo standard error of its effects is zero, so the effects cannot be assessed.", 2))
})

test_that("62.10 Effect plots without effects to plot give an error instead of failing", {
  # no coefficient of this model on the data of test 58.5 has a unique value, so nothing is plotted (aliasing error of #547)
  for (codeFactors in c(TRUE, FALSE)) {
    options <- saturatedFactorialOptions("y", "A", "F", terms = list("A", "F", c("A", "F")), codeFactors = codeFactors)
    expect_identical(saturatedPlotErrors(afData, options, "y"),
                     rep("No effects to plot: some contrasts of the model are aliased, so no effect has a unique estimate.", 2))
  }
})

test_that("62.11 Lenth's method with one very large effect", {
  # effects 1e9, 1, ..., 6: s0 = 6, the 6 effects below 15 have median 3.5, so PSE = 5.25 (not rounding error)
  data <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1))
  data$y <- with(data, (1e9 * A + 1 * B + 2 * C + 3 * A * B + 4 * A * C + 5 * B * C + 6 * A * B * C) / 2)
  terms <- unlist(lapply(1:3, function(k) combn(c("A", "B", "C"), k, simplify = FALSE)), recursive = FALSE)
  options <- saturatedFactorialOptions("y", c("A", "B", "C"), terms = terms)
  options$plotPareto <- TRUE
  set.seed(123)
  results <- runAnalysis("doeAnalysis", data, options)
  plotName <- results[["results"]][["y"]][["collection"]][["y_plotPareto"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  expect_equal(ggplot2::layer_data(testPlot, 2)[["yintercept"]], qt(0.975, 7 / 3) * 5.25, tolerance = 1e-6)
})

test_that("62.12 Lenth's margin of error label keeps significant digits for small effects", {
  # effects 1e-4, ..., 7e-4: s0 = 6e-4, no effect above 2.5 * s0, so PSE = 6e-4 and ME = t(0.975, 7 / 3) * 6e-4 = 0.002258
  data <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1))
  data$y <- with(data, 10 + 1e-4 * (A + 2 * B + 3 * C + 4 * A * B + 5 * A * C + 6 * B * C + 7 * A * B * C) / 2)
  terms <- unlist(lapply(1:3, function(k) combn(c("A", "B", "C"), k, simplify = FALSE)), recursive = FALSE)
  options <- saturatedFactorialOptions("y", c("A", "B", "C"), terms = terms)
  options$plotPareto <- TRUE
  set.seed(123)
  results <- runAnalysis("doeAnalysis", data, options)
  plotName <- results[["results"]][["y"]][["collection"]][["y_plotPareto"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  expect_equal(ggplot2::layer_data(testPlot, 2)[["yintercept"]], qt(0.975, 7 / 3) * 6e-4, tolerance = 1e-6)
  expect_identical(ggplot2::layer_data(testPlot, 3)[["label"]], "ME = 0.002258")
})

test_that("62.13 Lenth's method leaves out blocks and covariates", {
  # Montgomery's 2^4 with ABCD confounded with the blocks, or as a covariate (orthogonal to all terms): the 14 effects
  # up to the three-way interactions are as in 62.1. s0 = 1.5 * 2.875; the 10 effects below 2.5 * s0 have median 2.125,
  # so PSE = 3.1875 with 14 / 3 df
  filtrationData       <- read.csv("datasets/doeAnalysis/doe_filtrationRate.csv")
  filtrationData$Block <- ifelse(with(filtrationData, A * B * C * D) > 0, "I", "II")
  filtrationData$Cov   <- with(filtrationData, A * B * C * D)
  terms <- unlist(lapply(1:3, function(k) combn(c("A", "B", "C", "D"), k, simplify = FALSE)), recursive = FALSE)
  for (nuisance in c("block", "covariate")) {
    options <- saturatedFactorialOptions("Rate", c("A", "B", "C", "D"), terms = terms)
    if (nuisance == "block") options$blocksFactorial <- "Block" else options$covariates <- "Cov"
    options$plotPareto        <- TRUE
    options$normalEffectsPlot <- TRUE
    set.seed(123)
    results    <- runAnalysis("doeAnalysis", filtrationData, options)
    collection <- results[["results"]][["Rate"]][["collection"]]
    pareto     <- results[["state"]][["figures"]][[collection[["Rate_plotPareto"]][["data"]]]][["obj"]]
    normal     <- results[["state"]][["figures"]][[collection[["Rate_normalEffectsPlot"]][["data"]]]][["obj"]]
    expect_equal(nrow(pareto[["data"]]), 14)
    expect_equal(ggplot2::layer_data(pareto, 2)[["yintercept"]], qt(0.975, 14 / 3) * 3.1875)
    expect_setequal(normal[["data"]][["fac"]][normal[["data"]][["significant"]] == "S"], c("A", "C", "D", "AC", "AD"))
  }
})

test_that("62.14 Effect plots of a model without effect terms give an error", {
  # forward selection enters no term, so only the intercept is left (and nothing is aliased)
  data    <- data.frame(A = rep(c(-1, 1), 4), B = rep(c(-1, -1, 1, 1), 2), y = c(10.1, 9.9, 10.0, 10.2, 9.8, 10.1, 10.0, 9.9))
  options <- saturatedFactorialOptions("y", c("A", "B"), terms = list("A", "B"))
  options$stepwiseMethodFactorial <- "forward"
  expect_identical(saturatedPlotErrors(data, options, "y"), rep("There are no effects to plot.", 2))
})

test_that("62.15 Saturated model without unique effects: the effect plots are titled as plots of effects", {
  # the data of 62.10 with one run per setting: saturated (5 runs, rank 5), and as A is constant within level c of F,
  # no effect has a unique value
  data <- data.frame(F = c("a", "a", "b", "b", "c"), A = c(-1, 1, -1, 1, -1), y = c(12.1, 15.9, 11.2, 14.8, 12.6))
  for (codeFactors in c(TRUE, FALSE)) {
    options <- saturatedFactorialOptions("y", "A", "F", terms = list("A", "F", c("A", "F")), codeFactors = codeFactors)
    options$plotPareto        <- TRUE
    options$normalEffectsPlot <- TRUE
    set.seed(123)
    results    <- runAnalysis("doeAnalysis", data, options)
    collection <- results[["results"]][["y"]][["collection"]]
    expect_identical(collection[["y_plotPareto"]][["title"]], "Pareto Chart of Effects (Lenth screening, \u03b1 = .05)")
    expect_identical(collection[["y_normalEffectsPlot"]][["title"]], "Normal Plot of Effects (Lenth screening, \u03b1 = .05)")
    expect_match(collection[["y_plotPareto"]][["error"]][["errorMessage"]], "No effects to plot")
  }
})

test_that("62.16 Effect plots label the terms with decoded names when alias names are off", {
  # JASP decodes plot text only after the layout is made, so encoded names would take up the room of their encoded length
  options <- saturatedFactorialOptions("Rate", c("A", "B", "C", "D"),
                                       terms = unlist(lapply(1:4, function(k) combn(c("A", "B", "C", "D"), k, simplify = FALSE)), recursive = FALSE))
  options$tableAlias        <- FALSE
  options$plotPareto        <- TRUE
  options$normalEffectsPlot <- TRUE
  set.seed(123)
  results    <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_filtrationRate.csv", options)
  collection <- results[["results"]][["Rate"]][["collection"]]
  for (plotName in c("Rate_plotPareto", "Rate_normalEffectsPlot")) {
    labels <- results[["state"]][["figures"]][[collection[[plotName]][["data"]]]][["obj"]][["data"]][["fac"]]
    expect_true(all(c("A", "A✻C", "A✻B✻C✻D") %in% labels))
    expect_false(any(grepl("JASPColumn", labels)))
  }
})

test_that("62.17 Normal plot of effects draws its reference line only within the percent limits", {
  # pnorm() is exactly 1 far in the right tail, which the probit scale drew as a line along the top of the panel:
  # saturated (effects up to 21.6, PSE = 2.625) and with t-values (order 2, t up to 8.55)
  filtrationTerms <- unlist(lapply(1:4, function(k) combn(c("A", "B", "C", "D"), k, simplify = FALSE)), recursive = FALSE)
  for (order in c(4, 2)) {
    options <- saturatedFactorialOptions("Rate", c("A", "B", "C", "D"), terms = filtrationTerms[lengths(filtrationTerms) <= order])
    options$normalEffectsPlot <- TRUE
    set.seed(123)
    results  <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_filtrationRate.csv", options)
    plotName <- results[["results"]][["Rate"]][["collection"]][["Rate_normalEffectsPlot"]][["data"]]
    line     <- ggplot2::layer_data(results[["state"]][["figures"]][[plotName]][["obj"]], 1)
    expect_equal(line[["y"]], stats::qnorm(c(0.0001, 0.9999))) # probit scale: the line ends at the percent limits
  }
})

# Response optimizer search (jasp-stats/INTERNAL-jasp#3388, #3389): the search starts from the design points. It used to stop at
# the first run with desirability 0 when no design point reaches the bounds, and it could stop short of the optimum at a kink of
# the desirability function.
optimizerSettings <- function(goal, importance, lower, target, upper, weight, variable) {
  list(responseOptimizerGoal = goal, responseOptimizerImportance = importance, responseOptimizerLowerBound = lower,
       responseOptimizerTarget = target, responseOptimizerUpperBound = upper, responseOptimizerWeight = weight, variable = variable)
}

optimizerRun <- function(file, options, responses) {
  options$responseOptimizerManualBounds <- TRUE
  options$responseOptimizerManualTarget <- TRUE
  options$responsesResponseOptimizer <- responses
  set.seed(123)
  results  <- runAnalysis("doeAnalysis", file, options)
  solution <- results[["results"]][["tableRoSolution"]]
  list(solution = solution[["data"]][[1]], footnotes = vapply(solution[["footnotes"]], function(f) f[["text"]], ""))
}

strengthOptimizerOptions <- function() {
  options <- doeTestOptions("Strength", c("InjPress", "InjTemp"), "Material", list("Material", "InjTemp", "InjPress"))
  options$codeFactors <- FALSE
  options
}

responseSurfaceOptimizerOptions <- function() {
  options <- analysisOptions("doeAnalysis")
  options$designType <- "responseSurfaceDesign"
  options$dependentResponseSurface <- c("Syruploss", "Cost")
  options$fixedFactorsResponseSurface <- "Nozzle"
  options$continuousFactorsResponseSurface <- c("Speed", "Pressure")
  options$codeFactors <- FALSE
  options$squaredTermsCoded <- TRUE
  options$codeFactorsMethod <- "automatic"
  options$rsmPredefinedModel <- TRUE
  options$rsmPredefinedTerms <- "linearAndSquared"
  options
}

test_that("60.21 Response optimizer finds acceptable settings between the design points", {
  # none of the 8 design points has a Strength within [29.5, 30.5] (fits 21.5 to 37.8)
  run <- optimizerRun("datasets/doeAnalysis/doe_realDataExample1.csv", strengthOptimizerOptions(),
                      list(optimizerSettings("target", 1, 29.5, 30, 30.5, 1, "Strength")))
  expect_gt(run$solution[["desi"]], 0.9)
  expect_equal(run$solution[["Strength_fit"]], 30, tolerance = 0.5 / 30)
  expect_false(any(grepl("No acceptable setting was found", run$footnotes, fixed = TRUE)))
})

test_that("60.22 Response optimizer finds acceptable settings between the design points with two responses", {
  # the grid maximum is 0.16, no design point has a composite desirability above 0
  run <- optimizerRun("datasets/doeAnalysis/doe_realDataExample3.csv", responseSurfaceOptimizerOptions(),
                      list(optimizerSettings("minimize", 1, 0, -67, -1.508, 1, "Syruploss"),
                           optimizerSettings("maximize", 1, 103.1, 172, 200, 1, "Cost")))
  expect_gt(run$solution[["desi"]], 0.15)
})

test_that("60.23 Response optimizer reaches the optimum at the kink of a target desirability", {
  # the grid maximum is 0.9325 and a derivative-free search reaches 0.9338, L-BFGS-B alone stops at 0.9297
  run <- optimizerRun("datasets/doeAnalysis/doe_realDataExample3.csv", responseSurfaceOptimizerOptions(),
                      list(optimizerSettings("minimize", 1, 0, -67, 50, 1, "Syruploss"),
                           optimizerSettings("target", 3, 50, 100, 150, 2, "Cost")))
  expect_gt(run$solution[["desi"]], 0.933)
})

test_that("60.24 Response optimizer notes that narrow feasible regions may be missed", {
  run <- optimizerRun("datasets/doeAnalysis/doe_realDataExample1.csv", strengthOptimizerOptions(),
                      list(optimizerSettings("target", 1, 200, 200.5, 201, 1, "Strength")))
  expect_equal(run$solution[["desi"]], 0)
  expect_true("No acceptable setting was found. Very narrow feasible regions may be missed by the numerical search." %in% run$footnotes)
})

test_that("60.25 Distance of predictions from the acceptable interval", {
  distance <- jaspQualityControl:::.doeOptimizerDistanceToBounds
  settings <- data.frame(variable = c("a", "b", "c"), responseOptimizerGoal = c("maximize", "minimize", "target"),
                         responseOptimizerLowerBound = c(10, NA, 10), responseOptimizerTarget = c(20, 5, 15),
                         responseOptimizerUpperBound = c(NA, 8, 20), responseOptimizerWeight = 1, responseOptimizerImportance = 1)
  scale <- c(a = 10, b = 10, c = 10)
  # inside the intervals, shrunk by 1% of the response range (0.1) at each used bound: distance 0
  expect_equal(distance(c(a = 15, b = 6, c = 15), settings, scale), 0)
  # a bound itself is not enough (the desirability is 0 there), it lies within the margin
  expect_equal(distance(c(a = 10, b = 6, c = 15), settings, scale), (0.1 / 10)^2)
  # squared gaps in units of the response range: a below 10.1, b above 7.9, c below 10.1
  expect_equal(distance(c(a = 5, b = 9, c = 5), settings, scale), ((10.1 - 5) / 10)^2 + ((9 - 7.9) / 10)^2 + ((10.1 - 5) / 10)^2)
  # the margin is a fraction of the response range: smaller, and none at all
  expect_equal(distance(c(a = 10, b = 6, c = 15), settings, scale, margin = 0.001), (0.01 / 10)^2)
  expect_equal(distance(c(a = 10, b = 6, c = 15), settings, scale, margin = 0), 0)
})

# y = x and z = x^2 fitted exactly on x = 0, 0.5, 1. y should be at least 0.9 (maximize) and z at most zUpper (minimize), so
# the acceptable settings are 0.9 < x < sqrt(zUpper) (composite desirability 0 at the ends)
narrowRegionOptimum <- function(zUpper, yLower = 0.9) {
  x <- c(0, 0.5, 1)
  data <- data.frame(x = x, y = x, z = x^2)
  models <- list(fits = list(y = stats::lm(y ~ x, data = data), z = stats::lm(z ~ x + I(x^2), data = data)),
                 dataset = data, blocks = "", covariates = "")
  roOptionsDf <- data.frame(variable = c("y", "z"), responseOptimizerGoal = c("maximize", "minimize"),
                            responseOptimizerLowerBound = c(yLower, NA), responseOptimizerTarget = c(1, 0),
                            responseOptimizerUpperBound = c(NA, zUpper), responseOptimizerWeight = 1, responseOptimizerImportance = 1)
  jaspQualityControl:::.doeOptimizeContinuous(matrix(x, ncol = 1, dimnames = list(NULL, "x")), lower = c(x = 0), upper = c(x = 1),
                                              continuousPredictors = "x", discretePredictors = "", currentDiscreteLevels = NULL,
                                              models = models, dependent = c("y", "z"), roOptionsDf = roOptionsDf,
                                              responseScale = c(y = 1, z = 1))
}

test_that("60.26 Response optimizer finds an acceptable region narrower than the feasibility margin", {
  # the region 0.9 < x < 0.9001 is narrower than 1% of the response range, which the search first keeps from the bounds
  result <- narrowRegionOptimum(zUpper = 0.9001^2)
  expect_lt(result[["value"]], 0) # the value is the negative composite desirability
  expect_gt(unname(result[["par"]]), 0.9)
  expect_lt(unname(result[["par"]]), 0.9001)
})

test_that("60.27 Response optimizer gives up promptly when no setting is acceptable", {
  # y >= 0.95 needs x > 0.95, z <= 0.8 needs x < 0.894: the retries with smaller margins end without a result
  elapsed <- system.time(result <- narrowRegionOptimum(zUpper = 0.8, yLower = 0.95))[["elapsed"]]
  expect_equal(result[["value"]], 0)
  expect_lt(elapsed, 10)
})



## VIF per coefficient (INTERNAL-jasp#3390, #3355) ####
# The VIF of a coefficient is 1 / (1 - R^2) of its model-matrix column on the other estimated columns, i.e. the diagonal of
# the inverse correlation matrix of those columns (independent reference below). It was empty when some coefficients were
# aliased and repeated the generalized VIF of the term on each of its coefficients.

vifReference <- function(fit) {
  isEstimated <- !is.na(stats::coef(fit)) & names(stats::coef(fit)) != "(Intercept)"
  vif <- rep(NA_real_, length(stats::coef(fit)))
  vif[isEstimated] <- diag(solve(stats::cor(stats::model.matrix(fit)[, isEstimated, drop = FALSE])))
  vif
}

test_that("63.1 VIF is one value per coefficient: multi-level factor, squared term and aliased column", {
  set.seed(1)
  toy <- data.frame(F = factor(rep(c("a", "b", "c"), 8)), X = rep(c(-1, 0, 1), each = 8), Z = rep(c(-1, 1), 12) + rnorm(24, sd = 0.3))
  contrasts(toy$F) <- "contr.sum"
  toy$y <- rnorm(24)
  fit <- stats::lm(y ~ F + X + I(X^2) + Z, data = toy)
  vif <- jaspQualityControl:::.getVIF(fit)
  expect_equal(vif, vifReference(fit))
  expect_true(is.na(vif[1])) # intercept
  expect_true(all(vif[-1] >= 1))
  expect_false(anyDuplicated(vif[-1]) > 0) # no generalized VIF repeated on the coefficients of F
  expect_equal(vif[names(stats::coef(fit)) == "I(X^2)"], 1 / (1 - summary(stats::lm(I(X^2) ~ F + X + Z, data = toy))$r.squared))

  toy$Zalias <- toy$X + toy$Z # aliased with X and Z: its coefficient is NA and it is left out of the VIF
  fitAliased <- stats::lm(y ~ X + Z + Zalias, data = toy)
  vifAliased <- jaspQualityControl:::.getVIF(fitAliased)
  expect_true(is.na(stats::coef(fitAliased)[["Zalias"]]))
  expect_true(is.na(vifAliased[4]))
  expect_equal(vifAliased[2:3], vifReference(fitAliased)[2:3])
  expect_equal(unname(vifAliased[2:3]), unname(jaspQualityControl:::.getVIF(stats::lm(y ~ X + Z, data = toy))[2:3]))

  # which of X, Z and Zalias lm() leaves out depends on the column order: the VIF of the coefficients in the alias relation
  # (not unique) changes with it, the VIF of a unique coefficient (W) does not
  toy$W <- rnorm(24)
  fitA <- stats::lm(y ~ X + Z + Zalias + W, data = toy)
  fitB <- stats::lm(y ~ Zalias + X + Z + W, data = toy)
  expect_equal(unname(jaspQualityControl:::.doeEstimableCoefficients(fitA)), c(TRUE, FALSE, FALSE, FALSE, TRUE))
  expect_equal(unname(jaspQualityControl:::.doeEstimableCoefficients(fitB)), c(TRUE, FALSE, FALSE, FALSE, TRUE))
  vifA <- jaspQualityControl:::.getVIF(fitA)
  vifB <- jaspQualityControl:::.getVIF(fitB)
  expect_equal(vifA[5], vifB[5])
  expect_gt(abs(vifA[2] - vifB[3]), 1e-3) # X
})

test_that("63.2 VIF is not available with a single column", {
  toy <- data.frame(x = c(1, 2, 3, 4, 6), y = c(1, 3, 2, 5, 4))
  expect_true(all(is.na(jaspQualityControl:::.getVIF(stats::lm(y ~ x, data = toy)))))
  expect_true(all(is.na(jaspQualityControl:::.getVIF(stats::lm(y ~ 1, data = toy)))))
})

# etch data with discrete -1/0/1 factors (the center points are the 0 level): interactions are partly aliased. Like the other
# values of the table, the VIF of a coefficient that is not unique depends on which aliased column lm() leaves out, so it is
# not shown; the VIF of a unique coefficient does not depend on it (INTERNAL-jasp#3390).
etchAliasedFootnotes <- function(table) vapply(table[["footnotes"]], function(note) note[["text"]], character(1))

# (a) only Gap is discrete and interacts with Pressure: Gap2:Pressure = (Gap1:Pressure - Pressure) / 2 on the runs, so
# Pressure and the Gap interaction are not unique, while Gap, Flow and Power are
etchPartiallyAliased <- function(labels) {
  data <- etchData
  data[["Gap"]] <- unname(labels[as.character(data[["Gap"]])])
  options <- etchOptions(continuous = c("Pressure", "Flow", "Power"), discrete = "Gap", coded = FALSE)
  options$modelTerms <- list(list(components = "Gap"), list(components = "Pressure"), list(components = "Flow"),
                             list(components = "Power"), list(components = c("Gap", "Pressure")))
  set.seed(123)
  results <- runAnalysis("doeAnalysis", data, options)
  table   <- results[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]]
  data[["Gap"]] <- factor(data[["Gap"]])
  contrasts(data[["Gap"]]) <- "contr.sum"
  list(table = table, fit = stats::lm(EtchRate ~ Gap + Pressure + Flow + Power + Gap:Pressure, data = data))
}

test_that("63.3 VIF is shown for unique coefficients only when some coefficients are aliased", {
  for (labels in list(c("-1" = "-1", "0" = "0", "1" = "1"), c("-1" = "b", "0" = "a", "1" = "c"))) {
    partial <- etchPartiallyAliased(labels)
    fit     <- partial[["fit"]]
    isUnique <- unname(jaspQualityControl:::.doeEstimableCoefficients(fit))[!is.na(stats::coef(fit))]
    expect_true(anyNA(stats::coef(fit)))
    expect_equal(sum(!isUnique), 2) # Pressure and one Gap:Pressure column
    vif <- doeTableColumn(partial[["table"]], "vif")
    expect_length(vif, length(isUnique))
    expect_equal(is.na(vif), c(TRUE, !isUnique[-1])) # intercept and the coefficients that are not unique are empty
    expect_equal(vif[isUnique & !is.na(vif)], vifReference(fit)[!is.na(stats::coef(fit))][isUnique & !is.na(vif)])
    expect_true("VIF is calculated without the aliased coefficients." %in% etchAliasedFootnotes(partial[["table"]]))
  }
  # the VIF of Flow and Power does not depend on how the levels of Gap are labelled
  vifs  <- lapply(list(c("-1" = "-1", "0" = "0", "1" = "1"), c("-1" = "b", "0" = "a", "1" = "c")), function(labels) {
    table <- etchPartiallyAliased(labels)[["table"]]
    doeTableColumn(table, "vif")[doeTableTerms(table) %in% c("Flow", "Power")]
  })
  expect_equal(vifs[[1]], vifs[[2]])
  expect_false(anyNA(vifs[[1]]))
})

# (b) all four factors discrete with all two-way interactions: no coefficient is unique, so the VIF column is empty
etchDataAliased <- etchData
etchDataAliased[etchTerms] <- lapply(etchDataAliased[etchTerms], function(x) as.character(x))
set.seed(123)
resultsEtchAliased <- runAnalysis("doeAnalysis", etchDataAliased, etchOptions(discrete = etchTerms, coded = FALSE))
tableEtchAliased   <- resultsEtchAliased[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]]

test_that("63.4 VIF column is empty when no coefficient has a unique estimate", {
  expect_true(all(is.na(doeTableColumn(tableEtchAliased, "vif"))))
  expect_true(all(is.na(doeTableColumn(tableEtchAliased, "coef"))[-1]))
  footnotes <- etchAliasedFootnotes(tableEtchAliased)
  expect_true(any(startsWith(footnotes, "Some contrasts of the model are aliased. Values left empty")))
  expect_false(any(grepl("VIF is", footnotes, fixed = TRUE)))
})

test_that("63.5 VIF of the coded 2^4 design with center points matches the inverse correlation matrix", {
  vif <- etchTableColumn(resultsEtchCoded, "vif")
  expect_equal(vif, unname(vifReference(etchFitCoded)[-1]))
})
