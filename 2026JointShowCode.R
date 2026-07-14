library(plyr)
library(tidyverse)
library(janitor)
#library(forstringr)
library(tidyr)
library(dplyr)
library(gtools)
library(stringr)
library(scales)
library(openxlsx)
library(writexl)
library(fuzzyjoin)


data <- read_csv("2026JointShow.csv")
varspens <- read_csv("varspens2025.csv") #|>
  #str_squish()
rarevarslist = list("Pink Eyed White", "Buff", "Platinum", "Quicksilver","Mink", "Ivory", "Lilac", "Capped", "Essex", "Roan/Striped roan", "Russian Dove", "Russian Buff", "Argente Creme", "Burmese", "Golden Himalayan", "Cream Agouti", "British Blue Agouti", "Lilac Agouti", "Pearl", "Platinum Agouti", "Self rex", "Shaded rex")

colnames(data) <- str_replace_all(colnames(data), fixed("Details_"), "Details")
colnames(data) <- str_replace_all(colnames(data), fixed("AddRat"), "RatName")
data <- rename(data, AddRat = RatName2)

dataout <- gather(data, key=Qs, value=values, RatName_RatNameincludingPrefixAndAsYouWouldLikeItWrittenOnCritiquesprizeCards:RatName20_VarietiesDetailsEligibleForNFRSNoviceClass)
dataout <- (separate(dataout,Qs, into=c('var','A')))
dataout <- spread(dataout, A, values)
dataout <- dataout |>
  unite("Class",VarietiesDetailsClassAOV:VarietiesDetailsClassShaded, sep = "", na.rm=TRUE)

dataoutfinal <- dataout |>  filter(!is.na(RatNameincludingPrefixAndAsYouWouldLikeItWrittenOnCritiquesprizeCards))

cleandata <- dataoutfinal[-1] |>
#  str_squish() #|>
  dplyr::rename("Junior" = AreYouAJuniorExhibitorunder16,
                "Member" = AreYouANERSMember,
                "StudName" = DoYouHaveAnNFRSStudName,
                "Hire tanks" = NumberOfHireTanksRequested,
                "Sale tanks" = NumberOfPurchaseTanksRequested,
                "Lids" = NumberOfPurchaseLidsRequested,
                "Rat name"= RatNameincludingPrefixAndAsYouWouldLikeItWrittenOnCritiquesprizeCards,
                "Novice" = VarietiesDetailsEligibleForNFRSNoviceClass,
                "Varieties details" = VarietiesDetailsAdditionalVarietyDetails,
                "Section" = VarietiesDetailsSection) |>
  mutate(Junior = case_when((`Junior` == 'Yes') ~ 'Yes',
                             .default=""))

varsdata <- cleandata[c(1,4,5,16,17,27,26,20:25)] |>
  filter(VarietiesEntry == "Yes") |>
  mutate(Age = ifelse(Age == '8 to 14 weeks', 'Kitten', 'Adult')) |>
  left_join(varspens, by=c('Age', 'Section', 'Class')) |>
  mutate(Pen = case_when((Section=='Provisional Standard')~00,
                         (Section=='Guide Standard' & Age=='Adult') ~ 121,
                         (Section=='Guide Standard' & Age=='Kitten') ~ 122,
                         .default=as.numeric(Pen))) |>
  mutate(Novice = case_when((Novice == 'Yes') ~ 'Yes',
                            .default=""))

nersvars <- varsdata |>
  filter(VarietiesDetailsVarietiesShow == "Both" | VarietiesDetailsVarietiesShow == "NERS only") |>
  arrange(`Rat name`) |>
  arrange(VarietiesDetailsVarietiesShow) |>
  arrange(Class) |>
  arrange(Pen) |>
  group_by(Pen) |>
  dplyr::mutate(No = row_number())
  
nersvars$No <- sprintf("%02d", nersvars$No)

nersvars <- nersvars |>  
  mutate(Penfinal = case_when((Pen==0)~"PS",
                         .default=as.character(Pen))) |>
  unite(NERSVarsPen, c(Penfinal,No),sep="", remove=FALSE)

nfrsvars <- varsdata |>
  filter(VarietiesDetailsVarietiesShow == "Both" | VarietiesDetailsVarietiesShow == "NFRS only") |>
  arrange(`Rat name`) |>
  arrange(VarietiesDetailsVarietiesShow) |>
  arrange(Class) |>
  arrange(Pen) |>
  group_by(Pen) |>
  dplyr::mutate(No = row_number())

nfrsvars$No <- sprintf("%02d", nfrsvars$No)

nfrsvars <- nfrsvars |>  
  mutate(Penfinal = case_when((Pen==0)~"PS",
                              .default=as.character(Pen))) |>
  unite(NFRSVarsPen, c(Penfinal,No),sep="", remove=FALSE)

########
  
petsdata <- cleandata[c(1,4,5,16,17,18,19,20,21,27)] |>
  filter(`PetsEntry`=="Yes") |>
  mutate(Age = recode(Age, '14 weeks to 6 months'='U6 months', '8 to 14 weeks'="U6 months")) |>
  mutate(Class = case_when((Age == 'U6 months' & Sex == 'Buck') ~ 'P1',
                           (Age == '6 to 12 months' & Sex == 'Buck') ~ 'P2',
                           (Age == '12 to 18 months' & Sex == 'Buck') ~ 'P3',
                           (Age == '18 months +' & Sex == 'Buck') ~ 'P4',
                           (Age == 'U6 months' & Sex == 'Doe') ~ 'P5',
                           (Age == '6 to 12 months' & Sex == 'Doe') ~ 'P6',
                           (Age == '12 to 18 months' & Sex == 'Doe') ~ 'P7',
                           (Age == '18 months +' & Sex == 'Doe') ~ 'P8')) |>
  mutate('Breeder owned' = case_when((`StudName` == 'Yes') ~ 'Yes',
                                     .default="")) |>
  mutate('Rescue' = case_when((Origin == 'Rescue') ~ 'Yes',
                              .default="")) |>
  left_join(nersvars[,c('Rat name','Pen', 'NERSVarsPen')]) |>
  left_join(nfrsvars[,c('Rat name','Pen', 'NFRSVarsPen')]) |>
  arrange(Pen) |>
  arrange(Class) |>
  group_by(Class) |>
  dplyr::mutate(No = row_number())

petsdata$No <- sprintf("%02d", petsdata$No)
petsdata <- petsdata |>
  unite(PetsPen, c(Class,No),sep="", remove=FALSE)


nersvarsfinal <- nersvars[c(15,1,8,13,11,10,9,4,12,2)]|>
  left_join(petsdata[,c('Rat name','PetsPen')])

nersvarssteward <- nersvarsfinal[c(1,4,5,6,7,8,9,10,11)]

nersstud <- subset(nersvarsfinal, Sex=="Buck" & Age=="Adult", select=NERSVarsPen) |>
  dplyr::rename(Stud = NERSVarsPen)
nersjrvars <- subset(nersvarsfinal, Junior=="Yes", select=NERSVarsPen) |>
  dplyr::rename(Jr = NERSVarsPen)
nersnovice <- subset(nersvarsfinal, Novice=="Yes", select=NERSVarsPen) |>
  dplyr::rename(Novice=NERSVarsPen)
nersrare <- subset(nersvarsfinal, Class %in% rarevarslist, select=NERSVarsPen) |>
  dplyr::rename(Rare=NERSVarsPen)

nfrsvarsfinal <- nfrsvars[c(15,1,8,13,11,10,9,4,12,2)]|>
  left_join(petsdata[,c('Rat name','PetsPen')])

nfrsvarssteward <- nfrsvarsfinal[c(1,4,5,6,7,8,9,10,11)]

nfrsstud <- subset(nfrsvarsfinal, Sex=="Buck" & Age=="Adult", select=NFRSVarsPen) |>
  dplyr::rename(Stud = NFRSVarsPen)
nfrsjrvars <- subset(nfrsvarsfinal, Junior=="Yes", select=NFRSVarsPen) |>
  dplyr::rename(Jr = NFRSVarsPen)
nfrsnovice <- subset(nfrsvarsfinal, Novice=="Yes", select=NFRSVarsPen) |>
  dplyr::rename(Novice=NFRSVarsPen)
nfrsrare <- subset(nfrsvarsfinal, Class %in% rarevarslist, select=NFRSVarsPen) |>
  dplyr::rename(Rare=NFRSVarsPen)

#CHECK FOR ANY WITH NO ENTRIES AND REMOVE FROM RBIND.FILL#
nersvarslists <- plyr::rbind.fill(nersstud,nersrare,nersjrvars,nersnovice)
nfrsvarslists <- plyr::rbind.fill(nfrsstud,nfrsrare,nfrsjrvars,nfrsnovice)

petsfinal <- petsdata[c(11,1,8,9,4,10,14,13,2,16,17)]

petssteward <- petsfinal[c(1, 4, 5, 6, 7, 8, 9, 10,11)]

rescue <- subset(petsfinal, Rescue=="Yes", select=PetsPen) |>
  dplyr::rename(Rescue=PetsPen)
jrpets <- subset(petsfinal, Junior=="Yes", select=PetsPen) |>
  dplyr::rename(Jr=PetsPen)
breederowned <- subset(petsfinal, `Breeder owned` == "Yes", select=PetsPen) |>
  dplyr::rename(BreederOwned = PetsPen)

#CHECK FOR ANY WITH NO ENTRIES AND REMOVE#
petslists <- plyr::rbind.fill(breederowned,rescue, jrpets)

allrats <- cleandata |>
  left_join(nersvars[,c('Rat name','NERSVarsPen')]) |>
  left_join(nfrsvars[,c('Rat name', 'NFRSVarsPen')]) |>
  left_join(petsdata[,c('Rat name', 'PetsPen')])

allratsfinal <- allrats[c(1,20,27,21,16,28,29)] |>
  arrange(`ExhibitorName`)

receipts <- split(allratsfinal, allratsfinal$ExhibitorName)


petpeople <- petsfinal[2]
varspeople <- varsfinal[2]

allpeople <- varspeople |>
  rbind(petpeople) |>
  count(`ExhibitorName`) |>
  left_join(cleandata[,c('ExhibitorName', 'Member')]) |>
  unique() |>
  mutate(freq=as.numeric(n)) |>
  mutate('Entry cost' = case_when((`Member` == 'No') ~ freq*3,
                                  (`Member` == 'Yes') ~ freq*2))
  

entrycosts <- allpeople[c(1,4,5)]

tanks <- cleandata[c(1,6,7,8)] |>
  unique() |>
  mutate('Sale tanks cost' = (`Sale tanks`*8.5) + (`Lids`*4.5)) |>
  mutate('Hire tanks cost' = `Hire tanks`*3) |>
  mutate ('Sale tanks cost' = case_when(!is.na(`Sale tanks cost`) ~ `Sale tanks cost`,
                                        TRUE ~ 0)) |>
  mutate('Hire tanks cost' = case_when(!is.na(`Hire tanks cost`) ~ `Hire tanks cost`,
                                       TRUE ~ 0))


entrycostsfinal <- entrycosts |>
  left_join(tanks) |>
  mutate('Sale tanks cost' = case_when(!is.na(`Sale tanks cost`) ~ `Sale tanks cost`,
                                       TRUE ~ 0)) |>
  mutate('Hire tanks cost' = case_when(!is.na(`Hire tanks cost`) ~ `Hire tanks cost`,
                                       TRUE ~ 0)) |>
  mutate('freq' = case_when(!is.na(`freq`) ~ `freq`,
                            TRUE ~ 0)) |>
  mutate('Entry cost' = case_when(!is.na(`Entry cost`) ~ `Entry cost`,
                            TRUE ~ 0)) |>
  mutate('Total' = `Entry cost` + `Sale tanks cost` + `Hire tanks cost`) |>
  adorn_totals("row") |>
  mutate('Entry cost' = paste0('£', round(`Entry cost`,2), ' (', freq, ')')) |>
  mutate('Total' = paste0('£', round(`Total`,2))) |>
  mutate('Hire tanks cost' = case_when(!is.na(`Hire tanks cost`) ~ paste0('£', round(`Hire tanks cost`,2)))) |>
  mutate('Sale tanks cost' = case_when(!is.na(`Sale tanks cost`) ~ paste0('£', round(`Sale tanks cost`,2))))

entrycostsfinal <- entrycostsfinal[c(1,3,7,8,9)]
           
tanksfinal <- tanks[c(1,2,3,4)] |>
  filter(`Hire tanks` > 0 | `Sale tanks` >0 | `Lids` > 0)


write_xlsx(split(allratsfinal, ~ `ExhibitorName`), "PrestonFebruary2026Paperwork.xlsx")

finalshow <- loadWorkbook("PrestonFebruary2026Paperwork.xlsx")

addWorksheet(finalshow,"Vars")
addWorksheet(finalshow,"Vars steward")
addWorksheet(finalshow,"Pets")
addWorksheet(finalshow,"Pets steward")
addWorksheet(finalshow,"All rats")
addWorksheet(finalshow,"Payments")
addWorksheet(finalshow,"Varslists")
addWorksheet(finalshow,"Petslists")

paymentrow <- 1
saletanksrow <- count(entrycostsfinal) + 5
hiretanksrow <- count(entrycostsfinal) + count(saletanksfinal) + 10

writeData(finalshow, "Vars", varsfinal, rowNames=FALSE, keepNA=TRUE, na.string="")
writeData(finalshow, "Vars steward", varssteward, rowNames=FALSE, keepNA=TRUE, na.string="")  
writeData(finalshow, "Pets", petsfinal, rowNames=FALSE, keepNA=TRUE, na.string="")  
writeData(finalshow, "Pets steward", petssteward, rowNames=FALSE, keepNA=TRUE,na.string="")
writeData(finalshow, "All rats", allratsfinal, rowNames=FALSE, keepNA=TRUE,na.string="")
writeData(finalshow, "Payments", entrycostsfinal, startRow=paymentrow, rowNames=FALSE, keepNA=TRUE, na.string="")
writeData(finalshow, "Payments", tanksfinal, startRow=saletanksrow, rowNames=FALSE, keepNA=TRUE, na.string="")
#writeData(finalshow, "Payments", hiretanksfinal, startRow=hiretanksrow, rowNames=FALSE, keepNA=TRUE, na.string="")
writeData(finalshow, "Varslists", varslists, rowNames=FALSE, keepNA=TRUE, na.string="")
writeData(finalshow, "Petslists", petslists, rowNames=FALSE, keepNA=TRUE, na.string="")


saveWorkbook(finalshow, sprintf("PrestonFebruary2026Paperwork.xlsx"), overwrite=TRUE)

