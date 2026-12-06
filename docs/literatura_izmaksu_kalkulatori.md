# Meža mašīnu izmaksu kalkulatori zinātniskajā literatūrā

Gandrīz visi publicētie meža mašīnu izmaksu kalkulatori balstās uz vienu kodolu — mašīnas stundas izmaksu metodi (machine rate): kapitāla izmaksas, darbaspēks un ekspluatācijas izmaksas tiek pārrēķinātas uz stundu un, dalot ar ražīgumu, uz m³. Rīki atšķiras ar to, ko tie pievieno šim kodolam: ražīguma modeļus no audzes datiem, iekārtu nomaiņas lēmumu atbalstu vai visas piegādes ķēdes izmaksas. Mūsu lietotnei visnoderīgākie papildinājumi ir mašīnas kalpošanas laika korekcija pēc izmantošanas pakāpes, empīriskas atlikušās vērtības funkcijas un tukšgaitas scenāriji, kas jau ir iekļauti B modelī.

## Mašīnas stundas izmaksu modeļi

### COST modelis un Latvijas Excel kalkulators

Lietotnes A modeļa izcelsme ir COST Action FP0902 darba grupas izveidotais Excel modelis, kura mērķis bija vienots un caurskatāms formāts mašīnu izmaksu salīdzināšanai starp valstīm; ievaddatus var iegūt vai novērtēt ar dotajiem „īkšķa likumiem”, un ievade un rezultāti redzami vienlaikus ([Ackerman et al. 2014](https://doi.org/10.1080/14942119.2014.903711) (nav lasīts pilnībā)). Silavas pētnieki šo pamatu papildināja ar standarta ekonomikas metodēm, audzes parametriem un jutīguma analīzi, aprēķinot stundas un vienības izmaksas katrai darba fāzei un pārbaudot modeli pret mežizstrādes līgumiem un nomas likmēm (Kalēja, Lazdiņš, Zimelis, Spalva, Agronomy Research, 2068.–2078. lpp. (nav lasīts pilnībā); DOI Crossref neatrada). Tas pats modelis izmantots kompaktās klases harvesteru izmaksu novērtējumos Latvijā ([Lazdins et al. 2021](https://doi.org/10.22616/erdev.2021.20.tf173) (nav lasīts pilnībā)).

### Izmantošanas pakāpe un kalpošanas laiks

Klasiskā metode pieņem, ka mašīna nolietojas arī neproduktīvajā laikā tikpat ātri kā darbā, tāpēc pie zemas izmantošanas pakāpes stundas izmaksas tiek pārvērtētas. Sessions, Berry un Han ierosina kalpošanas laiku gados dalīt ar izmantošanas pakāpi (5 gadi pie 70 % → ~7,2 gadi), saglabājot kopējo stundu resursu; viņu piemērā pie 50 % izmantošanas izmaksas samazinās no 269,20 uz 192,60 $/PMH, t.i., klasiskā metode dod gandrīz par 30 % augstāku likmi ([Sessions et al. 2021](https://doi.org/10.5552/crojfe.2021.1026)). Šī korekcija ir vienkārši ieviešama gan A, gan B modelī kā izvēles slēdzis.

### Atlikusī vērtība un gada noslodze

Empīriski dati par lietotu mašīnu pārdošanu rāda, ka harvesteru un forvarderu ekonomiskais kalpošanas laiks ir ap 18 000 h, vidējā gada noslodze 1424 un 1581 h, un atlikusī vērtība ir cieši saistīta ar mašīnas vecumu, turklāt vērtība saglabājas labāk, nekā pieņemts agrākajā literatūrā ([Spinelli et al. 2011](https://doi.org/10.1016/j.jfe.2011.03.003) (nav lasīts pilnībā)). Jaunāks ASV darbs atjaunina mašīnas stundas metodi ar 123 mašīnu datiem no 13 štatiem, atlikušās vērtības vienādojumiem pēc mašīnas tipa un lietojuma un pievieno lejupielādējamu izklājlapas rīku ([Black et al. 2025](https://doi.org/10.1080/14942119.2025.2469202) (nav lasīts pilnībā)). Pašreiz A modelī atlikusī vērtība ir fiksēts procents, B modelī — ikgadējais vērtības kritums; abos to varētu aizstāt ar vecuma funkciju.

### Diskontētās naudas plūsmas alternatīva

Mašīnas stundas metodes nav standartizētas: salīdzinot vairākas no tām ar diskontētās naudas plūsmas modeli ChargeOut!, daļa deva augstākas, daļa zemākas likmes, nekā nepieciešams noteiktai kapitāla atdevei ([Bilek 2008, USDA FPL-GTR-171](https://research.fs.usda.gov/treesearch/35057) (nav lasīts pilnībā)). Mūsu A modelis jau izmanto annuitāti, kas ir tuvāka šai pieejai; B modelis izmanto klasisko lineāro nolietojumu un procentus no vidējā kapitāla, kā publikācijā, no kuras tas ņemts ([Pesonen et al. 2026](https://doi.org/10.1016/j.jclepro.2026.149500)).

## Ražīguma un sistēmas rīki

### Ražīgums no audzes datiem

HeProMo (Šveice, WSL) aprēķina laiku, ražīgumu un izmaksas 12 mežizstrādes operācijām, tostarp harvesteram un diviem forvardera modeļiem; visiem ievaddatiem ir noklusējuma vērtības, izmaksas = laiks × lietotāja ievadītas darbaspēka un mašīnu likmes, rīks ir atvērtā koda (Java, Apache licence) un izsaucams arī no Python ([Holm et al. 2020](https://doi.org/10.1371/journal.pone.0244289)). Tā modeļi gan veidoti Centrāleiropas izlases ciršu apstākļiem. ASV OpCost ir atvērtā koda izmaksu simulators, rakstīts R, un validēts ar mežizstrādātāju aptaujām ([Bell et al. 2017](https://doi.org/10.1080/14942119.2017.1313488) (nav lasīts pilnībā)) — tā R struktūra varētu noderēt kā paraugs, jo arī mūsu lietotne ir R.

### Piegādes ķēde un iekārtu lēmumi

WoodChainManager ir tīmekļa rīks visas koksnes piegādes ķēdes izmaksu salīdzināšanai ar plašu mašīnu un aprīkojuma sarakstu ([Triplat & Krajnc 2020](https://doi.org/10.5552/crojfe.2020.583) (nav lasīts pilnībā)), bet ESPDS ir Excel darbgrāmata iekārtu iegādes un nomaiņas lēmumiem pie dota ražošanas mērķa ([Diniz & Sessions 2022](https://doi.org/10.5552/crojfe.2022.1168) (nav lasīts pilnībā)). Starptautiskai izmaksu faktoru salīdzināšanai ir pieejama ekspertu aptaujā balstīta datubāze ([Di Fulvio et al. 2017](https://doi.org/10.1080/14942119.2017.1311559) (nav lasīts pilnībā)). Ziemeļvalstīs plaši lietoti arī nerecenzēti rīki, piemēram, Skogforsk REFLEX mežizstrādes uzņēmuma ekonomikas analīzei un SLU Baltic ForBio cirsmu atlieku ieguves izmaksām.

### Latvijas dati mazajām mašīnām

Silavas pētījumi par kompaktās klases mašīnām krājas kopšanā ir tiešs datu avots B modeļa Latvijas noklusējuma vērtībām: Malwa harvestera ražīguma un izmaksu novērtējums dažādos ciršu veidos ([Zimelis et al. 2021](https://doi.org/10.22616/erdev.2021.20.tf398) (nav lasīts pilnībā)) un Malwa 560H/560F hibrīdās apses kopšanā, kur pie izcērtamo koku vidējā caurmēra 12,2 cm ražīgums bija 8,63 m³/h un izmaksas 12,24 €/m³ ([Zimelis & Spalva 2022](https://doi.org/10.22616/erdev.2022.21.tf181) (nav lasīts pilnībā)).

## Ieteikumi lietotnei

Pirmais solis ar mazāko darbu ir izmantošanas pakāpes korekcija (Sessions et al. 2021) kā slēdzis abos modeļos. Otrais — Latvijas mazo mašīnu iepriekš sagatavots ievaddatu komplekts B modelim no Silavas pētījumiem. Trešais — atlikušās vērtības funkcija pēc vecuma (Spinelli et al. 2011 vai Black et al. 2025), kam vispirms jāizlasa oriģinālie vienādojumi. C sadaļai kā kandidāti der piegādes ķēdes modelis (ciršana + pievešana + izvešana, kā WoodChainManager) vai HeProMo tipa pieeja, kur ražīgumu aprēķina no audzes datiem un pēc tam izmanto B modeļa vienkāršo izmaksu struktūru.

Coverage: Literatūras datubāzes netika izmantotas (tikai tīmekļa meklēšana un Crossref), tāpēc pārskats nav sistemātisks; Ackerman et al. 2014 un Black et al. 2025 pilnos tekstus atvērt neizdevās, un Kalēja et al. DOI Crossref netika atrasts. Sessions et al. 2021 un Holm et al. 2020 metodes un skaitļi nāk no automātiska pilnā teksta kopsavilkuma, nevis paša teksta, tāpēc pirms skaitļu atkārtotas izmantošanas tos vēlams pārbaudīt rakstā; Pesonen et al. 2026 izlasīts pilnībā no pievienotā faila.
