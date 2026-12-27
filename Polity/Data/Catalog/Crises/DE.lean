import Polity.Data.Reform

/-!
# Crises in Germany since 1950

The events that meet the rules of `Polity.Catalog.crisisCriteria`, one per crisis, each with what
it took to meet its rule. The economic events only name the episodes the series show; which years
are economic crises is decided by the data. Three of the catalog's events are crises as well and
say so where they are recorded (`refugee-arrivals-2015`, `covid-19-2020`,
`energy-price-shock-2022`).

The wars are those with at least 1,000 battle deaths in a year in the UCDP/PRIO Armed Conflict
Dataset 25.1 that were fought in a country of its region 1 (Europe) or in which German troops
fought; the matches the rule leaves out are named in its `excludes`. A war counts from the first
year that meets the rule (`Crisis.firstYear`) to the last.

A crisis that follows from a crisis of another domain says so (`Crisis.linkedTo`): the refugees
of a war, the recession of a pandemic, the price shock of an invasion.
-/

namespace Polity.Catalog.DE

open Polity

private def ucdp (years : String) : String :=
  s!"UCDP/PRIO records a war (at least 1,000 battle deaths in a year) in {years}."

/-- An event that is a crisis. -/
private def crisis (id title nativeTitle date : String) (category : Category) (summary : String)
    (c : Crisis) (indicators : Array String := #[]) : Reform :=
  { id, country := "DE", title, nativeTitle, date, kind := .event, category, summary, indicators,
    crisis := some c }

private def economic (id title nativeTitle date summary : String) (indicators : Array String)
    (linkedTo : Option String := none) : Reform :=
  { crisis id title nativeTitle date .economy summary
      { domain := .economy, basis := "Names the economic crisis the series show around it.",
        linkedTo }
      indicators with economyWide := true }

/-- The BAMF's yearly statistics, which give the asylum applications of earlier years too. -/
def bamfInZahlen (year : String) : Link :=
  { label := s!"BAMF, Das Bundesamt in Zahlen {year}",
    url := s!"https://www.bamf.de/SharedDocs/Anlagen/DE/Statistik/BundesamtinZahlen/\
      bundesamt-in-zahlen-{year}.pdf?__blob=publicationFile" }

private def withLinks (links : Array Link) (r : Reform) : Reform := { r with links }

def crises : Array Reform := #[
  -- War and military threat
  crisis "hungarian-uprising-1956" "Hungarian Uprising" "Ungarischer Volksaufstand" "1956-10-23"
    .politics "The Soviet army crushed the uprising in Hungary; the West did not intervene."
    { domain := .war, basis := ucdp "Hungary in 1956" },
  crisis "berlin-crisis-1961" "Berlin Wall and Berlin crisis" "Mauerbau und Berlin-Krise"
    "1961-08-13" .politics
    "The GDR sealed off West Berlin with a wall. In October, American and Soviet tanks faced each \
      other at Checkpoint Charlie."
    { domain := .war, basis := "American and Soviet tanks faced each other at Checkpoint Charlie \
      on 27 and 28 October 1961." },
  crisis "cuban-missile-crisis-1962" "Cuban Missile Crisis" "Kubakrise" "1962-10-16" .politics
    "The United States discovered Soviet nuclear missiles on Cuba and blockaded the island until \
      the Soviet Union withdrew them."
    { domain := .war, basis := "The United States raised the readiness of its forces to \
      DEFCON 2." },
  crisis "yom-kippur-war-1973" "Yom Kippur War" "Jom-Kippur-Krieg" "1973-10-06" .politics
    "Egypt and Syria attacked Israel. When the Soviet Union threatened to intervene, the United \
      States put its forces on alert."
    { domain := .war, basis := "The United States raised the readiness of its forces to DEFCON 3 \
      on 24 and 25 October 1973." },
  crisis "cyprus-1974" "Turkish invasion of Cyprus" "Türkische Invasion Zyperns" "1974-07-20"
    .politics "After a coup backed by the Greek junta, Turkey occupied the north of Cyprus."
    { domain := .war, basis := ucdp "Cyprus in 1974" },
  crisis "yugoslav-wars-1991" "Yugoslav Wars" "Jugoslawienkriege" "1991-06-27" .politics
    "Yugoslavia broke apart in wars over Slovenia, Croatia and Bosnia and Herzegovina, until the \
      Dayton Agreement of December 1995."
    { domain := .war, lastYear := some 1995,
      basis := ucdp "Croatia in 1991, 1992 and 1995 and in Bosnia and Herzegovina from 1992 to \
        1995" },
  crisis "karabakh-war-1991" "First Nagorno-Karabakh War" "Erster Bergkarabachkrieg" "1991-12-29"
    .politics "Armenia and Azerbaijan fought over Nagorno-Karabakh until a ceasefire in 1994."
    { domain := .war, firstYear := some 1992, lastYear := some 1994,
      basis := ucdp "Azerbaijan from 1992 to 1994" },
  crisis "abkhazia-war-1992" "War in Abkhazia" "Abchasienkrieg" "1992-08-14" .politics
    "Abkhazia broke away from Georgia in a war that drove out most of its Georgian population."
    { domain := .war, firstYear := some 1993, lastYear := some 1993,
      basis := ucdp "Georgia in 1993" },
  crisis "chechen-war-1994" "First Chechen War" "Erster Tschetschenienkrieg" "1994-12-11" .politics
    "Russian troops invaded Chechnya, which had declared its independence, and withdrew in 1996."
    { domain := .war, firstYear := some 1995, lastYear := some 1996,
      basis := ucdp "Russia in 1995 and 1996" },
  crisis "kosovo-war-1999" "Kosovo War" "Kosovokrieg" "1999-03-24" .politics
    "NATO bombed Yugoslavia to end the expulsion of the Albanians of Kosovo; the Bundeswehr \
      fought in a war for the first time."
    { domain := .war, basis := ucdp "Kosovo in 1998 and 1999, with Germany fighting in 1999" },
  crisis "chechen-war-1999" "Second Chechen War" "Zweiter Tschetschenienkrieg" "1999-10-01"
    .politics "Russian troops entered Chechnya again and brought it back under Moscow's control."
    { domain := .war, lastYear := some 2004, basis := ucdp "Russia in 1999, 2000, 2002 and 2004" },
  crisis "september-11-2001" "September 11 attacks" "Terroranschläge am 11. September 2001"
    "2001-09-11" .politics
    "Al-Qaida killed nearly 3,000 people in the United States. NATO invoked its mutual defence \
      clause for the first time."
    { domain := .war, basis := "The United States raised the readiness of its forces to \
      DEFCON 3." },
  crisis "afghanistan-2001" "War in Afghanistan" "Afghanistan-Einsatz der Bundeswehr" "2001-12-22"
    .politics "The Bundestag sent the Bundeswehr to Afghanistan, where it stayed until 2021."
    { domain := .war, firstYear := some 2005, lastYear := some 2014,
      basis := ucdp "Afghanistan from 2005 to 2014, with Germany fighting on the government's \
        side" },
  crisis "donbas-war-2014" "Annexation of Crimea and war in Donbas"
    "Annexion der Krim und Krieg im Donbas" "2014-03-18" .politics
    "Russia annexed Crimea; separatists it armed fought the Ukrainian army in the east."
    { domain := .war, lastYear := some 2015, basis := ucdp "eastern Ukraine in 2014 and 2015" },
  crisis "karabakh-war-2020" "Second Nagorno-Karabakh War" "Zweiter Bergkarabachkrieg"
    "2020-09-27" .politics "Azerbaijan retook most of the territory it had lost in 1994."
    { domain := .war, basis := ucdp "Azerbaijan in 2020" },
  crisis "ukraine-invasion-2022" "Russian invasion of Ukraine"
    "Russischer Angriffskrieg gegen die Ukraine" "2022-02-24" .politics "Russia invaded Ukraine on all fronts."
    { domain := .war, lastYear := some 2024, ongoing := true,
      basis := ucdp "Ukraine in 2022, 2023 and 2024" }
    #["military-expenditure"],
  -- Economic crises, as the series show them
  economic "oil-crisis-1973" "First oil crisis" "Erste Ölkrise" "1973-10-17"
    "The Arab oil producers cut supplies to the West; the price of oil quadrupled and Germany \
      had car-free Sundays."
    #["inflation", "gdp-growth", "unemployment-rate"] (linkedTo := some "yom-kippur-war-1973"),
  economic "oil-crisis-1979" "Second oil crisis" "Zweite Ölkrise" "1979-01-16"
    "The revolution in Iran and then the war between Iran and Iraq more than doubled the price \
      of oil."
    #["inflation", "gdp-growth", "unemployment-rate"],
  economic "financial-crisis-2008" "Financial crisis" "Finanzkrise" "2008-09-15"
    "The bankruptcy of Lehman Brothers turned the American mortgage crisis into a world \
      recession; Germany rescued banks and paid short-time work."
    #["gdp-growth", "unemployment-rate", "government-debt"],
  economic "covid-recession-2020" "COVID-19 recession" "Corona-Rezession" "2020-03-22"
    "Output fell as the restrictions on contact closed shops and restaurants and supply chains \
      broke."
    #["gdp-growth", "unemployment-rate"] (linkedTo := some "covid-19-2020"),
  -- Pandemics
  crisis "asian-flu-1957" "Asian flu" "Asiatische Grippe" "1957-10-01" .health
    "A new influenza virus (H2N2) went round the world and reached Germany in the autumn of 1957."
    { domain := .pandemic, lastYear := some 1958,
      basis := "The WHO counts it among the influenza pandemics." },
  crisis "hong-kong-flu-1968" "Hong Kong flu" "Hongkong-Grippe" "1968-07-01" .health
    "A new influenza virus (H3N2) spread from Hong Kong; in Germany its deadliest wave came in \
      the winter of 1969/70."
    { domain := .pandemic, lastYear := some 1970,
      basis := "The WHO counts it among the influenza pandemics." },
  crisis "swine-flu-2009" "Swine flu" "Schweinegrippe" "2009-06-11" .health
    "A new influenza virus (H1N1) spread from Mexico; it was milder than feared."
    { domain := .pandemic, lastYear := some 2010,
      basis := "The WHO declared a pandemic on 11 June 2009 and its end on 10 August 2010." },
  -- Disasters
  crisis "luisenthal-1962" "Luisenthal mine disaster" "Grubenunglück von Luisenthal" "1962-02-07"
    .safety "A firedamp explosion in a coal mine in the Saarland, the worst mining disaster of \
      the Federal Republic."
    { domain := .disaster, basis := "299 miners died." },
  crisis "hamburg-flood-1962" "North Sea flood of 1962" "Sturmflut 1962" "1962-02-16"
    .environment "A storm flood broke the dykes of Hamburg."
    { domain := .disaster, basis := "315 people died in Hamburg." },
  crisis "chernobyl-1986" "Chernobyl disaster" "Reaktorkatastrophe von Tschernobyl" "1986-04-26"
    .environment "A reactor of the Chernobyl power plant exploded; radioactive fallout reached \
      southern Germany."
    { domain := .disaster, basis := "Rated level 7 on the International Nuclear Event Scale." },
  crisis "eschede-1998" "Eschede train disaster" "ICE-Unglück von Eschede" "1998-06-03" .safety
    "An ICE derailed at full speed after a wheel tyre broke and hit a road bridge."
    { domain := .disaster, basis := "101 people died." },
  crisis "fukushima-2011" "Fukushima disaster" "Nuklearkatastrophe von Fukushima" "2011-03-11"
    .environment "A tsunami flooded the Fukushima Daiichi power plant; three reactors melted down."
    { domain := .disaster, basis := "Rated level 7 on the International Nuclear Event Scale." },
  crisis "ahr-flood-2021" "Floods in the Ahr valley" "Flutkatastrophe an Ahr und Erft"
    "2021-07-14" .environment
    "Heavy rain flooded valleys in Rhineland-Palatinate and North Rhine-Westphalia."
    { domain := .disaster, basis := "More than 180 people died in Germany, 135 in the Ahr \
      valley." },
  -- Terrorism
  crisis "munich-massacre-1972" "Munich massacre" "Olympia-Attentat von München" "1972-09-05"
    .safety "Palestinian terrorists took the Israeli team hostage at the Olympic Games; the \
      rescue failed."
    { domain := .terror, basis := "Eleven Israeli athletes and coaches and a German police \
      officer died." },
  crisis "german-autumn-1977" "German Autumn" "Deutscher Herbst" "1977-09-05" .safety
    "The Red Army Faction kidnapped and murdered the employers' president Hanns Martin Schleyer \
      to free its imprisoned leaders."
    { domain := .terror, basis := "The RAF killed 34 people from 1971 to 1993, the most of them \
      in 1977." },
  crisis "oktoberfest-bombing-1980" "Oktoberfest bombing" "Oktoberfest-Attentat" "1980-09-26"
    .safety "A right-wing extremist set off a bomb at the main entrance of the Oktoberfest."
    { domain := .terror, basis := "13 people died, the bomber among them." },
  crisis "nsu-2011" "NSU uncovered" "Selbstenttarnung des NSU" "2011-11-04" .safety
    "A right-wing terrorist cell turned out to have murdered nine immigrants and a police \
      officer; the police had suspected the victims' families."
    { domain := .terror, basis := "The National Socialist Underground murdered ten people from \
      2000 to 2007." },
  crisis "breitscheidplatz-2016" "Berlin Christmas market attack"
    "Anschlag auf dem Breitscheidplatz" "2016-12-19" .safety "An Islamist drove a lorry into a Christmas market in Berlin."
    { domain := .terror, basis := "13 people died, the last of them in 2021 of his injuries." },
  crisis "hanau-2020" "Hanau shootings" "Anschlag in Hanau" "2020-02-19" .safety
    "A right-wing extremist shot nine people of immigrant families."
    { domain := .terror, basis := "He killed nine people, then his mother and himself." },
  -- Refugee movements
  crisis "asylum-1992" "Asylum seekers from the Balkans and Eastern Europe"
    "Asylzuwanderung Anfang der 1990er" "1992-01-01" .demography
    "The wars in Yugoslavia and the opening of Eastern Europe brought the most asylum seekers \
      until then; the Basic Law's right of asylum was restricted in 1993."
    { domain := .refugees, lastYear := some 1993, linkedTo := some "yugoslav-wars-1991",
      basis := "438,191 asylum applications in 1992 and 322,599 in 1993 (BAMF): all \
        applications, first and follow-up ones together, the only count published before \
        1995." }
    #["net-migration", "population"] |> withLinks #[bamfInZahlen "2016"],
  crisis "ukraine-refugees-2022" "Refugees from Ukraine" "Flüchtlinge aus der Ukraine" "2022-03-04"
    .demography "The EU granted temporary protection to everyone fleeing the war in Ukraine."
    { domain := .refugees, lastYear := some 2023, linkedTo := some "ukraine-invasion-2022",
      basis := "About a million people from Ukraine were registered under temporary protection \
        in 2022; 329,120 first applications for asylum followed in 2023 (BAMF)." }
    #["net-migration", "population"] |> withLinks #[bamfInZahlen "2023"]
]

private def ucdpDe (years : String) : String :=
  s!"UCDP/PRIO verzeichnet einen Krieg (mindestens 1.000 Kampftote in einem Jahr) {years}."

/-- The crises in German, by the id of their event: the title, and how the event meets the rule
of its domain (empty for the economic events, whose crises the series show). The events of the
general catalog that are crises are here too. -/
def crisesDe : Array (String × String × String) := #[
  -- War and military threat
  ("hungarian-uprising-1956", "Ungarischer Volksaufstand", ucdpDe "in Ungarn 1956"),
  ("berlin-crisis-1961", "Mauerbau und Berlin-Krise", "Amerikanische und sowjetische Panzer \
    standen sich am 27. und 28. Oktober 1961 am Checkpoint Charlie gegenüber."),
  ("cuban-missile-crisis-1962", "Kubakrise", "Die Vereinigten Staaten hoben die Bereitschaft \
    ihrer Streitkräfte auf DEFCON 2 an."),
  ("yom-kippur-war-1973", "Jom-Kippur-Krieg", "Die Vereinigten Staaten hoben die Bereitschaft \
    ihrer Streitkräfte am 24. und 25. Oktober 1973 auf DEFCON 3 an."),
  ("cyprus-1974", "Türkische Invasion Zyperns", ucdpDe "in Zypern 1974"),
  ("yugoslav-wars-1991", "Jugoslawienkriege", ucdpDe "in Kroatien 1991, 1992 und 1995 und in \
    Bosnien und Herzegowina von 1992 bis 1995"),
  ("karabakh-war-1991", "Erster Bergkarabachkrieg", ucdpDe "in Aserbaidschan von 1992 bis 1994"),
  ("abkhazia-war-1992", "Abchasienkrieg", ucdpDe "in Georgien 1993"),
  ("chechen-war-1994", "Erster Tschetschenienkrieg", ucdpDe "in Russland 1995 und 1996"),
  ("kosovo-war-1999", "Kosovokrieg", ucdpDe "im Kosovo 1998 und 1999, mit deutscher Beteiligung \
    an den Kämpfen 1999"),
  ("chechen-war-1999", "Zweiter Tschetschenienkrieg", ucdpDe "in Russland 1999, 2000, 2002 und \
    2004"),
  ("september-11-2001", "Terroranschläge vom 11. September", "Die Vereinigten Staaten hoben die \
    Bereitschaft ihrer Streitkräfte auf DEFCON 3 an."),
  ("afghanistan-2001", "Krieg in Afghanistan", ucdpDe "in Afghanistan von 2005 bis 2014, mit \
    Deutschland kämpfend auf der Seite der Regierung"),
  ("donbas-war-2014", "Annexion der Krim und Krieg im Donbas", ucdpDe "in der Ostukraine 2014 \
    und 2015"),
  ("karabakh-war-2020", "Zweiter Bergkarabachkrieg", ucdpDe "in Aserbaidschan 2020"),
  ("ukraine-invasion-2022", "Russischer Angriffskrieg gegen die Ukraine", ucdpDe "in der Ukraine \
    2022, 2023 und 2024"),
  -- Economic events, which name the crises the series show
  ("oil-crisis-1973", "Erste Ölkrise", ""),
  ("oil-crisis-1979", "Zweite Ölkrise", ""),
  ("financial-crisis-2008", "Finanzkrise", ""),
  ("covid-recession-2020", "COVID-19-Rezession", ""),
  ("energy-price-shock-2022", "Energiepreiskrise", ""),
  -- Pandemics
  ("asian-flu-1957", "Asiatische Grippe", "Die WHO zählt sie zu den Influenzapandemien."),
  ("hong-kong-flu-1968", "Hongkong-Grippe", "Die WHO zählt sie zu den Influenzapandemien."),
  ("swine-flu-2009", "Schweinegrippe", "Die WHO erklärte am 11. Juni 2009 eine Pandemie und am \
    10. August 2010 ihr Ende."),
  ("covid-19-2020", "COVID-19-Pandemie", "Die WHO erklärte am 11. März 2020 eine Pandemie und \
    beendete am 5. Mai 2023 die gesundheitliche Notlage."),
  -- Disasters
  ("luisenthal-1962", "Grubenunglück von Luisenthal", "299 Bergleute starben."),
  ("hamburg-flood-1962", "Sturmflut 1962", "315 Menschen starben in Hamburg."),
  ("chernobyl-1986", "Reaktorkatastrophe von Tschernobyl", "Eingestuft auf Stufe 7 der \
    Internationalen Bewertungsskala für nukleare Ereignisse."),
  ("eschede-1998", "ICE-Unglück von Eschede", "101 Menschen starben."),
  ("fukushima-2011", "Nuklearkatastrophe von Fukushima", "Eingestuft auf Stufe 7 der \
    Internationalen Bewertungsskala für nukleare Ereignisse."),
  ("ahr-flood-2021", "Flutkatastrophe an Ahr und Erft", "Mehr als 180 Menschen starben in \
    Deutschland, 135 im Ahrtal."),
  -- Terrorism
  ("munich-massacre-1972", "Olympia-Attentat von München", "Elf israelische Sportler und \
    Trainer und ein deutscher Polizist starben."),
  ("german-autumn-1977", "Deutscher Herbst", "Die RAF tötete von 1971 bis 1993 insgesamt 34 Menschen, die \
    meisten davon 1977."),
  ("oktoberfest-bombing-1980", "Oktoberfest-Attentat", "13 Menschen starben, der Attentäter \
    unter ihnen."),
  ("nsu-2011", "Selbstenttarnung des NSU", "Der Nationalsozialistische Untergrund ermordete von \
    2000 bis 2007 zehn Menschen."),
  ("breitscheidplatz-2016", "Anschlag auf dem Breitscheidplatz", "13 Menschen starben, der \
    letzte von ihnen 2021 an seinen Verletzungen."),
  ("hanau-2020", "Anschlag in Hanau", "Der Täter erschoss neun Menschen, dann seine Mutter und \
    sich selbst."),
  -- Refugee movements
  ("asylum-1992", "Asylsuchende aus dem Balkan und Osteuropa", "438.191 Asylanträge im Jahr 1992 \
    und 322.599 im Jahr 1993 (BAMF): alle Anträge, Erst- und Folgeanträge zusammen, die einzige vor 1995 \
    veröffentlichte Zählung."),
  ("refugee-arrivals-2015", "Flüchtlingszuwanderung", "441.899 Asylerstanträge im Jahr 2015 \
    und 722.370 im Jahr 2016 (BAMF)."),
  ("ukraine-refugees-2022", "Flüchtlinge aus der Ukraine", "Rund eine Million Menschen aus der \
    Ukraine wurden 2022 mit vorübergehendem Schutz registriert; 2023 folgten 329.120 \
    Asylerstanträge (BAMF).")]

end Polity.Catalog.DE
