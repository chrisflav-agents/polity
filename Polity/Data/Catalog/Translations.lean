import Polity.Data.Catalog.Countries
import Polity.Data.Catalog.Indicators

/-!
# The catalog in other languages

The words of the catalog that a reader sees, in each language other than English: the names,
descriptions and units of indicators, and the names of countries. Each table is keyed by the id
the English catalog uses; an indicator not in a language's table is shown in English and marked
as not yet translated (`Indicator.fallback`). The tests check that every key names an indicator or
country of the catalog.

To translate an indicator, add its id with its text to `indicatorsDe`; see `docs/i18n.md`.
-/

namespace Polity.Catalog

/-- The words of an indicator in another language. -/
structure IndicatorText where
  name : String
  description : String
  unit : String
  /-- The part of the population within its family (`10. Perzentil`), if it has one. -/
  group : String := ""

/-- A percentile of income after tax and benefits, in German. -/
private def incomePercentileDe (id group : String) : String × IndicatorText :=
  (id, { name := s!"Nettoäquivalenzeinkommen, {group}",
         description := s!"Jährliches Einkommen nach Steuern und Sozialleistungen, bedarfsgewichtet, \
           am {group}: das Einkommen, unter dem dieser Prozentsatz der Menschen liegt, etwa ein Zehntel beim 10. Perzentil. In Euro (jeweilige Preise).",
         unit := "EUR im Jahr", group })

/-- A percentile of gross monthly earnings, in German. -/
private def earningsPercentileDe (id group : String) : String × IndicatorText :=
  (id, { name := s!"Bruttomonatsverdienst, {group}",
         description := s!"Bruttomonatsverdienst der Vollzeitbeschäftigten am {group}, in Euro \
           (jeweilige Preise). Aus der Verdienststrukturerhebung, die alle vier Jahre stattfindet; \
           bis 2018 erfasste sie Betriebe mit zehn und mehr Beschäftigten, ab 2022 alle Betriebe.",
         unit := "EUR im Monat", group })

/-- The share of people of a fifth of incomes overburdened by housing costs, in German. -/
private def overburdenDe (id group dative : String) : String × IndicatorText :=
  (id, { name := s!"Wohnkosten über 40 % des Einkommens, {group}",
         description := s!"Anteil der Menschen im {dative} der Einkommen, deren Haushalt mehr \
           als 40 % seines Einkommens nach Steuern und Sozialleistungen für das Wohnen ausgibt.",
         unit := "%", group })

/-- The share of housing costs in the income of a group, in German. -/
private def housingShareDe (id group forGroup : String) : String × IndicatorText :=
  (id, { name := s!"Wohnkosten als Anteil am Einkommen, {group}",
         description := s!"Wohnkosten, mit Heizung und Nebenkosten und abzüglich des Wohngelds, \
           als Anteil am Haushaltseinkommen nach Steuern und Sozialleistungen, für {forGroup}.",
         unit := "% des Haushaltseinkommens", group })

/-- A source of the income of the old, in German. -/
private def oldAgeIncomeDe (id what : String) : String × IndicatorText :=
  (id, { name := s!"Einkommen der Menschen ab 66 aus {what}",
         description := s!"Anteil des Einkommens vor Steuern der Menschen ab 66 Jahren, der aus \
           {what} stammt.",
         unit := "% des Einkommens vor Steuern der Menschen ab 66" })

/-- The indicators of the analyses *Then and now* and *AI and the labour market* in German, as
Destatis, Eurostat, the OECD and the US statistical agencies name them. -/
def overviewIndicatorsDe : Array (String × IndicatorText) := #[
  -- Economy
  ("gdp-per-capita",
    { name := "BIP je Einwohner",
      description := "Bruttoinlandsprodukt je Einwohner, in US-Dollar zu Preisen von 2015.",
      unit := "USD (Preise von 2015)" }),
  ("gdp-per-capita-ppp",
    { name := "BIP je Einwohner, kaufkraftbereinigt",
      description := "Bruttoinlandsprodukt je Einwohner, um die Preisunterschiede bereinigt, \
        sodass sich Länder vergleichen lassen, in internationalen Dollar zu Preisen von 2021.",
      unit := "internationale $ (2021)" }),
  ("consumption-per-capita",
    { name := "Konsumausgaben der privaten Haushalte je Einwohner",
      description := "Was die privaten Haushalte und die privaten Organisationen ohne \
        Erwerbszweck für Waren und Dienstleistungen ausgeben, je Einwohner, in \
        US-Dollar zu Preisen von 2015: das nächstliegende einzelne Maß des materiellen \
        Lebensstandards.",
      unit := "USD (Preise von 2015)" }),
  ("investment-share",
    { name := "Bruttoanlageinvestitionen",
      description := "Investitionen der gesamten Volkswirtschaft in Bauten, Maschinen und andere \
        Anlagegüter, die länger als ein Jahr genutzt werden, als Anteil am BIP.",
      unit := "% des BIP" }),
  -- Prices and housing
  ("house-prices",
    { name := "Häuserpreisindex",
      description := "Preise aller von privaten Haushalten gekauften Wohnimmobilien, 2015 = 100.",
      unit := "Index, 2015 = 100" }),
  ("electricity-prices",
    { name := "Strompreise",
      description := "Verbraucherpreise für Strom für die Wohnung.",
      unit := "Index, 2015 = 100" }),
  ("overburden-tenants",
    { name := "Mieter mit Wohnkosten über 40 % des Einkommens",
      description := "Anteil der Mieter mit Marktmiete, deren Haushalt mehr als 40 % seines \
        Einkommens nach Steuern und Sozialleistungen für das Wohnen ausgibt.",
      unit := "%" }),
  -- Work
  ("unemployment-rate",
    { name := "Erwerbslosenquote",
      description := "Erwerbslose als Anteil an allen Erwerbspersonen, nach der Definition und \
        der Schätzung der ILO.",
      unit := "%" }),
  ("youth-unemployment-rate",
    { name := "Jugenderwerbslosenquote",
      description := "Erwerbslose im Alter von 15–24 Jahren als Anteil an allen Erwerbspersonen \
        dieses Alters.",
      unit := "%" }),
  ("employment-rate",
    { name := "Erwerbstätigenquote (20–64)",
      description := "Erwerbstätige im Alter von 20–64 Jahren als Anteil an allen Personen \
        dieses Alters.",
      unit := "%" }),
  ("employment-rate-65-69",
    { name := "Erwerbstätigenquote (65–69)",
      description := "Erwerbstätige im Alter von 65–69 Jahren als Anteil an allen Personen \
        dieses Alters.",
      unit := "%" }),
  ("female-labour-participation",
    { name := "Erwerbsquote der Frauen",
      description := "Frauen ab 15 Jahren, die erwerbstätig sind oder Arbeit suchen, als Anteil \
        an allen Frauen dieses Alters.",
      unit := "%" }),
  ("minimum-wage",
    { name := "Mindestlohn",
      description := "Der gesetzliche Mindestlohn je Monat, in Euro (jeweilige Preise); \
        zweimal im Jahr veröffentlicht.",
      unit := "EUR im Monat" }),
  ("temporary-employment",
    { name := "Befristet Beschäftigte",
      description := "Arbeitnehmer mit befristetem Vertrag als Anteil an allen Arbeitnehmern, aus \
        der Arbeitskräfteerhebung (OECD). Leiharbeitnehmer zählen nur, wenn ihr eigener Vertrag \
        befristet ist.",
      unit := "% der Arbeitnehmer" }),
  -- Income and poverty
  ("poverty-or-exclusion-rate",
    { name := "Von Armut oder sozialer Ausgrenzung bedroht",
      description := "Anteil der Menschen, die armutsgefährdet sind, die sich sieben oder mehr \
        von dreizehn grundlegenden Dingen nicht leisten können oder die in einem Haushalt leben, \
        in dem die Erwachsenen sehr wenig arbeiten (wie die EU es für ihr Ziel für 2030 \
        festlegt).",
      unit := "%" }),
  ("severe-deprivation-rate",
    { name := "Erhebliche materielle und soziale Entbehrung",
      description := "Anteil der Menschen, die sich mindestens sieben von dreizehn Dingen nicht \
        leisten können, die die EU für ein angemessenes Leben als notwendig ansieht.",
      unit := "%" }),
  ("gini",
    { name := "Gini-Index der Einkommen",
      description := "Ungleichheit der Einkommen (0 = alle haben gleich viel, 100 = einer hat \
        alles), Schätzung der Weltbank.",
      unit := "Index" }),
  ("poverty-rate-families",
    { name := "Armutsgefährdung in Haushalten mit Kindern",
      description := "Anteil der Menschen in Haushalten mit abhängigen Kindern, die \
        armutsgefährdet sind.",
      unit := "%" }),
  ("poverty-rate-childless",
    { name := "Armutsgefährdung in Haushalten ohne Kinder",
      description := "Anteil der Menschen in Haushalten ohne abhängige Kinder, die \
        armutsgefährdet sind.",
      unit := "%" }),
  ("poverty-rate-65plus",
    { name := "Armutsgefährdung ab 65",
      description := "Anteil der Menschen ab 65 Jahren, die armutsgefährdet sind.",
      unit := "%" }),
  ("labour-share",
    { name := "Lohnquote",
      description := "Der Anteil des BIP, der als Arbeitseinkommen gezahlt wird, einschließlich \
        des Einkommens der Selbständigen, in jeweiligen Preisen (Penn World Table, `labsh`).",
      unit := "% des BIP" }),
  -- Public finances
  ("government-debt",
    { name := "Schuldenstand des Staates",
      description := "Bruttoschulden aller staatlichen Ebenen, ohne die Schulden der Ebenen \
        untereinander (Maastricht-Abgrenzung), als Anteil am BIP.",
      unit := "% des BIP" }),
  ("government-balance",
    { name := "Finanzierungssaldo des Staates",
      description := "Überschuss (+) oder Defizit (−) aller staatlichen Ebenen, als Anteil am BIP.",
      unit := "% des BIP" }),
  ("government-expenditure",
    { name := "Staatsausgaben",
      description := "Gesamte Ausgaben aller staatlichen Ebenen, als Anteil am BIP.",
      unit := "% des BIP" }),
  ("tax-revenue",
    { name := "Steuereinnahmen des Zentralstaats",
      description := "An den Zentralstaat gezahlte Steuern, als Anteil am BIP: ohne die Steuern \
        der Länder und Gemeinden und ohne Sozialbeiträge, daher weit unter der Steuerquote des \
        gesamten Staates.",
      unit := "% des BIP, nur Zentralstaat" }),
  ("pension-expenditure",
    { name := "Öffentliche Ausgaben für Altersrenten",
      description := "Ausgaben aller staatlichen Ebenen für das Alter (COFOG 10.2), als Anteil \
        am BIP.",
      unit := "% des BIP" }),
  -- Population
  ("population",
    { name := "Bevölkerung",
      description := "Im Land lebende Menschen, geschätzt zur Jahresmitte. Polity teilt andere \
        Reihen durch sie, um sie je Einwohner zu zeigen.",
      unit := "Personen" }),
  ("fertility-rate",
    { name := "Zusammengefasste Geburtenziffer",
      description := "Die Zahl der Kinder, die eine Frau bekäme, wenn in jedem Alter ihrer \
        fruchtbaren Jahre die Geburtenhäufigkeit dieses Jahres für dieses Alter gälte.",
      unit := "Geburten je Frau" }),
  ("net-migration",
    { name := "Wanderungssaldo",
      description := "Zuzüge abzüglich Fortzüge im Jahr, wie die nationalen statistischen Ämter \
        sie zählen (Eurostat: Einwanderung abzüglich Auswanderung). Für Länder, die Eurostat nicht \
        erfasst, die Zahl der Weltbank, die für die letzten Jahre eine Schätzung der World \
        Population Prospects der Vereinten Nationen ist.",
      unit := "Personen" }),
  -- Health
  ("infant-mortality",
    { name := "Säuglingssterblichkeit",
      description := "Gestorbene vor Vollendung des ersten Lebensjahres je 1.000 Lebendgeborene.",
      unit := "je 1.000 Lebendgeborene" }),
  ("health-expenditure",
    { name := "Gesundheitsausgaben",
      description := "Laufende Gesundheitsausgaben, öffentlich und privat, als Anteil am BIP.",
      unit := "% des BIP" }),
  ("health-compulsory",
    { name := "Getragen von Staat und Pflichtversicherung",
      description := "Der Anteil der Gesundheitsausgaben, den staatliche Systeme und die \
        verpflichtende Krankenversicherung tragen.",
      unit := "% der Gesundheitsausgaben" }),
  ("health-voluntary",
    { name := "Getragen von freiwilliger Versicherung",
      description := "Der Anteil der Gesundheitsausgaben, den freiwillige Krankenversicherungen \
        und andere freiwillige Systeme tragen.",
      unit := "% der Gesundheitsausgaben" }),
  ("out-of-pocket-health",
    { name := "Selbstzahlungen für Gesundheit",
      description := "Gesundheitsausgaben, die die Haushalte selbst zahlen, als Anteil an den \
        laufenden Gesundheitsausgaben.",
      unit := "% der Gesundheitsausgaben" }),
  -- Education and access
  ("education-expenditure",
    { name := "Öffentliche Bildungsausgaben",
      description := "Bildungsausgaben des Staates, als Anteil am BIP.",
      unit := "% des BIP" }),
  ("internet-users",
    { name := "Internetnutzer",
      description := "Anteil der Bevölkerung, der das Internet in den letzten drei Monaten \
        genutzt hat.",
      unit := "%" }),
  -- Environment
  ("co2-per-capita",
    { name := "CO₂-Emissionen je Einwohner",
      description := "Ausgestoßenes Kohlendioxid je Einwohner, ohne Landnutzung.",
      unit := "t CO₂ je Einwohner" }),
  ("renewable-energy-share",
    { name := "Anteil erneuerbarer Energien",
      description := "Erneuerbare Energien als Anteil am gesamten Endenergieverbrauch.",
      unit := "%" }),
  ("renewable-heating",
    { name := "Erneuerbare Energien bei Wärme und Kälte",
      description := "Erneuerbare Energien als Anteil an der Energie, die für Heizung und Kühlung \
        verbraucht wird.",
      unit := "%" }),
  -- The United States, for the model of AI and the labour market
  ("college-premium",
    { name := "Lohnprämie für einen Hochschulabschluss",
      description := "Der durchschnittliche Jahresverdienst der Erwerbstätigen mit Bachelor oder \
        höherem Abschluss im Verhältnis zu dem der Erwerbstätigen ohne einen solchen Abschluss \
        (Census CPS Table A-3).",
      unit := "Verhältnis" }),
  ("degree-share-earners",
    { name := "Erwerbstätige mit Hochschulabschluss",
      description := "Der Anteil der Erwerbstätigen ab 18 Jahren mit Verdienst, die einen \
        Bachelor oder höheren Abschluss haben (Census CPS Table A-3).",
      unit := "%" }),
  ("ict-capital",
    { name := "IKT-Kapital",
      description := "Der Nettobestand der privaten Unternehmen an Ausrüstungen der \
        Informationsverarbeitung und an Software, zu Wiederbeschaffungspreisen, als Anteil am \
        BIP (BEA Fixed Assets, Table 2.1).",
      unit := "% des BIP" }),
  ("gross-investment-share",
    { name := "Bruttoinlandsinvestitionen",
      description := "Bruttoinlandsinvestitionen, privat und öffentlich, als Anteil am BIP (BEA \
        NIPA, W170RC / A191RC).",
      unit := "% des BIP" }),
  ("gdp-per-capita-chained",
    { name := "BIP je Einwohner, verkettete Preise",
      description := "Reales BIP je Einwohner in verketteten Dollar von 2017 (BEA NIPA, A939RX).",
      unit := "USD (Preise von 2017)" }),
  ("unemployment-rate-no-degree",
    { name := "Arbeitslosenquote ohne Hochschulabschluss",
      description := "Die Arbeitslosenquote der Menschen ab 25 Jahren ohne Bachelorabschluss, \
        gewichtet mit den Erwerbspersonen (BLS, LNS14027659, LNS14027660, LNS14027689).",
      unit := "%" }),
  ("unemployment-rate-degree",
    { name := "Arbeitslosenquote mit Hochschulabschluss",
      description := "Die Arbeitslosenquote der Menschen ab 25 Jahren mit Bachelor oder höherem \
        Abschluss (BLS, LNS14027662).",
      unit := "%" }),
  ("earnings-no-degree",
    { name := "Durchschnittsverdienst ohne Hochschulabschluss",
      description := "Der durchschnittliche Jahresverdienst der Erwerbstätigen ab 18 Jahren ohne \
        Bachelorabschluss, in Dollar von 2017, mit dem Verbraucherpreisindex umgerechnet (Census \
        CPS Table A-3).",
      unit := "USD (Preise von 2017)" }),
  ("earnings-degree",
    { name := "Durchschnittsverdienst mit Hochschulabschluss",
      description := "Der durchschnittliche Jahresverdienst der Erwerbstätigen ab 18 Jahren mit \
        Bachelor oder höherem Abschluss, in Dollar von 2017, mit dem Verbraucherpreisindex \
        umgerechnet (Census CPS Table A-3). Die Verdienste schließen Unterschiede bei den \
        gearbeiteten Stunden und Wochen ein.",
      unit := "USD (Preise von 2017)" }),
  ("output-per-worker",
    { name := "Produktion je Erwerbstätigen",
      description := "Reales BIP je Erwerbstätigen, zu konstanten nationalen Preisen (Penn World \
        Table, `rgdpna / emp`).",
      unit := "USD (Preise von 2021)" }),
  ("labour-share-nonfarm",
    { name := "Lohnquote des nichtlandwirtschaftlichen Unternehmenssektors",
      description := "Der Anteil der Produktion der Unternehmen außerhalb der Landwirtschaft, der \
        als Arbeitseinkommen gezahlt wird, als Index (BLS Productivity and Costs, PRS85006173).",
      unit := "Index, 2017 = 100" }),
  ("ict-price",
    { name := "Relativer Preis des IKT-Kapitals",
      description := "Der Preis einer Einheit an Ausrüstungen der Informationsverarbeitung und \
        Software im Verhältnis zum BIP-Deflator (BEA Fixed Assets, Wiederbeschaffungswert durch \
        realen Bestand).",
      unit := "Index, 2017 = 100" }),
  ("degree-share-labour-force",
    { name := "Erwerbspersonen mit Hochschulabschluss",
      description := "Der Anteil der Erwerbspersonen ab 25 Jahren mit Bachelor oder höherem \
        Abschluss (BLS Current Population Survey).",
      unit := "%" }),
  ("separation-rate",
    { name := "Zugangsrate aus Beschäftigung in Arbeitslosigkeit",
      description := "Die Rate, mit der Beschäftigte ihre Stelle verlieren oder aufgeben und \
        arbeitslos werden, je Jahr, nach der Methode von Shimer (2012). Die Jahresrate ist das \
        Mittel der zwölf Monatsraten; 2020 fehlt: Beim Sprung der Arbeitslosigkeit in jenem \
        Frühjahr ergibt die Methode für mindestens einen Monat keine Rate.",
      unit := "je Jahr" }),
  ("unemployment-rate-cps",
    { name := "Arbeitslosenquote (Haushaltsbefragung)",
      description := "Die zivile Arbeitslosenquote ab 16 Jahren aus dem Current Population \
        Survey (BLS, LNS14000000), im Jahresmittel.",
      unit := "%" }),
  ("job-finding-rate",
    { name := "Abgangsrate aus Arbeitslosigkeit in Beschäftigung",
      description := "Die Rate, mit der Arbeitslose Arbeit finden, je Jahr, aus der \
        Arbeitslosigkeit nach ihrer Dauer nach der Methode von Shimer (2012); die kurze \
        Arbeitslosigkeit nach der Umstellung der Erhebung 1994 ist mit dem Faktor 1,1 skaliert. \
        Die Jahresrate ist das Mittel der zwölf Monatsraten; 2020 fehlt: Beim Sprung der \
        Arbeitslosigkeit in jenem Frühjahr ergibt die Methode für mindestens einen Monat keine \
        Rate.",
      unit := "je Jahr" })]

/-- The indicators in German, as Destatis and Eurostat name them. -/
def indicatorsDe : Array (String × IndicatorText) := #[
  ("cpi", { name := "Verbraucherpreisindex",
            description := "Verbraucherpreise, 2010 = 100. Polity teilt andere Reihen durch ihn, \
              um sie preisbereinigt zu zeigen.",
            unit := "Index, 2010 = 100" }),
  -- Prices and pay
  ("hicp", { name := "Harmonisierter Verbraucherpreisindex",
             description := "Verbraucherpreise, in jedem EU-Land gleich gemessen (Eurostat), \
               2015 = 100.",
             unit := "Index, 2015 = 100" }),
  ("rent-prices", { name := "Mieten",
                    description := "Verbraucherpreise für Wohnungsmieten, ohne Heizung und andere \
                      Dienstleistungen.",
                    unit := "Index, 2015 = 100" }),
  ("food-prices", { name := "Nahrungsmittelpreise",
                    description := "Verbraucherpreise für Nahrungsmittel und alkoholfreie \
                      Getränke.",
                    unit := "Index, 2015 = 100" }),
  ("energy-prices", { name := "Haushaltsenergiepreise",
                      description := "Verbraucherpreise für Strom, Gas und andere Brennstoffe für \
                        die Wohnung.",
                      unit := "Index, 2015 = 100" }),
  ("net-earnings", { name := "Nettoverdienst beim Durchschnittslohn",
                     description := "Jährlicher Nettoverdienst einer alleinstehenden Person ohne \
                       Kinder mit dem Durchschnittslohn, in Euro (jeweilige Preise).",
                     unit := "EUR im Jahr" }),
  ("net-earnings-family", { name := "Nettoverdienst einer Familie beim Durchschnittslohn",
                            description := "Jährlicher Nettoverdienst, einschließlich Kindergeld, \
                              eines Paares mit zwei Kindern und einem Verdiener mit dem \
                              Durchschnittslohn, in Euro (jeweilige Preise).",
                            unit := "EUR im Jahr" }),
  -- Incomes and earnings
  ("median-income", { name := "Medianeinkommen",
                      description := "Median des jährlichen Einkommens nach Steuern und \
                        Sozialleistungen, bedarfsgewichtet, in Euro (jeweilige \
                        Preise).",
                      unit := "EUR im Jahr", group := "Median" }),
  incomePercentileDe "income-p10" "10. Perzentil",
  incomePercentileDe "income-p25" "25. Perzentil",
  incomePercentileDe "income-p75" "75. Perzentil",
  incomePercentileDe "income-p90" "90. Perzentil",
  incomePercentileDe "income-p95" "95. Perzentil",
  incomePercentileDe "income-p99" "99. Perzentil",
  earningsPercentileDe "earnings-p10" "10. Perzentil",
  earningsPercentileDe "earnings-p50" "Median",
  earningsPercentileDe "earnings-p90" "90. Perzentil",
  -- The guaranteed minimum
  ("poverty-threshold", { name := "Armutsgefährdungsschwelle, alleinlebende Person",
                          description := "60 % des Medians des Einkommens nach Steuern und \
                            Sozialleistungen, bedarfsgewichtet: Die Statistik \
                            zählt eine alleinlebende Person mit weniger als armutsgefährdet. Im \
                            Monat, in Euro (jeweilige Preise).",
                          unit := "EUR im Monat" }),
  ("poverty-threshold-family", { name := "Armutsgefährdungsschwelle, Paar mit zwei Kindern",
                                 description := "Die Armutsgefährdungsschwelle für zwei \
                                   Erwachsene mit zwei Kindern unter 14 Jahren, im Monat, in Euro \
                                   (jeweilige Preise).",
                                 unit := "EUR im Monat" }),
  ("standard-rate", { name := "Regelbedarf, alleinstehende Person",
                      description := "Das Mindesteinkommen, das der Staat einer alleinstehenden \
                        Person ohne Arbeit garantiert, ohne die Kosten der Unterkunft: bis 2004 \
                        Sozialhilfe, ab 2005 Arbeitslosengeld II, ab 2023 Bürgergeld. Miete und \
                        Heizung zahlt der Staat zusätzlich. Im Monat, in Euro (jeweilige Preise), \
                        aus dem Steuer- und Sozialleistungsmodell der OECD.",
                      unit := "EUR im Monat" }),
  ("minimum-income-single", { name := "Mindesteinkommen mit Unterkunft, alleinstehende Person",
                              description := "Der Regelbedarf einer alleinstehenden Person ohne \
                                Arbeit, mit den Kosten der Unterkunft, die er trägt, wie die OECD \
                                sie modelliert. Im Monat, in Euro (jeweilige Preise).",
                              unit := "EUR im Monat" }),
  ("minimum-income-family", { name := "Mindesteinkommen mit Unterkunft, Paar mit zwei Kindern",
                              description := "Das Mindesteinkommen eines Paares ohne Arbeit mit \
                                zwei Kindern im Alter von vier und sechs Jahren, mit Kindergeld \
                                und Kosten der Unterkunft, wie die OECD es modelliert. Im Monat, \
                                in Euro (jeweilige Preise).",
                              unit := "EUR im Monat" }),
  ("minimum-income-adequacy", { name := "Mindesteinkommen im Verhältnis zum Median",
                                description := "Das Mindesteinkommen einer alleinstehenden \
                                  Person ohne Arbeit, einschließlich der Unterkunft, als Anteil \
                                  am Median des Haushaltseinkommens nach Steuern und \
                                  Sozialleistungen: wie weit das Minimum unter der Mitte liegt.",
                                unit := "% des Medianeinkommens" }),
  -- Housing
  ("housing-cost-overburden", { name := "Wohnkosten über 40 % des Einkommens",
                                description := "Anteil der Menschen, deren Haushalt mehr als \
                                  40 % seines Einkommens nach Steuern und Sozialleistungen für \
                                  das Wohnen ausgibt.",
                                unit := "%", group := "alle" }),
  overburdenDe "housing-overburden-q1" "ärmstes Fünftel" "ärmsten Fünftel",
  overburdenDe "housing-overburden-q2" "zweites Fünftel" "zweiten Fünftel",
  overburdenDe "housing-overburden-q3" "mittleres Fünftel" "mittleren Fünftel",
  overburdenDe "housing-overburden-q4" "viertes Fünftel" "vierten Fünftel",
  overburdenDe "housing-overburden-q5" "reichstes Fünftel" "reichsten Fünftel",
  housingShareDe "housing-cost-share" "alle" "alle",
  housingShareDe "housing-cost-share-poor" "armutsgefährdete Menschen"
    "armutsgefährdete Menschen",
  housingShareDe "housing-cost-share-others" "Menschen über der Armutsgefährdungsschwelle"
    "Menschen über der Armutsgefährdungsschwelle",
  -- Pensions
  ("public-pension-spending", { name := "Öffentliche Rentenausgaben",
                                description := "Öffentliche Ausgaben für Geldleistungen an Ältere \
                                  und Hinterbliebene, als Anteil am BIP, wie die OECD sie für \
                                  alle ihre Mitglieder zählt (Beamtenpensionen eingeschlossen).",
                                unit := "% des BIP" }),
  ("private-pension-spending", { name := "Private Ausgaben für Alterssicherung",
                                 description := "Leistungen an Ältere und Hinterbliebene aus \
                                   privaten Systemen, verpflichtenden und freiwilligen \
                                   (betriebliche und private Altersvorsorge), als Anteil am BIP.",
                                 unit := "% des BIP" }),
  ("old-age-dependency", { name := "Menschen ab 65 je 100 im erwerbsfähigen Alter",
                           description := "Menschen ab 65 Jahren je 100 Menschen von 15 bis 64 \
                             Jahren.",
                           unit := "je 100 von 15 bis 64 Jahren" }),
  ("old-age-relative-income", { name := "Relatives Einkommen der Menschen ab 66",
                                description := "Einkommen nach Steuern und Sozialleistungen, \
                                  bedarfsgewichtet, der Menschen ab 66 Jahren, als \
                                  Anteil an dem der gesamten Bevölkerung.",
                                unit := "% des Einkommens der Bevölkerung" }),
  ("median-income-oecd", { name := "Medianeinkommen (OECD)",
                           description := "Median des Einkommens nach Steuern und \
                             Sozialleistungen, bedarfsgewichtet, der gesamten \
                             Bevölkerung, in Landeswährung (jeweilige Preise): Die Hälfte der \
                             Menschen hat mehr, die Hälfte weniger.",
                           unit := "Landeswährung" }),
  ("median-income-66", { name := "Medianeinkommen der Menschen ab 66",
                         description := "Median des Einkommens nach Steuern und Sozialleistungen, \
                           bedarfsgewichtet, der Menschen über 65 Jahren, in \
                           Landeswährung (jeweilige Preise).",
                         unit := "Landeswährung" }),
  ("old-age-poverty", { name := "Armut der Menschen ab 66",
                        description := "Anteil der Menschen ab 66 Jahren mit weniger als der \
                          Hälfte des Medians des Einkommens nach Steuern und Sozialleistungen, \
                          bedarfsgewichtet.",
                        unit := "%" }),
  ("pension-replacement-rate", { name := "Nettoersatzquote (Pflichtsysteme)",
                                 description := "Die Nettorente aus Pflichtsystemen eines Mannes, \
                                   der 2024 mit 22 Jahren und dem Durchschnittsverdienst zu \
                                   arbeiten beginnt, als Anteil an seinem Nettoverdienst vor dem \
                                   Ruhestand.",
                                 unit := "% des Nettoverdiensts" }),
  ("pension-replacement-rate-voluntary",
    { name := "Nettoersatzquote (mit freiwilligen Systemen)",
      description := "Wie bei den Pflichtsystemen, aber zuzüglich der im Land üblichen \
        freiwilligen betrieblichen oder privaten Altersvorsorge.",
      unit := "% des Nettoverdiensts" }),
  ("pension-assets", { name := "Vorsorgevermögen",
                       description := "Für den Ruhestand zurückgelegtes Vermögen, in \
                         Pensionsfonds, Versicherungsverträgen, Pensionsrückstellungen der \
                         Unternehmen und anderen Formen, als Anteil am BIP.",
                       unit := "% des BIP" }),
  oldAgeIncomeDe "old-age-income-public" "staatlichen Renten und Sozialleistungen",
  oldAgeIncomeDe "old-age-income-occupational" "Betriebsrenten",
  oldAgeIncomeDe "old-age-income-capital" "Ersparnissen und Vermögen",
  oldAgeIncomeDe "old-age-income-work" "Arbeit",
  ("compensation-of-employees", { name := "Lohnsumme",
                                  description := "Alle Löhne und Gehälter der Volkswirtschaft, \
                                    mit den Sozialbeiträgen der Arbeitgeber, in Millionen der \
                                    Landeswährung (jeweilige Preise): das Arbeitnehmerentgelt der \
                                    Volkswirtschaftlichen Gesamtrechnungen. Renten, die aus den \
                                    laufenden Löhnen gezahlt werden, stammen aus dieser Summe.",
                                  unit := "Millionen, Landeswährung" }),
  ("average-wage", { name := "Durchschnittlicher Jahreslohn",
                     description := "Durchschnittlicher Bruttojahreslohn je \
                       Vollzeitäquivalent in der Gesamtwirtschaft, in Landeswährung (jeweilige \
                       Preise), wie die OECD ihn aus den Volkswirtschaftlichen Gesamtrechnungen \
                       ermittelt: Löhne und Gehälter, ohne die Sozialbeiträge der Arbeitgeber.",
                     unit := "Landeswährung im Jahr" }),
  ("gdp-current", { name := "BIP, jeweilige Preise",
                    description := "Bruttoinlandsprodukt in Landeswährung, jeweilige Preise: was \
                      im Land erzeugt wird, von Inländern und von Grenzpendlern aus dem Ausland.",
                    unit := "Landeswährung" }),
  ("gni-current", { name := "Bruttonationaleinkommen, jeweilige Preise",
                    description := "Bruttonationaleinkommen in Landeswährung, jeweilige Preise: \
                      das BIP abzüglich der Einkommen, die ins Ausland gehen, etwa der Gewinne \
                      ausländischer Unternehmen und der Löhne der Grenzpendler, zuzüglich der \
                      Einkommen, die aus dem Ausland zufließen.",
                    unit := "Landeswährung" })]

/-- The indicators of the labour market, wages and poverty in German, as Destatis, the
Bundesagentur für Arbeit, Eurostat and the OECD name them. -/
def labourIndicatorsDe : Array (String × IndicatorText) := #[
  ("employment-rate-lfs",
    { name := "Erwerbstätigenquote (15–64, Arbeitskräfteerhebung)",
      description := "Erwerbstätige im Alter von 15 bis 64 Jahren als Anteil an allen Personen \
        dieses Alters, aus der Arbeitskräfteerhebung jedes Landes, wie die OECD sie harmonisiert. \
        Als erwerbstätig zählt, wer in der Berichtswoche mindestens eine Stunde gearbeitet hat; \
        ein Minijob zählt daher so viel wie eine Vollzeitstelle.",
      unit := "%" }),
  ("unemployment-rate-lfs",
    { name := "Erwerbslosenquote (15–64, Arbeitskräfteerhebung)",
      description := "Erwerbslose im Alter von 15 bis 64 Jahren als Anteil an den Erwerbspersonen \
        dieses Alters, nach der Definition der ILO, aus der Arbeitskräfteerhebung jedes Landes, \
        wie die OECD sie harmonisiert; für Deutschland der Mikrozensus, der 2005 auf eine über \
        das ganze Jahr verteilte Erhebung umgestellt wurde.",
      unit := "%" }),
  ("unemployment-rate-long",
    { name := "Registrierte Arbeitslosenquote",
      description := "Registrierte Arbeitslose als Anteil an den abhängigen zivilen \
        Erwerbspersonen (Bundesagentur für Arbeit): bis 1990 Westdeutschland, bis 1958 ohne das \
        Saarland; ab 1991 Deutschland. Höher als die Erwerbslosenquote nach der ILO, die auf \
        einer Befragung beruht.",
      unit := "%" }),
  ("registered-unemployed",
    { name := "Registrierte Arbeitslose",
      description := "Bei der öffentlichen Arbeitsverwaltung arbeitslos gemeldete Personen, \
        Jahresdurchschnitt, in Tausend (OECD, für Deutschland nach der Bundesagentur für Arbeit). \
        Ab 2005 zählen in Deutschland die erwerbsfähigen Bezieher von Arbeitslosengeld II mit, \
        von denen viele zuvor Sozialhilfe bezogen hatten und nicht arbeitslos gemeldet waren.",
      unit := "Tausend" }),
  ("long-term-unemployment-share",
    { name := "Langzeitarbeitslose",
      description := "Personen, die seit einem Jahr oder länger arbeitslos sind, als Anteil an \
        allen Arbeitslosen, aus der Arbeitskräfteerhebung (OECD).",
      unit := "% der Arbeitslosen" }),
  ("hours-per-worker",
    { name := "Arbeitsstunden je Erwerbstätigen",
      description := "Durchschnittlich tatsächlich geleistete Arbeitsstunden im Jahr je \
        Erwerbstätigen, Arbeitnehmer und Selbstständige, aus den Volkswirtschaftlichen \
        Gesamtrechnungen oder der Arbeitskräfteerhebung (OECD). Mehr Teilzeitarbeit senkt sie, \
        ohne dass jemand in seiner Stelle weniger arbeitet.",
      unit := "Stunden im Jahr" }),
  ("minijobs",
    { name := "Minijobs",
      description := "Ausschließlich geringfügig entlohnte Beschäftigte (Verdienst bis zu einer \
        Grenze, ab April 2003 400 € im Monat, ohne eigene Sozialbeiträge der Beschäftigten), am \
        30. Juni, in Tausend (Bundesagentur für Arbeit). Die Tabelle beginnt im Juni 2003, nach \
        der Minijob-Reform vom April 2003.",
      unit := "Tausend" }),
  ("agency-workers",
    { name := "Leiharbeitnehmer",
      description := "Leiharbeitnehmer Ende Juni, in Tausend (Bundesagentur für Arbeit): bis 2012 \
        aus den Meldungen der Verleiher, ab 2013 aus der Beschäftigungsstatistik, die jeden \
        Leiharbeitnehmer kennzeichnet.",
      unit := "Tausend" }),
  ("jobs-social-insurance",
    { name := "Sozialversicherungspflichtig Beschäftigte",
      description := "Sozialversicherungspflichtig Beschäftigte am 30. Juni, in Tausend \
        (Bundesagentur für Arbeit), nach der Revision von 2014 bis 1999 zurückgerechnet.",
      unit := "Tausend" }),
  ("registered-vacancies",
    { name := "Gemeldete Arbeitsstellen",
      description := "Bei der öffentlichen Arbeitsverwaltung gemeldete offene Stellen, \
        Jahresdurchschnitt, in Tausend (OECD, für Deutschland nach der Bundesagentur für Arbeit). \
        Die Betriebe melden ihr nur einen Teil ihrer offenen Stellen, in Deutschland etwa die \
        Hälfte.",
      unit := "Tausend" }),
  ("earnings-p90-p10",
    { name := "Verdienste, 90. zu 10. Perzentil",
      description := "Der Bruttoverdienst der vollzeitbeschäftigten Person am 90. Perzentil \
        geteilt durch den der Person am 10. Perzentil (Verdienstdatenbank der OECD). Teilzeit- \
        und Minijob-Beschäftigte sind nicht erfasst.",
      unit := "Verhältnis" }),
  ("earnings-p50-p10",
    { name := "Verdienste, Median zu 10. Perzentil",
      description := "Der Bruttoverdienst der vollzeitbeschäftigten Person in der Mitte (Median) \
        geteilt durch den der Person am 10. Perzentil (Verdienstdatenbank der OECD): wie weit das \
        untere Ende unter der Mitte liegt.",
      unit := "Verhältnis" }),
  ("earnings-p90-p50",
    { name := "Verdienste, 90. Perzentil zu Median",
      description := "Der Bruttoverdienst der vollzeitbeschäftigten Person am 90. Perzentil \
        geteilt durch den der Person in der Mitte (Median) (Verdienstdatenbank der OECD): wie \
        weit das obere Ende über der Mitte liegt.",
      unit := "Verhältnis" }),
  ("low-pay-incidence",
    { name := "Vollzeitbeschäftigte mit Niedriglohn",
      description := "Vollzeitbeschäftigte, die weniger als zwei Drittel des Medians der \
        Bruttoverdienste der Vollzeitbeschäftigten verdienen, als Anteil an allen \
        Vollzeitbeschäftigten (Verdienstdatenbank der OECD). Teilzeit- und \
        Minijob-Beschäftigte sind nicht erfasst, anders als beim Niedriglohnanteil der \
        Verdienststrukturerhebung.",
      unit := "% der Vollzeitbeschäftigten" }),
  ("low-wage-share",
    { name := "Beschäftigte mit Niedriglohn",
      description := "Anteil der Beschäftigten, die weniger als zwei Drittel des nationalen \
        Medians des Bruttostundenverdiensts verdienen, aus der Verdienststrukturerhebung, die \
        alle vier Jahre stattfindet.",
      unit := "% der Beschäftigten" }),
  ("real-average-wage",
    { name := "Durchschnittlicher Jahreslohn, real",
      description := "Durchschnittlicher Bruttojahreslohn je Vollzeitäquivalent in der \
        Gesamtwirtschaft, in US-Dollar zu konstanten Preisen und Kaufkraftparitäten des letzten \
        Basisjahres der OECD, sodass sich Jahre wie Länder vergleichen lassen.",
      unit := "USD, konstante Preise und KKP" }),
  ("bargaining-coverage",
    { name := "Tarifbindung",
      description := "Beschäftigte, für die ein Tarifvertrag gilt, als Anteil an allen \
        Beschäftigten mit dem Recht auf Tarifverhandlungen (Datenbank ICTWSS von OECD und AIAS).",
      unit := "% der Beschäftigten" }),
  ("poverty-risk-rate",
    { name := "Armutsgefährdungsquote",
      description := "Anteil der Menschen, deren Einkommen nach Steuern und Sozialleistungen, \
        bedarfsgewichtet, unter 60 % des nationalen Medians liegt.",
      unit := "%" }),
  ("poverty-rate-unemployed",
    { name := "Armutsgefährdungsquote der Arbeitslosen",
      description := "Anteil der Menschen ab 16 Jahren, die im Vorjahr überwiegend arbeitslos \
        waren und deren Einkommen nach Steuern und Sozialleistungen, \
        bedarfsgewichtet, unter 60 % des nationalen Medians liegt. Bis 2001 aus dem Europäischen \
        Haushaltspanel, ab 2005 aus EU-SILC; für Deutschland veröffentlicht Eurostat nur einige \
        Jahre von EU-SILC nach dem Erwerbsstatus.",
      unit := "%" }),
  ("involuntary-part-time",
    { name := "Unfreiwillige Teilzeit",
      description := "Personen, die in Teilzeit arbeiten, weil sie keine Vollzeitstelle finden \
        konnten, als Anteil an allen Teilzeitbeschäftigten, aus der Arbeitskräfteerhebung (OECD).",
      unit := "% der Teilzeitbeschäftigten" }),
  ("exports-share",
    { name := "Exporte",
      description := "Exporte von Waren und Dienstleistungen als Anteil am BIP (Weltbank, aus den \
        Volkswirtschaftlichen Gesamtrechnungen).",
      unit := "% des BIP" }),
  ("working-age-share",
    { name := "Menschen im erwerbsfähigen Alter",
      description := "Menschen im Alter von 15 bis 64 Jahren als Anteil an der gesamten \
        Bevölkerung (Weltbank).",
      unit := "% der Bevölkerung" }),
  ("employment-rate-60-64",
    { name := "Erwerbstätigenquote (60–64)",
      description := "Erwerbstätige im Alter von 60 bis 64 Jahren als Anteil an allen Personen \
        dieses Alters.",
      unit := "%" })]

/-- The indicators the reforms and events are read against, in German. -/
def reformIndicatorsDe : Array (String × IndicatorText) := #[
  ("gdp-growth",
    { name := "BIP-Wachstum",
      description := "Jährliche Veränderung des Bruttoinlandsprodukts, preisbereinigt. Vor 1961 \
        aus den langen Reihen von Destatis für Westdeutschland, in Preisen von 1991.",
      unit := "%" }),
  ("inflation",
    { name := "Inflation",
      description := "Jährliche Veränderung der Verbraucherpreise. Vor 1960 aus den langen Reihen \
        von Destatis für Westdeutschland: der Preisindex für die Lebenshaltung von \
        4-Personen-Arbeitnehmerhaushalten, vor 1962 der einzige Index.",
      unit := "%" }),
  ("military-expenditure",
    { name := "Militärausgaben",
      description := "Militärausgaben als Anteil am BIP (SIPRI): was der Staat für seine \
        Streitkräfte ausgibt, ein Maß dafür, wie bedroht er sich fühlte.",
      unit := "% des BIP" }),
  ("gdp-per-capita",
    { name := "BIP je Einwohner",
      description := "Bruttoinlandsprodukt je Einwohner, in US-Dollar zu Preisen von 2015.",
      unit := "USD (Preise von 2015)" }),
  ("unemployment-rate",
    { name := "Erwerbslosenquote",
      description := "Erwerbslose als Anteil an allen Erwerbspersonen, nach der Definition und \
        Schätzung der ILO.",
      unit := "%" }),
  ("youth-unemployment-rate",
    { name := "Jugenderwerbslosenquote",
      description := "Erwerbslose im Alter von 15–24 Jahren als Anteil an allen Erwerbspersonen \
        dieses Alters.",
      unit := "%" }),
  ("employment-rate",
    { name := "Erwerbstätigenquote (20–64)",
      description := "Erwerbstätige im Alter von 20–64 Jahren als Anteil an allen Personen \
        dieses Alters.",
      unit := "%" }),
  ("employment-rate-65-69",
    { name := "Erwerbstätigenquote (65–69)",
      description := "Erwerbstätige im Alter von 65 bis 69 Jahren als Anteil an allen Personen \
        dieses Alters.",
      unit := "%" }),
  ("female-labour-participation",
    { name := "Erwerbsquote der Frauen",
      description := "Frauen ab 15 Jahren, die erwerbstätig oder erwerbslos sind, als Anteil an \
        allen Frauen dieses Alters.",
      unit := "%" }),
  ("minimum-wage",
    { name := "Mindestlohn",
      description := "Der gesetzliche Mindestlohn je Monat, in Euro (jeweilige Preise); \
        zweimal im Jahr veröffentlicht.",
      unit := "EUR im Monat" }),
  ("severe-deprivation-rate",
    { name := "Erhebliche materielle und soziale Entbehrung",
      description := "Anteil der Menschen, die sich mindestens sieben von dreizehn Dingen nicht \
        leisten können, die die EU für ein angemessenes Leben als notwendig ansieht.",
      unit := "%" }),
  ("gini", { name := "Gini-Index der Einkommen",
             description := "Ungleichheit der Einkommen (0 = alle haben gleich viel, 100 = einer \
               hat alles), Schätzung der Weltbank.",
             unit := "Index" }),
  ("house-prices", { name := "Häuserpreisindex",
                     description := "Preise aller von Haushalten gekauften Wohnimmobilien, \
                       2015 = 100.",
                     unit := "Index, 2015 = 100" }),
  ("government-debt",
    { name := "Staatsschulden",
      description := "Bruttoschulden aller staatlichen Ebenen ohne ihre Schulden untereinander \
        (Maastricht-Abgrenzung), als Anteil am BIP.",
      unit := "% des BIP" }),
  ("government-balance",
    { name := "Finanzierungssaldo des Staates",
      description := "Überschuss (+) oder Defizit (−) aller staatlichen Ebenen, als Anteil am BIP.",
      unit := "% des BIP" }),
  ("tax-revenue",
    { name := "Steuereinnahmen des Zentralstaats",
      description := "An den Zentralstaat gezahlte Steuern als Anteil am BIP: ohne die Steuern \
        der Länder und Gemeinden und ohne Sozialbeiträge, daher weit unter der Steuerquote des \
        Staates insgesamt.",
      unit := "% des BIP, nur Zentralstaat" }),
  ("population",
    { name := "Bevölkerung",
      description := "Die im Land lebenden Menschen, geschätzt zur Jahresmitte. Polity teilt \
        andere Reihen durch sie, um sie je Einwohner zu zeigen.",
      unit := "Personen" }),
  ("fertility-rate",
    { name := "Geburtenrate",
      description := "Die Zahl der Kinder, die eine Frau bekäme, wenn sie in jedem Alter ihrer \
        fruchtbaren Jahre Kinder nach den altersspezifischen Geburtenziffern des betreffenden Jahres bekäme \
        (zusammengefasste Geburtenziffer).",
      unit := "Kinder je Frau" }),
  ("net-migration",
    { name := "Wanderungssaldo",
      description := "Zuzüge abzüglich Fortzüge im Jahr, wie die nationalen statistischen Ämter \
        sie zählen (Eurostat: Einwanderung abzüglich Auswanderung). Für Länder, die Eurostat \
        nicht erfasst, der Wert der Weltbank, der für die letzten Jahre eine Schätzung der World \
        Population Prospects der Vereinten Nationen ist.",
      unit := "Personen" }),
  ("health-expenditure",
    { name := "Gesundheitsausgaben",
      description := "Laufende Gesundheitsausgaben, öffentliche und private, als Anteil am BIP.",
      unit := "% des BIP" }),
  ("out-of-pocket-health",
    { name := "Selbstzahlungen der privaten Haushalte",
      description := "Gesundheitsausgaben, die die Haushalte selbst zahlen, als Anteil an den \
        laufenden Gesundheitsausgaben.",
      unit := "% der Gesundheitsausgaben" }),
  ("pension-expenditure",
    { name := "Öffentliche Ausgaben für Altersrenten",
      description := "Ausgaben aller staatlichen Ebenen für das Alter (COFOG 10.2), als Anteil \
        am BIP.",
      unit := "% des BIP" }),
  ("poverty-rate-families",
    { name := "Armutsgefährdungsquote der Haushalte mit Kindern",
      description := "Anteil der Menschen in Haushalten mit abhängigen Kindern, die \
        armutsgefährdet sind.",
      unit := "%" }),
  ("poverty-rate-childless",
    { name := "Armutsgefährdungsquote der Haushalte ohne Kinder",
      description := "Anteil der Menschen in Haushalten ohne abhängige Kinder, die \
        armutsgefährdet sind.",
      unit := "%" }),
  ("poverty-rate-65plus",
    { name := "Armutsgefährdungsquote ab 65 Jahren",
      description := "Anteil der Menschen ab 65 Jahren, die armutsgefährdet sind.",
      unit := "%" }),
  ("co2-per-capita",
    { name := "CO₂-Emissionen je Einwohner",
      description := "Kohlendioxidausstoß je Einwohner, ohne Landnutzung.",
      unit := "t CO₂ je Einwohner" }),
  ("renewable-energy-share",
    { name := "Anteil erneuerbarer Energien",
      description := "Erneuerbare Energien als Anteil am gesamten Endenergieverbrauch.",
      unit := "%" }),
  ("renewable-heating",
    { name := "Erneuerbare Energien für Wärme und Kälte",
      description := "Erneuerbare Energien als Anteil an der für Heizen und Kühlen verbrauchten \
        Energie.",
      unit := "%" })]

/-- The countries' names in German. -/
def countriesDe : Array (String × String) := #[
  ("DE", "Deutschland"), ("AT", "Österreich"), ("AU", "Australien"), ("BE", "Belgien"),
  ("CA", "Kanada"), ("CH", "Schweiz"), ("CL", "Chile"), ("CZ", "Tschechien"), ("DK", "Dänemark"),
  ("EE", "Estland"), ("ES", "Spanien"), ("FI", "Finnland"), ("FR", "Frankreich"),
  ("GB", "Vereinigtes Königreich"), ("GR", "Griechenland"), ("HU", "Ungarn"), ("IE", "Irland"),
  ("IL", "Israel"), ("IS", "Island"), ("IT", "Italien"), ("JP", "Japan"), ("KR", "Korea"),
  ("LT", "Litauen"), ("LU", "Luxemburg"), ("LV", "Lettland"), ("NL", "Niederlande"),
  ("NO", "Norwegen"), ("NZ", "Neuseeland"), ("PL", "Polen"), ("PT", "Portugal"),
  ("SE", "Schweden"), ("SI", "Slowenien"), ("SK", "Slowakei"), ("US", "Vereinigte Staaten")]

/-- The indicators of the health analysis in German, as Eurostat, the OECD and Destatis name
them. -/
def healthIndicatorsDe : Array (String × IndicatorText) := #[
  ("activity-limitation",
    { name := "Im Alltag eingeschränkt",
      description := "Anteil der Personen ab 16 Jahren, die angeben, seit mindestens sechs Monaten durch ein gesundheitliches Problem bei Tätigkeiten des normalen Alltagslebens eingeschränkt oder stark eingeschränkt zu sein (der Global Activity Limitation Indicator der EU-SILC). Die Antworten hängen vom Wortlaut der Frage in jeder Sprache ab und davon, wie sie gestellt wird: in Deutschland seit 2020 meist auf einem Fragebogen oder online, im Rahmen des Mikrozensus.",
      unit := "%" }),
  ("good-health",
    { name := "Gesundheit gut oder sehr gut",
      description := "Anteil der Personen ab 16 Jahren, die ihre Gesundheit als gut oder sehr gut bezeichnen, aus der EU-SILC.",
      unit := "%" }),
  ("health-administration-pps",
    { name := "Verwaltung",
      description := "Steuerung des Gesundheitssystems und seiner Finanzierung: Ministerien, Krankenversicherungen.",
      unit := "KKS je Einwohner" }),
  ("health-ambulatory-centres-pps",
    { name := "Ambulante Gesundheitszentren",
      description := "Ausgaben für Zentren, in denen mehrere Arten von Leistungserbringern gemeinsam ambulant behandeln, etwa Polikliniken und Dialysezentren.",
      unit := "KKS je Einwohner" }),
  ("health-ambulatory-pps",
    { name := "Arztpraxen und ambulante Einrichtungen",
      description := "Ausgaben für Praxen von Ärzten, Zahnärzten und anderen Gesundheitsberufen sowie für ambulante Pflegedienste.",
      unit := "KKS je Einwohner" }),
  ("health-ancillary-pps",
    { name := "Nebenleistungen",
      description := "Laboruntersuchungen, bildgebende Verfahren und Krankentransporte, soweit sie nicht Teil einer Behandlung sind.",
      unit := "KKS je Einwohner" }),
  ("health-ancillary-providers-pps",
    { name := "Erbringer von Nebenleistungen",
      description := "Ausgaben für eigenständige Labore, radiologische Praxen und Zentren sowie Krankentransport- und Rettungsdienste.",
      unit := "KKS je Einwohner" }),
  ("health-appliance-retailers-pps",
    { name := "Einzelhandel mit medizinischen Hilfsmitteln",
      description := "Ausgaben für Augenoptiker, Hörakustiker und andere Verkäufer langlebiger medizinischer Güter.",
      unit := "KKS je Einwohner" }),
  ("health-appliances-pps",
    { name := "Therapeutische Hilfsmittel",
      description := "Brillen, Hörgeräte, Rollstühle und andere langlebige medizinische Güter.",
      unit := "KKS je Einwohner" }),
  ("health-covid-testing-pps",
    { name := "COVID-19-Tests und Kontaktnachverfolgung",
      description := "Die nachrichtliche Position der Gesundheitsausgabenrechnung bei Eurostat für die Kosten der Tests und der Kontaktnachverfolgung bei COVID-19 (HCCOV.2), gleich unter welcher Funktion sie verbucht sind; in KKS je Einwohner.",
      unit := "KKS je Einwohner" }),
  ("health-covid-vaccination-pps",
    { name := "COVID-19-Impfung",
      description := "Die nachrichtliche Position der Gesundheitsausgabenrechnung bei Eurostat für die Kosten der Impfung gegen COVID-19 (HCCOV.3), gleich unter welcher Funktion sie verbucht sind; in KKS je Einwohner.",
      unit := "KKS je Einwohner" }),
  ("health-day-care-pps",
    { name := "Tagesbehandlung",
      description := "Kurative und rehabilitative Behandlung von Patienten, die am selben Tag aufgenommen und entlassen werden.",
      unit := "KKS je Einwohner" }),
  ("health-dental-pps",
    { name := "Zahnärztliche Behandlung",
      description := "Ambulante Behandlung durch Zahnärzte, mit dem dabei eingesetzten Zahnersatz und den Zahnspangen.",
      unit := "KKS je Einwohner" }),
  ("health-dental-practices-pps",
    { name := "Zahnarztpraxen",
      description := "Ausgaben für Zahnarztpraxen.",
      unit := "KKS je Einwohner" }),
  ("health-general-outpatient-pps",
    { name := "Allgemeinmedizinische ambulante Behandlung",
      description := "Ambulante Behandlung durch Allgemein- und Hausärzte.",
      unit := "KKS je Einwohner" }),
  ("health-home-care-pps",
    { name := "Häusliche Behandlung",
      description := "Kurative und rehabilitative Behandlung in der Wohnung des Patienten.",
      unit := "KKS je Einwohner" }),
  ("health-home-care-providers-pps",
    { name := "Ambulante Pflegedienste",
      description := "Ausgaben für Dienste, die Menschen zu Hause pflegen und behandeln.",
      unit := "KKS je Einwohner" }),
  ("health-hospitals-pps",
    { name := "Krankenhäuser",
      description := "Ausgaben für alles, was Krankenhäuser leisten.",
      unit := "KKS je Einwohner" }),
  ("health-imaging-pps",
    { name := "Bildgebende Verfahren",
      description := "Röntgen, Schnittbilder und andere bildgebende Leistungen, die gesondert abgerechnet werden, außerhalb eines Krankenhausaufenthalts.",
      unit := "KKS je Einwohner" }),
  ("health-inpatient-pps",
    { name := "Stationäre Behandlung",
      description := "Kurative und rehabilitative Behandlung von Patienten, die über Nacht oder länger ins Krankenhaus aufgenommen werden.",
      unit := "KKS je Einwohner" }),
  ("health-insurers-pps",
    { name := "Versicherungen und Verwaltung",
      description := "Ausgaben für die Träger der Gesundheitsfinanzierung: Ministerien, soziale und private Krankenversicherungen.",
      unit := "KKS je Einwohner" }),
  ("health-laboratory-pps",
    { name := "Laborleistungen",
      description := "Laboruntersuchungen, die gesondert abgerechnet werden, außerhalb eines Krankenhausaufenthalts.",
      unit := "KKS je Einwohner" }),
  ("health-long-term-care-pps",
    { name := "Langzeitpflege (Gesundheit)",
      description := "Der gesundheitsbezogene Teil der Langzeitpflege: die Pflege von Menschen, die über lange Zeit auf Hilfe angewiesen sind.",
      unit := "KKS je Einwohner" }),
  ("health-medical-nondurables-pps",
    { name := "Sonstige medizinische Verbrauchsgüter",
      description := "Verbandsmittel, Spritzen, Teststreifen und andere nicht langlebige medizinische Güter, außerhalb eines Krankenhausaufenthalts gekauft.",
      unit := "KKS je Einwohner" }),
  ("health-medical-practices-pps",
    { name := "Arztpraxen",
      description := "Ausgaben für die Praxen von Allgemein- und Fachärzten.",
      unit := "KKS je Einwohner" }),
  ("health-otc-medicines-pps",
    { name := "Nicht verschreibungspflichtige Arzneimittel",
      description := "Ohne Rezept gekaufte Arzneimittel, außerhalb eines Krankenhausaufenthalts.",
      unit := "KKS je Einwohner" }),
  ("health-other-outpatient-pps",
    { name := "Sonstige ambulante Behandlung",
      description := "Ambulante kurative Behandlung, die nicht allgemeinmedizinisch, zahnärztlich oder fachärztlich ist: Physiotherapie, Psychotherapie, Hebammen und andere Gesundheitsberufe.",
      unit := "KKS je Einwohner" }),
  ("health-other-practitioners-nac",
    { name := "Sonstige Gesundheitsberufe, insgesamt",
      description := "Ausgaben für die Praxen von Physiotherapeuten, Psychotherapeuten, Hebammen und anderen Gesundheitsberufen, die keine Ärzte sind, in Millionen der Landeswährung (jeweilige Preise).",
      unit := "Mio. Landeswährung" }),
  ("health-other-practitioners-pps",
    { name := "Sonstige Gesundheitsberufe",
      description := "Ausgaben für die Praxen von Physiotherapeuten, Psychotherapeuten, Hebammen und anderen Gesundheitsberufen, die keine Ärzte sind.",
      unit := "KKS je Einwohner" }),
  ("health-other-retailers-pps",
    { name := "Sonstiger Einzelhandel mit medizinischen Gütern",
      description := "Ausgaben für medizinische Güter, die bei anderen Verkäufern als Apotheken und dem Hilfsmittelhandel gekauft werden.",
      unit := "KKS je Einwohner" }),
  ("health-out-of-pocket",
    { name := "Direkt von den Haushalten gezahlt",
      description := "Der Anteil der Gesundheitsausgaben, den die Haushalte bei der Behandlung selbst zahlen.",
      unit := "% der Gesundheitsausgaben" }),
  ("health-outpatient-pps",
    { name := "Ambulante Behandlung",
      description := "Kurative und rehabilitative Behandlung von Patienten, die nicht aufgenommen werden: Arztpraxen, Zahnärzte, Krankenhausambulanzen.",
      unit := "KKS je Einwohner" }),
  ("health-outpatient-rehabilitation-pps",
    { name := "Ambulante Rehabilitation",
      description := "Rehabilitative Behandlung von Patienten, die nicht aufgenommen werden.",
      unit := "KKS je Einwohner" }),
  ("health-pharmaceuticals-pps",
    { name := "Arzneimittel",
      description := "Arzneimittel und andere nicht langlebige medizinische Güter, außerhalb eines Krankenhausaufenthalts gekauft.",
      unit := "KKS je Einwohner" }),
  ("health-pharmacies-pps",
    { name := "Apotheken",
      description := "Ausgaben für das, was Apotheken verkaufen.",
      unit := "KKS je Einwohner" }),
  ("health-prescribed-medicines-pps",
    { name := "Verschriebene Arzneimittel",
      description := "Auf Rezept gekaufte Arzneimittel, außerhalb eines Krankenhausaufenthalts.",
      unit := "KKS je Einwohner" }),
  ("health-prevention-detection-pps",
    { name := "Früherkennung von Krankheiten",
      description := "Programme zur Früherkennung von Krankheiten (HC.6.3), etwa Krebsfrüherkennung; in KKS je Einwohner.",
      unit := "KKS je Einwohner" }),
  ("health-prevention-enterprises-pps",
    { name := "Prävention, von Arbeitgebern gezahlt",
      description := "Prävention (HC.6), die Unternehmen für ihre Beschäftigten zahlen (HF.2.3), vor allem die arbeitsmedizinische Betreuung; in KKS je Einwohner.",
      unit := "KKS je Einwohner" }),
  ("health-prevention-government-pps",
    { name := "Prävention, vom Staat gezahlt",
      description := "Prävention (HC.6), die über staatliche Systeme gezahlt wird (HF.1.1): Bund, Länder und Gemeinden, darunter der öffentliche Gesundheitsdienst; in KKS je Einwohner.",
      unit := "KKS je Einwohner" }),
  ("health-prevention-households-pps",
    { name := "Prävention, von den Haushalten gezahlt",
      description := "Prävention (HC.6), die die Haushalte direkt zahlen (HF.3); in KKS je Einwohner.",
      unit := "KKS je Einwohner" }),
  ("health-prevention-immunisation-pps",
    { name := "Impfprogramme",
      description := "Impfungen in organisierten Programmen (HC.6.2), der Impfstoff und seine Verabreichung; Impfungen außerhalb eines Programms werden meist als kurative Behandlung gezählt. In KKS je Einwohner.",
      unit := "KKS je Einwohner" }),
  ("health-prevention-information-pps",
    { name := "Information, Aufklärung und Beratung",
      description := "Präventionsprogramme der Information, Aufklärung und Beratung (HC.6.1): Kampagnen gegen Rauchen, Alkohol und Drogen, Beratung zur Ernährung und zur Gesundheit von Müttern und Kindern; in KKS je Einwohner.",
      unit := "KKS je Einwohner" }),
  ("health-prevention-insurance-pps",
    { name := "Prävention, von Pflichtversicherungen gezahlt",
      description := "Prävention (HC.6), die über Pflichtkrankenversicherungen gezahlt wird (HF.1.2 und HF.1.3), in Deutschland vor allem die gesetzliche Krankenversicherung; in KKS je Einwohner.",
      unit := "KKS je Einwohner" }),
  ("health-prevention-monitoring-pps",
    { name := "Überwachung des Gesundheitszustands",
      description := "Programme, die die Gesundheit gesunder Menschen überwachen (HC.6.4): Gesundheitsuntersuchungen, Schwangerschafts- und Kindervorsorge, schulärztliche Dienste und arbeitsmedizinische Betreuung; in KKS je Einwohner.",
      unit := "KKS je Einwohner" }),
  ("health-prevention-nac",
    { name := "Prävention, Landeswährung",
      description := "Prävention (SHA-Funktion HC.6) je Einwohner, in Landeswährung (jeweilige Preise).",
      unit := "Landeswährung je Einwohner" }),
  ("health-prevention-pps",
    { name := "Prävention",
      description := "Prävention (SHA-Funktion HC.6): Programme, deren Hauptzweck es ist, Krankheiten zu verhüten oder früh zu erkennen, etwa Aufklärungskampagnen, Impfungen, Früherkennungsuntersuchungen, Gesundheitsuntersuchungen und die Überwachung von Krankheiten, in Kaufkraftstandards je Einwohner (jeweilige Preise). Prävention in einer gewöhnlichen Sprechstunde und vorbeugende Arzneimittel werden als kurative Behandlung und als medizinische Güter gezählt.",
      unit := "KKS je Einwohner" }),
  ("health-prevention-share",
    { name := "Prävention, Anteil an den Gesundheitsausgaben",
      description := "Prävention (SHA-Funktion HC.6) als Anteil an den laufenden Gesundheitsausgaben.",
      unit := "% der Gesundheitsausgaben" }),
  ("health-prevention-surveillance-pps",
    { name := "Epidemiologische Überwachung und Krankheitsbekämpfung",
      description := "Programme der epidemiologischen Überwachung sowie der Risiko- und Krankheitsbekämpfung (HC.6.5): die Beobachtung übertragbarer und anderer Krankheiten, die Eindämmung von Ausbrüchen und in der Pandemie ein Großteil der Tests und der Kontaktnachverfolgung; in KKS je Einwohner.",
      unit := "KKS je Einwohner" }),
  ("health-residential-pps",
    { name := "Pflegeheime",
      description := "Ausgaben für stationäre Einrichtungen der Langzeitpflege.",
      unit := "KKS je Einwohner" }),
  ("health-retail-pps",
    { name := "Apotheken und sonstiger Einzelhandel",
      description := "Ausgaben für das, was Apotheken und andere Einzelhändler medizinischer Güter verkaufen.",
      unit := "KKS je Einwohner" }),
  ("health-specialised-outpatient-pps",
    { name := "Fachärztliche ambulante Behandlung",
      description := "Ambulante Behandlung durch Fachärzte, in eigener Praxis oder in Krankenhausambulanzen.",
      unit := "KKS je Einwohner" }),
  ("health-spending-nac",
    { name := "Gesundheitsausgaben je Einwohner, Landeswährung",
      description := "Laufende Gesundheitsausgaben, öffentliche und private, je Einwohner, in Landeswährung (jeweilige Preise): das Gegenstück zum Durchschnittslohn.",
      unit := "Landeswährung je Einwohner" }),
  ("health-spending-pps",
    { name := "Gesundheitsausgaben je Einwohner",
      description := "Laufende Gesundheitsausgaben, öffentliche und private, je Einwohner, in Kaufkraftstandards: Euro, bereinigt um das Preisniveau jedes Landes.",
      unit := "KKS je Einwohner" }),
  ("health-transport-pps",
    { name := "Krankentransport",
      description := "Rettungswagen und andere Patiententransporte, einschließlich des Rettungsdienstes.",
      unit := "KKS je Einwohner" }),
  ("healthy-life-years",
    { name := "Gesunde Lebensjahre bei Geburt",
      description := "Jahre, die ein Neugeborenes ohne Einschränkung bei Alltagstätigkeiten leben würde, nach der europäischen Erhebung über Einkommen und Lebensbedingungen.",
      unit := "Jahre" }),
  ("healthy-life-years-65",
    { name := "Gesunde Lebensjahre mit 65",
      description := "Jahre, die eine Person mit 65 Jahren noch ohne Einschränkung bei Alltagstätigkeiten leben würde.",
      unit := "Jahre" }),
  ("hospital-beds",
    { name := "Krankenhausbetten",
      description := "Betten in Krankenhäusern, je 100.000 Einwohner.",
      unit := "je 100.000" }),
  ("hospital-stay",
    { name := "Durchschnittliche Verweildauer im Krankenhaus",
      description := "Tage, die ein stationärer Patient im Durchschnitt zur kurativen Behandlung im Krankenhaus bleibt.",
      unit := "Tage" }),
  ("life-expectancy",
    { name := "Lebenserwartung bei Geburt",
      description := "Jahre, die ein Neugeborenes leben würde, wenn die Sterberaten dieses Jahres in jedem Alter sein ganzes Leben lang gälten.",
      unit := "Jahre" }),
  ("life-expectancy-65",
    { name := "Lebenserwartung mit 65",
      description := "Jahre, die eine Person mit 65 Jahren noch leben würde, wenn die Sterberaten dieses Jahres in jedem Alter für den Rest ihres Lebens gälten.",
      unit := "Jahre" }),
  ("preventable-mortality",
    { name := "Durch Prävention vermeidbare Sterblichkeit",
      description := "Todesfälle vor dem Alter von 75 Jahren, die durch Prävention und öffentliche Gesundheit hätten vermieden werden können, je 100.000 Einwohner, altersstandardisiert.",
      unit := "je 100.000" }),
  ("psychotherapy-public",
    { name := "Psychotherapie, von der öffentlichen Versicherung gezahlt",
      description := "Was die gesetzliche oder soziale Krankenversicherung für ambulante Psychotherapie zahlt, in Millionen der Landeswährung (jeweilige Preise), aus nationalen Quellen, die jeweils etwas anderes zählen. Deutschland: das Konto der gesetzlichen Krankenversicherung für Psychotherapie außerhalb der ärztlichen Budgets, aus dem psychologische Psychotherapeuten und Kinder- und Jugendlichenpsychotherapeuten und auch psychotherapeutisch tätige Ärzte bezahlt werden. Schweiz: die psychologische Psychotherapie, die die obligatorische Krankenpflegeversicherung seit 2022 auf ärztliche Anordnung bezahlt, in Praxen und in Spitalambulatorien. Österreich: was die Sozialversicherungsträger für Psychotherapie ausgaben, als Sachleistung und als Zuschuss zu dem, was Patienten selbst zahlen.",
      unit := "Mio. Landeswährung" }),
  ("remedies-public",
    { name := "Heilmittel, von der gesetzlichen Krankenversicherung gezahlt",
      description := "Was die gesetzliche Krankenversicherung in Deutschland für ärztlich verordnete Physiotherapie, Ergotherapie, Stimm-, Sprech- und Sprachtherapie, Podologie und Ernährungstherapie (Heilmittel) zahlt, in Millionen Euro (jeweilige Preise).",
      unit := "Mio. Landeswährung" }),
  ("sick-leave",
    { name := "Krankheitsbedingte Fehlzeiten",
      description := "Wochen krankheitsbedingter Abwesenheit je Vollzeitbeschäftigten und Jahr, aus Arbeitskräfteerhebungen: was abhängig Beschäftigte, die üblicherweise Vollzeit arbeiten, über ihre krankheitsbedingte Abwesenheit in der Berichtswoche der Erhebung angeben, ganze und angebrochene Wochen zusammen, wie die OECD sie zusammenstellt. Die Angaben stammen nicht aus den Unterlagen von Versicherungen oder Arbeitgebern. Weder mehr noch weniger ist an sich besser: Die Entgeltfortzahlung und ihre Regeln unterscheiden sich zwischen den Ländern, und wer krank arbeitet, ist dadurch nicht gesünder. Die deutsche Erhebung ging 2020 im Mikrozensus auf, was eine Lücke und einen Bruch in ihrer Reihe hinterlässt.",
      unit := "Wochen im Jahr" }),
  ("treatable-mortality",
    { name := "Behandelbare Sterblichkeit",
      description := "Todesfälle vor dem Alter von 75 Jahren, die eine rechtzeitige und wirksame Gesundheitsversorgung hätte vermeiden können, je 100.000 Einwohner, altersstandardisiert.",
      unit := "je 100.000" }),
  ("unmet-medical-cost",
    { name := "Ungedeckter Bedarf an ärztlicher Untersuchung, Kosten",
      description := "Anteil der Personen ab 16 Jahren, die im vergangenen Jahr eine ärztliche Untersuchung gebraucht, aber nicht erhalten haben, weil sie zu teuer war.",
      unit := "%" }),
  ("unmet-medical-distance",
    { name := "Ungedeckter Bedarf an ärztlicher Untersuchung, Entfernung",
      description := "Anteil der Personen ab 16 Jahren, die im vergangenen Jahr eine ärztliche Untersuchung gebraucht, aber nicht erhalten haben, weil der Weg zu weit war.",
      unit := "%" }),
  ("unmet-medical-needs",
    { name := "Ungedeckter Bedarf an ärztlicher Untersuchung",
      description := "Anteil der Personen ab 16 Jahren, die im vergangenen Jahr eine ärztliche Untersuchung gebraucht, aber nicht erhalten haben, weil sie zu teuer war, der Weg zu weit oder die Wartezeit zu lang.",
      unit := "%" }),
  ("unmet-medical-needs-poorest",
    { name := "Ungedeckter Bedarf an ärztlicher Untersuchung, ärmstes Fünftel",
      description := "Dasselbe für das Fünftel der Bevölkerung mit den niedrigsten Einkommen.",
      unit := "%" }),
  ("unmet-medical-waiting",
    { name := "Ungedeckter Bedarf an ärztlicher Untersuchung, Wartezeit",
      description := "Anteil der Personen ab 16 Jahren, die im vergangenen Jahr eine ärztliche Untersuchung gebraucht, aber nicht erhalten haben, weil die Wartezeit zu lang war.",
      unit := "%" }),
  ("physicians",
    { name := "Praktizierende Ärzte",
      description := "Ärzte, die Patienten behandeln, je 100.000 Einwohner.",
      unit := "je 100.000" }),
  ("nurses",
    { name := "Praktizierende Pflegekräfte",
      description := "Pflegekräfte, die Patienten versorgen, je 100.000 Einwohner.",
      unit := "je 100.000" })]

/-- A mean score of PISA in German: the subject, and the subject after "in" (`im Lesen`). -/
private def pisaDe (id subject inSubject : String) : String × IndicatorText :=
  (id, { name := s!"PISA {subject}",
         description := s!"Durchschnittliche Punktzahl der 15-Jährigen {inSubject} in den \
           PISA-Tests der OECD, die alle drei Jahre stattfinden (2022 ein Jahr später). Die OECD \
           hat die Skala so festgelegt, dass ihre Mitglieder im Durchschnitt 500 Punkte erreichten.",
         unit := "PISA-Punkte" })

/-- The share of low achievers in a subject of PISA in German, the subject after "in". -/
private def lowAchieversDe (id inSubject : String) : String × IndicatorText :=
  (id, { name := s!"Leistungsschwache Schüler {inSubject}",
         description := s!"Anteil der 15-Jährigen unter Kompetenzstufe 2 {inSubject} bei PISA: \
           Sie können das Gelernte in einfachen Alltagssituationen nicht anwenden.",
         unit := "%" })

/-- A party's share in the polls in German: its name, its name in the genitive, and its group. -/
private def pollDe (id party genitive group : String) : String × IndicatorText :=
  (id, { name := s!"Umfragen: {party}",
         description := s!"Anteil {genitive} in veröffentlichten Umfragen zur nächsten \
           Bundestagswahl, gemittelt über die Umfragen jedes Monats (DAWUM).",
         unit := "% der Wahlabsichten", group })

/-- Offences of a category recorded by the police in German. -/
private def recordedDe (id name genitive : String) : String × IndicatorText :=
  (id, { name := s!"Polizeilich erfasste {name}",
         description := s!"Von der Polizei erfasste Fälle {genitive}, je 100.000 Einwohner. Die \
           Zahl hängt davon ab, was angezeigt und wie es von der Polizei erfasst wird, nicht nur \
           davon, was geschieht.",
         unit := "je 100.000 Einwohner" })

/-- The indicators of the analyses of crises and of state and society in German, as Destatis,
Eurostat, the OECD and the providers name them. -/
def societyIndicatorsDe : Array (String × IndicatorText) := #[
  -- Crises
  ("gdp-growth",
    { name := "BIP-Wachstum",
      description := "Jährliche Veränderung des Bruttoinlandsprodukts, preisbereinigt. Vor 1961 \
        aus den langen Reihen von Destatis für Westdeutschland, in Preisen von 1991.",
      unit := "%" }),
  ("inflation",
    { name := "Inflation",
      description := "Jährliche Veränderung der Verbraucherpreise. Vor 1960 aus den langen Reihen \
        von Destatis für Westdeutschland: der Preisindex für die Lebenshaltung von \
        4-Personen-Arbeitnehmerhaushalten, vor 1962 der einzige Index.",
      unit := "%" }),
  ("youth-unemployment-long",
    { name := "Jugenderwerbslosenquote (OECD)",
      description := "Erwerbslose im Alter von 15–24 Jahren als Anteil an den Erwerbspersonen \
        dieses Alters, aus der Arbeitskräfteerhebung (OECD), ab 1970: vor 1991 Westdeutschland.",
      unit := "%" }),
  ("military-expenditure",
    { name := "Militärausgaben",
      description := "Militärausgaben als Anteil am BIP (SIPRI): was der Staat für seine \
        Streitkräfte ausgibt, ein Maß dafür, wie bedroht er sich fühlte.",
      unit := "% des BIP" }),
  ("youth-confidence",
    { name := "Junge Menschen, die zuversichtlich in die Zukunft der Gesellschaft blicken \
        (15–24, West)",
      description := "Anteil der 15- bis 24-Jährigen in Westdeutschland, die die Zukunft der \
        Gesellschaft eher zuversichtlich als düster sehen, in den Shell Jugendstudien 1981–2010 \
        (ohne Unentschiedene). Aus dem „Zeitreihenvergleich zur Einschätzung der \
        gesellschaftlichen Zukunft“ der 16. Studie (2010, TNS Infratest), wiedergegeben vom \
        LVR-Landesjugendamt Rheinland (Seite 23): Ein Exemplar beim Herausgeber war online nicht \
        zu finden. Die Werte 1981–2006 stehen auch in der Studie von 2006 (Jugend 2006, S. 101). \
        Die Wellen sind nach dem Jahr der Studie datiert; die von 1992, 1997 und 2000 wurden im \
        Jahr davor erhoben.",
      unit := "% der 15- bis 24-Jährigen" }),
  ("youth-confidence-12-25",
    { name := "Junge Menschen, die zuversichtlich in die Zukunft der Gesellschaft blicken (12–25)",
      description := "Anteil der 12- bis 25-Jährigen in Deutschland, die die Zukunft der \
        Gesellschaft zuversichtlich sehen, aus den Zusammenfassungen der Shell Jugendstudien 2006 \
        (S. 2, die auch den Wert von 2002 nennt), 2015 (S. 3), 2019 (S. 20) und 2024 (S. 26). \
        Nicht vergleichbar mit der Reihe der 15- bis 24-Jährigen im Westen.",
      unit := "% der 12- bis 25-Jährigen" }),
  ("youth-suicide-rate",
    { name := "Suizidrate, 15–24",
      description := "Suizide von Menschen im Alter von 15–24 Jahren je 100.000 Menschen dieses Alters, \
        aus der Mortalitätsdatenbank der WHO: bis 1990 Westdeutschland (bis 1961 ohne \
        West-Berlin), ab 1991 Deutschland. Die Klassifikation der Todesursachen änderte sich 1968, \
        1979 und 1998. Die Dateien der WHO enthalten keine Rate nach 2020: Die deutschen \
        Sterbefälle von 2021 und 2022 sind mit unterdrückten kleinen Fallzahlen und ohne \
        Bevölkerung veröffentlicht.",
      unit := "je 100.000 im Alter von 15–24" }),
  -- Business
  ("business-births",
    { name := "Unternehmensgründungen",
      description := "Im Jahr gegründete Unternehmen in Industrie, Baugewerbe und \
        marktbestimmten Dienstleistungen, ohne Entstehung durch Fusion oder Wechsel der \
        Rechtsform.",
      unit := "Unternehmen" }),
  ("business-birth-rate",
    { name := "Gründungsrate",
      description := "Neu gegründete Unternehmen als Anteil an allen im Jahr aktiven Unternehmen.",
      unit := "% der aktiven Unternehmen" }),
  ("business-survival-3y",
    { name := "Neugründungen, die nach drei Jahren noch aktiv sind",
      description := "Anteil der drei Jahre zuvor gegründeten Unternehmen, die noch aktiv sind.",
      unit := "% der drei Jahre zuvor gegründeten Unternehmen" }),
  ("business-survival-5y",
    { name := "Neugründungen, die nach fünf Jahren noch aktiv sind",
      description := "Anteil der fünf Jahre zuvor gegründeten Unternehmen, die noch aktiv sind. \
        Für Deutschland seit dem Wechsel der Quelle 2021 noch nicht veröffentlicht.",
      unit := "% der fünf Jahre zuvor gegründeten Unternehmen" }),
  ("economic-sentiment",
    { name := "Indikator der wirtschaftlichen Einschätzung",
      description := "Monatlicher Index der Europäischen Kommission, der das Vertrauen von \
        Industrie, Dienstleistern, Einzelhandel, Baugewerbe und Verbrauchern zusammenfasst; 100 \
        ist der langjährige Durchschnitt. In Deutschland führt das ifo Institut die \
        Unternehmensumfragen durch.",
      unit := "Index, langjähriger Durchschnitt = 100" }),
  ("industry-confidence",
    { name := "Vertrauensindikator für die Industrie",
      description := "Monatlicher Saldo der Antworten der Hersteller zu Auftragsbestand, \
        Lagerbeständen und erwarteter Produktion: positive minus negative Antworten.",
      unit := "Saldo der Antworten, Punkte" }),
  ("services-confidence",
    { name := "Vertrauensindikator für Dienstleistungen",
      description := "Monatlicher Saldo der Antworten von Dienstleistungsunternehmen zur \
        Geschäftslage und zur vergangenen und erwarteten Nachfrage.",
      unit := "Saldo der Antworten, Punkte" }),
  ("consumer-confidence",
    { name := "Verbrauchervertrauen",
      description := "Monatlicher Saldo der Antworten der Haushalte zu ihrer finanziellen Lage, \
        zur allgemeinen Wirtschaftslage und zu größeren Anschaffungen, rückblickend und \
        erwartet.",
      unit := "Saldo der Antworten, Punkte" }),
  -- Education
  pisaDe "pisa-maths" "Mathematik" "in Mathematik",
  pisaDe "pisa-reading" "Lesen" "im Lesen",
  pisaDe "pisa-science" "Naturwissenschaften" "in den Naturwissenschaften",
  lowAchieversDe "pisa-low-maths" "in Mathematik",
  lowAchieversDe "pisa-low-reading" "im Lesen",
  lowAchieversDe "pisa-low-science" "in den Naturwissenschaften",
  ("early-leavers",
    { name := "Frühzeitige Schul- und Ausbildungsabgänger",
      description := "Anteil der 18- bis 24-Jährigen, die höchstens einen Abschluss der \
        Sekundarstufe I haben und sich nicht in Bildung oder Ausbildung befinden.",
      unit := "%" }),
  ("neet-rate",
    { name := "Junge Menschen weder in Beschäftigung noch in Bildung oder Ausbildung",
      description := "Anteil der 15- bis 29-Jährigen, die weder erwerbstätig sind noch sich in \
        Bildung oder Ausbildung befinden.",
      unit := "%" }),
  ("tertiary-attainment",
    { name := "Tertiärer Bildungsabschluss, 25- bis 34-Jährige",
      description := "Anteil der 25- bis 34-Jährigen mit tertiärem Abschluss: ein \
        Hochschulabschluss, ein Meister- oder Technikerabschluss oder gleichwertig (ISCED 5–8).",
      unit := "%" }),
  -- Democracy
  ("electoral-democracy",
    { name := "Index der elektoralen Demokratie",
      description := "Index von V-Dem dafür, wie weit die Bürger ihre Regierenden in freien und \
        fairen Wahlen bestimmen, in denen alle Erwachsenen wählen dürfen, mit Vereinigungs- und \
        Meinungsfreiheit, von 0 bis 1. Für Deutschland sind die Jahre 1949–1990 die Werte \
        Westdeutschlands.",
      unit := "Index, 0–1" }),
  ("liberal-democracy",
    { name := "Index der liberalen Demokratie",
      description := "Index von V-Dem für freie und faire Wahlen, Vereinigungs- und \
        Meinungsfreiheit, bürgerliche Freiheiten, Rechtsstaatlichkeit und die Kontrolle der \
        Exekutive, von 0 bis 1, nach dem Urteil von Fachleuten für jedes Land. Für Deutschland \
        sind die Jahre 1949–1990 die Werte Westdeutschlands.",
      unit := "Index, 0–1" }),
  ("corruption-perceptions",
    { name := "Korruptionswahrnehmungsindex",
      description := "Bewertung von Transparency International, wie korrupt der öffentliche \
        Sektor erscheint, von 0 (sehr korrupt) bis 100 (sehr sauber); vergleichbar ab 2012.",
      unit := "Punkte, 0–100" }),
  ("press-freedom",
    { name := "Pressefreiheit",
      description := "Rangliste der Pressefreiheit von Reporter ohne Grenzen, von 0 bis 100 \
        (ein höherer Wert bedeutet mehr Freiheit), aus fünf Teilwerten: dem politischen, wirtschaftlichen, rechtlichen \
        und gesellschaftlichen Umfeld und der Sicherheit von Journalisten. Vergleichbar ab 2022, \
        als sich die Methode änderte.",
      unit := "Punkte, 0–100" }),
  ("journalist-safety",
    { name := "Sicherheit von Journalisten",
      description := "Der Teilwert Sicherheit der Rangliste der Pressefreiheit von RSF, von 0 bis \
        100: körperliche Angriffe, Festnahmen, Drohungen und Schikanen gegen Journalisten und der \
        Schutz, den der Staat ihnen gewährt.",
      unit := "Punkte, 0–100" }),
  ("voter-turnout",
    { name := "Wahlbeteiligung bei nationalen Wahlen",
      description := "Abgegebene Stimmen als Anteil der Wahlberechtigten bei Wahlen zum \
        nationalen Parlament (V-Dem).",
      unit := "% der Wahlberechtigten" }),
  -- Polls
  pollDe "poll-cdu-csu" "CDU/CSU" "der CDU/CSU" "CDU/CSU",
  pollDe "poll-afd" "AfD" "der AfD" "AfD",
  pollDe "poll-spd" "SPD" "der SPD" "SPD",
  pollDe "poll-greens" "Grüne" "der Grünen" "Grüne",
  pollDe "poll-left" "Linke" "der Linken" "Linke",
  pollDe "poll-bsw" "BSW" "des BSW" "BSW",
  pollDe "poll-fdp" "FDP" "der FDP" "FDP",
  pollDe "poll-others" "Sonstige" "der sonstigen Parteien" "Sonstige",
  -- Crime
  ("homicide-rate",
    { name := "Tötungsrate",
      description := "Opfer vorsätzlicher Tötungsdelikte je 100.000 Einwohner (UNODC).",
      unit := "je 100.000 Einwohner" }),
  recordedDe "recorded-assault" "gefährliche und schwere Körperverletzungen" "gefährlicher und schwerer Körperverletzung",
  recordedDe "recorded-sexual-violence" "sexuelle Gewalt" "sexueller Gewalt",
  recordedDe "recorded-robbery" "Raubdelikte" "von Raub",
  recordedDe "recorded-burglary" "Wohnungseinbrüche" "von Wohnungseinbruch",
  recordedDe "recorded-theft" "Diebstähle" "von Diebstahl",
  recordedDe "recorded-fraud" "Betrugsdelikte" "von Betrug",
  recordedDe "recorded-cybercrime" "Angriffe auf Computersysteme" "von Angriffen auf Computersysteme"]

/-- The table of indicator texts of a language. -/
def indicatorTexts : Locale → Array (String × IndicatorText)
  | .en => #[]
  | .de => indicatorsDe ++
      labourIndicatorsDe ++
      healthIndicatorsDe ++
      reformIndicatorsDe ++
      societyIndicatorsDe ++
      overviewIndicatorsDe

/-- The table of country names of a language. -/
def countryNames : Locale → Array (String × String)
  | .en => #[]
  | .de => countriesDe

/-- An indicator in a language, and whether its words are the English ones for want of a
translation. -/
def localize (l : Locale) (i : Indicator) : Indicator × Bool :=
  if l == .en then (i, false) else
  match (indicatorTexts l).find? (·.1 == i.id) with
  | some (_, t) => ({ i with name := t.name, description := t.description, unit := t.unit,
                             group := if t.group.isEmpty then i.group else some t.group }, false)
  | none => ({ i with fallback := some true }, true)

/-- A country in a language: its name there, or the English one. -/
def localizeCountry (l : Locale) (c : Country) : Country :=
  match (countryNames l).find? (·.1 == c.code) with
  | some (_, n) => { c with name := n }
  | none => c

end Polity.Catalog
