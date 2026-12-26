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
         description := s!"Jährliches Einkommen nach Steuern und Sozialleistungen, nach der \
           Haushaltsgröße gewichtet, am {group}: das Einkommen, unter dem dieser Prozentsatz der \
           Menschen liegt, etwa ein Zehntel beim 10. Perzentil. In Euro (jeweilige Preise).",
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
                        Sozialleistungen, nach der Haushaltsgröße gewichtet, in Euro (jeweilige \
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
                            Sozialleistungen, nach der Haushaltsgröße gewichtet: Die Statistik \
                            zählt eine alleinlebende Person mit weniger als armutsgefährdet. Im \
                            Monat, in Euro (jeweilige Preise).",
                          unit := "EUR im Monat" }),
  ("poverty-threshold-family", { name := "Armutsgefährdungsschwelle, Paar mit zwei Kindern",
                                 description := "Die Armutsgefährdungsschwelle für zwei \
                                   Erwachsene mit zwei Kindern unter 14 Jahren, im Monat, in Euro \
                                   (jeweilige Preise).",
                                 unit := "EUR im Monat" }),
  ("standard-rate", { name := "Regelsatz, alleinstehende Person",
                      description := "Das Mindesteinkommen, das der Staat einer alleinstehenden \
                        Person ohne Arbeit garantiert, ohne die Kosten der Unterkunft: bis 2004 \
                        Sozialhilfe, ab 2005 Arbeitslosengeld II, ab 2023 Bürgergeld. Miete und \
                        Heizung zahlt der Staat zusätzlich. Im Monat, in Euro (jeweilige Preise), \
                        aus dem Steuer- und Sozialleistungsmodell der OECD.",
                      unit := "EUR im Monat" }),
  ("minimum-income-single", { name := "Mindesteinkommen mit Unterkunft, alleinstehende Person",
                              description := "Der Regelsatz einer alleinstehenden Person ohne \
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
                                description := "Einkommen nach Steuern und Sozialleistungen, nach \
                                  der Haushaltsgröße gewichtet, der Menschen ab 66 Jahren, als \
                                  Anteil an dem der gesamten Bevölkerung.",
                                unit := "% des Einkommens der Bevölkerung" }),
  ("median-income-oecd", { name := "Medianeinkommen (OECD)",
                           description := "Median des Einkommens nach Steuern und \
                             Sozialleistungen, nach der Haushaltsgröße gewichtet, der gesamten \
                             Bevölkerung, in Landeswährung (jeweilige Preise): Die Hälfte der \
                             Menschen hat mehr, die Hälfte weniger.",
                           unit := "Landeswährung" }),
  ("median-income-66", { name := "Medianeinkommen der Menschen ab 66",
                         description := "Median des Einkommens nach Steuern und Sozialleistungen, \
                           nach der Haushaltsgröße gewichtet, der Menschen über 65 Jahren, in \
                           Landeswährung (jeweilige Preise).",
                         unit := "Landeswährung" }),
  ("old-age-poverty", { name := "Armut der Menschen ab 66",
                        description := "Anteil der Menschen ab 66 Jahren mit weniger als der \
                          Hälfte des Medians des Einkommens nach Steuern und Sozialleistungen, \
                          nach der Haushaltsgröße gewichtet.",
                        unit := "%" }),
  ("pension-replacement-rate", { name := "Rente im Verhältnis zum Verdienst (Pflichtsysteme)",
                                 description := "Die Nettorente aus Pflichtsystemen eines Mannes, \
                                   der 2024 mit 22 Jahren und dem Durchschnittsverdienst zu \
                                   arbeiten beginnt, als Anteil an seinem Nettoverdienst vor dem \
                                   Ruhestand.",
                                 unit := "% des Nettoverdiensts" }),
  ("pension-replacement-rate-voluntary",
    { name := "Rente im Verhältnis zum Verdienst (mit freiwilligen Systemen)",
      description := "Wie bei den Pflichtsystemen, aber zuzüglich der im Land üblichen \
        freiwilligen betrieblichen oder privaten Altersvorsorge.",
      unit := "% des Nettoverdiensts" }),
  ("pension-assets", { name := "Vermögen der Altersvorsorge",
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
        nach der Haushaltsgröße gewichtet, unter 60 % des nationalen Medians liegt.",
      unit := "%" }),
  ("poverty-rate-unemployed",
    { name := "Armutsgefährdungsquote der Arbeitslosen",
      description := "Anteil der Menschen ab 16 Jahren, die im Vorjahr überwiegend arbeitslos \
        waren und deren Einkommen nach Steuern und Sozialleistungen, nach der Haushaltsgröße \
        gewichtet, unter 60 % des nationalen Medians liegt. Bis 2001 aus dem Europäischen \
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

/-- The table of indicator texts of a language. -/
def indicatorTexts : Locale → Array (String × IndicatorText)
  | .en => #[]
  | .de => indicatorsDe ++ labourIndicatorsDe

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
