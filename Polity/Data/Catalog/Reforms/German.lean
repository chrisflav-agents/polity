import Polity.Data.Reform
import Polity.I18n

/-!
# Reforms and events in German

The words of `Polity.Catalog.DE.reforms` and `Polity.Catalog.DE.crises` in German, by the id of
the reform or event: its title, what it does, the labels of its links, its comparisons and what
was expected of it, each in the order of the English. Its native title, date, indicators and
links stay. The tests check that every reform has German words and that each list has as many
entries as the English one.
-/

namespace Polity.Catalog

/-- What one expectation of a reform says, in another language. -/
structure ExpectationText where
  claim : String
  /-- The size expected, if the English gives one. -/
  size : String := ""
  /-- The label of the source; empty keeps the English one. -/
  source : String := ""
  /-- The labels of the further sources, in order; an empty label keeps the English one. -/
  moreSources : Array String := #[]

/-- The words of a reform or event in another language. -/
structure ReformText where
  title : String
  summary : String
  /-- The labels of the links, in order; an empty label keeps the English one (`SGB II`). -/
  links : Array String := #[]
  /-- The label and description of each comparison, in order. -/
  comparisons : Array (String × String) := #[]
  expectations : Array ExpectationText := #[]
  /-- How the event meets the rule of its crisis domain, if it is a crisis. -/
  basis : String := ""

namespace DE

private def ucdpDe (years : String) : String :=
  s!"UCDP/PRIO verzeichnet einen Krieg (mindestens 1.000 Kampftote in einem Jahr) {years}."

private def economicBasisDe : String :=
  "Benennt die Wirtschaftskrise, die die Reihen um das Ereignis zeigen."

private def bmf2026De : String := "Bundesministerium der Finanzen, 2. September 2026"
private def minimumWage2026De : String := "Bundesregierung, Mindestlohn 2027, 21. Dezember 2026"
private def bmgDe : String :=
  "Bundesministerium für Gesundheit, FAQ zum GKV-Beitragssatzstabilisierungsgesetz"
private def co2Price2027De : String := "Bundestag, hib 692/2026, 8. September 2026"
private def bundestagMarch2026De : String := "Bundestag, 5. März 2026"

/-- The reforms and events of Germany in German, by id. -/
def reformsDe : Array (String × ReformText) := #[
  ("reunification-1990", {
    title := "Wiedervereinigung"
    summary := "Die DDR trat der Bundesrepublik bei. Vor 1991 umfasst jede Reihe für \
      Deutschland entweder nur Westdeutschland oder eine Schätzung für Gesamtdeutschland." }),
  ("eeg-2000", {
    title := "Erneuerbare-Energien-Gesetz"
    summary := "Garantierte für zwanzig Jahre feste Vergütungen für ins Netz eingespeisten Strom \
      aus erneuerbaren Energien, bezahlt über eine Umlage auf den Strompreis."
    links := #["EEG (aktuelle Fassung)"] }),
  ("income-tax-reform-2001", {
    title := "Steuerreform 2000"
    summary := "Senkte die Einkommensteuersätze in Stufen von 2001 bis 2005, den \
      Spitzensteuersatz von 51 % auf 42 % und den Eingangssteuersatz von 22,9 % auf 15 %, und \
      senkte den Körperschaftsteuersatz auf 25 %." }),
  ("euro-cash-2002", {
    title := "Einführung des Euro-Bargelds"
    summary := "Euro-Banknoten und -Münzen ersetzten die D-Mark; als Buchgeld galt der Euro \
      schon seit 1999." }),
  ("hartz-iv-2005", {
    title := "Hartz IV"
    summary := "Führte die Arbeitslosenhilfe und die Sozialhilfe für Erwerbsfähige zu einer \
      Leistung für Bedürftige zusammen (Arbeitslosengeld II), mit strengeren Pflichten, Arbeit \
      anzunehmen; der letzte Schritt der Hartz-Reformen der Agenda 2010."
    links := #[""] }),
  ("vat-increase-2007", {
    title := "Mehrwertsteuererhöhung auf 19 %"
    summary := "Der Regelsatz der Umsatzsteuer stieg von 16 % auf 19 %."
    links := #[""] }),
  ("parental-allowance-2007", {
    title := "Elterngeld"
    summary := "Ersetzte das pauschale Erziehungsgeld durch eine Leistung von 67 % des \
      vorherigen Nettoeinkommens für bis zu zwölf Monate, oder vierzehn, wenn sich beide Eltern \
      beteiligen."
    links := #[""] }),
  ("debt-brake-2009", {
    title := "Schuldenbremse"
    summary := "Eine im Grundgesetz verankerte Obergrenze für die Defizite, bereinigt um die Wirkung von \
      Aufschwung und Abschwung (konjunkturbereinigt): 0,35 % des BIP für den Bund ab 2016, keine \
      strukturelle Neuverschuldung der Länder ab 2020, \
      schrittweise eingeführt ab 2011."
    links := #["Grundgesetz, Artikel 115"] }),
  ("free-movement-2011", {
    title := "Arbeitnehmerfreizügigkeit für die Länder, die der EU 2004 beitraten"
    summary := "Die letzten Beschränkungen für Arbeitnehmer aus den Ländern, die der EU 2004 \
      beitraten, endeten." }),
  ("nuclear-phase-out-2011", {
    title := "Atomausstieg"
    summary := "Nach Fukushima verloren acht Reaktoren auf einmal ihre Betriebserlaubnis, und \
      das Gesetz legte Enddaten für die übrigen fest; die letzten drei gingen im April 2023 vom \
      Netz."
    links := #[""] }),
  ("pension-at-67-2012", {
    title := "Rente mit 67"
    summary := "Die Regelaltersgrenze begann, von 65 Jahren an zu steigen, erst um einen Monat je \
      Jahrgang, später um zwei, bis auf 67 Jahre für die ab 1964 Geborenen." }),
  ("childcare-entitlement-2013", {
    title := "Rechtsanspruch auf Kinderbetreuung ab dem ersten Lebensjahr"
    summary := "Jedes Kind hat vom vollendeten ersten Lebensjahr an einen Rechtsanspruch auf \
      einen Platz in der Kindertagesbetreuung."
    links := #[""] }),
  ("pension-at-63-2014", {
    title := "Rente mit 63 nach 45 Jahren"
    summary := "Wer 45 Beitragsjahre hat, kann mit 63 Jahren ohne Abschläge in Rente gehen." }),
  ("minimum-wage-2015", {
    title := "Gesetzlicher Mindestlohn"
    summary := "Ein gesetzlicher Mindestlohn für alle Branchen, 8,50 € je Stunde, seither auf \
      Empfehlung einer Kommission der Arbeitgeber und Gewerkschaften erhöht."
    links := #[""] }),
  ("rent-brake-2015", {
    title := "Mietpreisbremse"
    summary := "Wo ein Land den Wohnungsmarkt für angespannt erklärt, darf die Miete bei \
      Abschluss eines neuen Mietvertrags die ortsübliche Vergleichsmiete um höchstens 10 % \
      übersteigen."
    links := #[""] }),
  ("refugee-arrivals-2015", {
    title := "Flüchtlingszuwanderung"
    summary := "Deutschland nahm die in Ungarn festsitzenden Flüchtlinge auf; 2015 kamen rund \
      890.000 Asylsuchende."
    links := #["", ""]
    basis := "441.899 Asylerstanträge im Jahr 2015 und 722.370 im Jahr 2016 (BAMF)." }),
  ("skilled-immigration-2020", {
    title := "Fachkräfteeinwanderungsgesetz"
    summary := "Öffnete den Arbeitsmarkt für Arbeitskräfte von außerhalb der EU mit einer \
      Berufsausbildung, nicht nur für Hochschulabsolventen." }),
  ("covid-19-2020", {
    title := "COVID-19-Pandemie"
    summary := "Die ersten bundesweiten Kontaktbeschränkungen; Kurzarbeit und Hilfsprogramme \
      folgten."
    basis := "Die WHO erklärte am 11. März 2020 eine Pandemie und beendete am 5. Mai 2023 die \
      gesundheitliche Notlage." }),
  ("energy-price-shock-2022", {
    title := "Energiepreiskrise"
    summary := "Der russische Angriff auf die Ukraine und das Ende der russischen Gaslieferungen \
      trieben erst die Energie- und dann die Verbraucherpreise in die Höhe."
    basis := economicBasisDe }),
  ("minimum-wage-12-2022", {
    title := "Mindestlohn 12 €"
    summary := "Der Bundestag hob den Mindestlohn an der Kommission vorbei auf 12 € je Stunde an."
    links := #[""] }),
  ("citizens-income-2023", {
    title := "Bürgergeld"
    summary := "Löste das Arbeitslosengeld II ab: höhere Regelsätze, eine Karenzzeit für \
      Vermögen und Wohnkosten und Vorrang der Weiterbildung vor der Vermittlung in Arbeit."
    links := #[""] }),
  ("deutschlandticket-2023", {
    title := "Deutschlandticket"
    summary := "Eine Monatskarte für den gesamten öffentlichen Nah- und Regionalverkehr in \
      Deutschland, eingeführt zu 49 € im Monat."
    links := #[""] }),
  ("minimum-wage-2026-2027", {
    title := "Mindestlohn 13,90 € und 14,60 €"
    summary := "Auf Empfehlung der Mindestlohnkommission stieg der Mindestlohn im Januar 2026 \
      von 12,82 € auf 13,90 € je Stunde und steigt im Januar 2027 auf 14,60 €; die \
      Minijob-Grenze steigt mit, auf 633 € im Monat."
    links := #["", "Bundestag, Drucksache 21/1403 (der Beschluss der Kommission vom \
      27. Juni 2025)", minimumWage2026De]
    comparisons := #[
      ("Verdienst am 10. Perzentil im Verhältnis zum Median",
       "Bruttomonatsverdienst der Vollzeitbeschäftigten am 10. Perzentil in Prozent des Medians: \
        Ein Mindestlohn hebt das untere Ende an, nicht die Mitte."),
      ("Nettoäquivalenzeinkommen am 10. Perzentil im Verhältnis zum Median",
       "Einkommen nach Steuern und Sozialleistungen, bedarfsgewichtet, am 10. Perzentil in \
        Prozent des Medians.")]
    expectations := #[
      { claim := "Das Ziel: Die Mindestlohnkommission orientiert sich am Referenzwert der EU von \
          60 % des Bruttomedianlohns der Vollzeitbeschäftigten; die niedrigsten Löhne steigen \
          also zur Mitte hin."
        source := minimumWage2026De },
      { claim := "Einschätzung von Polity: ergibt sich, wenn das untere Ende zur Mitte aufschließt; die \
          Verdiensterhebung 2026 wird es zeigen." },
      { claim := "Umstritten: Arbeitgebernahe Ökonomen erwarten, dass einfache Arbeitsplätze \
          verloren gehen (Institut der deutschen Wirtschaft); Studien zur Einführung 2015 fanden \
          keine nennenswerte Wirkung auf die sozialversicherungspflichtige Beschäftigung, \
          weniger Minijobs und höchstens eine mäßig negative Wirkung auf die Beschäftigung \
          insgesamt (Mindestlohnkommission)."
        source := "Mindestlohnkommission, Fünfter Bericht zu den Auswirkungen des gesetzlichen \
          Mindestlohns, 2025"
        moreSources := #["Institut der deutschen Wirtschaft (IW), 27. Juni 2025"] }] }),
  ("grundsicherungsgeld-2026", {
    title := "Neue Grundsicherung"
    summary := "Löste das Bürgergeld ab: dieselben Regelsätze, aber strengere \
      Mitwirkungspflichten, eine Kürzung um 30 % bei Ablehnung von Arbeit, der Wegfall des \
      ganzen Regelsatzes bei wiederholter Ablehnung und eine niedrigere Grenze für das \
      Vermögen, das Leistungsbeziehende behalten dürfen."
    links := #[""]
    expectations := #[
      { claim := "Die Koalition: Strengere Pflichten bringen mehr Leistungsbeziehende in Arbeit."
        source := bundestagMarch2026De },
      { claim := "Umstritten: Sozialverbände warnen, die Sanktionen könnten in die \
          Wohnungslosigkeit führen (Diakonie), und fordern Unterstützung statt Druck (VdK); die \
          Koalition erwartet, dass Arbeit die Not verringert."
        source := "epd, Diakonie rügt von Misstrauen geprägte Reform, 5. März 2026"
        moreSources := #["ZDFheute, Sozialverbände kritisieren die Grundsicherung, 5. März 2026",
          bundestagMarch2026De] }] }),
  ("pension-package-2026", {
    title := "Rentenpaket und Aktivrente"
    summary := "Hält das Rentenniveau bis 2031 bei 48 % des Durchschnittsverdiensts und gibt ab \
      2027 mehr Entgeltpunkte für die Erziehung von Kindern, die vor 1992 geboren sind; seit \
      Januar 2026 sind bis zu 2.000 € im Monat, die nach Erreichen der Regelaltersgrenze \
      verdient werden, frei von Einkommensteuer."
    links := #["Bundestag, Drucksache 21/1929 (das Rentenpaket)"]
    comparisons := #[
      ("Erwerbstätigenquote der 65- bis 69-Jährigen im Verhältnis zu den 60- bis 64-Jährigen",
       "Die Erwerbstätigenquote der 65- bis 69-Jährigen abzüglich derjenigen der 60- bis \
        64-Jährigen: Die Steuerbefreiung gilt erst nach Erreichen der Regelaltersgrenze.")]
    expectations := #[
      { claim := "Das Ziel der Aktivrente: Freiwillig länger zu arbeiten soll sich lohnen."
        source := "Bundesministerium der Finanzen, 15. Oktober 2025" },
      { claim := "Der Gesetzentwurf: Das gehaltene Rentenniveau und die zusätzlichen \
          Entgeltpunkte kosten Geld, das die alte Formel gespart hätte."
        size := "rund 11 Mrd. € im Jahr 2031 für das Rentenniveau, rund 5 Mrd. € im Jahr ab \
          2027 für die zusätzlichen Entgeltpunkte" }] }),
  ("heating-law-2026", {
    title := "Gebäudemodernisierungsgesetz"
    summary := "Löste das Gebäudeenergiegesetz ab: Neue Heizungen müssen nicht mehr zu 65 % mit \
      erneuerbaren Energien betrieben werden, und ältere Gas- und Ölheizungen müssen nicht \
      ersetzt werden; eine Quote für klimaneutrale Brennstoffe soll folgen. Ein Gesetzentwurf \
      der Bundesregierung hält den CO₂-Preis auf Heiz- und Kraftstoffe 2027 in einem Korridor von 55 bis 65 € je Tonne und \
      verschiebt den EU-Emissionshandel für sie auf 2028."
    links := #["Bundesregierung, Das neue Gebäudemodernisierungsgesetz", co2Price2027De]
    expectations := #[
      { claim := "Kritiker: Das Gesetz hält fossile Heizungen am Leben (Deutsche Umwelthilfe); \
          die Koalition erwartet, dass Technologieoffenheit nicht schlechter abschneidet."
        source := "Deutsche Umwelthilfe, 10. Juli 2026" },
      { claim := "Der Gesetzentwurf der Bundesregierung: Ein in einem Korridor gehaltener \
          CO₂-Preis hält die Heizkosten bis 2028 niedrig; danach bestimmt ihn der \
          EU-Emissionshandel."
        source := co2Price2027De }] }),
  ("health-contribution-stabilisation-2027", {
    title := "Stabilisierung der Beitragssätze der Krankenversicherung"
    summary := "Damit die Beitragssätze stabil bleiben: Die Zuzahlungen für Arzneimittel und \
      Behandlungen steigen einmalig um rund 50 %, und die Beitragsbemessungsgrenze steigt um \
      300 € im Monat stärker als üblich."
    links := #["", bmgDe]
    expectations := #[
      { claim := "Bundesministerium für Gesundheit: Die Zuzahlungen steigen, die Patienten \
          tragen also einen größeren Teil der Kosten selbst."
        size := "Zuzahlungen rund 50 % höher"
        source := bmgDe },
      { claim := "Das Ziel: Die Ausgaben wachsen langsamer, als sie es sonst getan hätten, damit \
          die Beitragssätze stabil bleiben."
        source := "Bundesministerium für Gesundheit, 10. Juli 2026" }] }),
  ("income-tax-reform-2027", {
    title := "Einkommensteuerreform 2027"
    summary := "Hebt den Grundfreibetrag 2027 auf 12.564 € und 2028 auf 12.900 € an und das \
      Kindergeld von 259 € auf 267 € und dann 272 € im Monat je Kind. Seit dem 8. Oktober 2026 \
      im Bundestag; der Bundesrat muss zustimmen."
    links := #[bmf2026De]
    comparisons := #[
      ("Armutsgefährdung von Familien im Verhältnis zu Haushalten ohne Kinder",
       "Die Armutsgefährdungsquote in Haushalten mit Kindern abzüglich der in Haushalten ohne \
        Kinder: Höheres Kindergeld sollte den Abstand verringern.")]
    expectations := #[
      { claim := "Bundesministerium der Finanzen: ein höherer Grundfreibetrag und höheres \
          Kindergeld, insgesamt rund 10 Mrd. € Entlastung."
        size := "rund 10 Mrd. € im Jahr für alle Steuerpflichtigen"
        source := bmf2026De },
      { claim := "Einschätzung von Polity: ergibt sich aus dem höheren Kindergeld, wenn es arme Familien \
          erreicht (der Staat rechnet es auf die Grundsicherung an)." },
      { claim := "Bundesministerium der Finanzen: Die Entlastung bedeutet Einnahmen, auf die der \
          Staat verzichtet."
        size := "rund 10 Mrd. € im Jahr"
        source := bmf2026De }] }),
  -- The crises
  ("hungarian-uprising-1956", {
    title := "Ungarischer Volksaufstand"
    summary := "Die sowjetische Armee schlug den Aufstand in Ungarn nieder; der Westen griff \
      nicht ein."
    basis := ucdpDe "in Ungarn 1956" }),
  ("berlin-crisis-1961", {
    title := "Mauerbau und Berlin-Krise"
    summary := "Die DDR riegelte West-Berlin mit einer Mauer ab. Im Oktober standen sich \
      amerikanische und sowjetische Panzer am Checkpoint Charlie gegenüber."
    basis := "Amerikanische und sowjetische Panzer standen sich am 27. und 28. Oktober 1961 am \
      Checkpoint Charlie gegenüber." }),
  ("cuban-missile-crisis-1962", {
    title := "Kubakrise"
    summary := "Die Vereinigten Staaten entdeckten sowjetische Atomraketen auf Kuba und \
      blockierten die Insel, bis die Sowjetunion sie abzog."
    basis := "Die Vereinigten Staaten hoben die Bereitschaft ihrer Streitkräfte auf DEFCON 2 \
      an." }),
  ("yom-kippur-war-1973", {
    title := "Jom-Kippur-Krieg"
    summary := "Ägypten und Syrien griffen Israel an. Als die Sowjetunion mit einem Eingreifen \
      drohte, versetzten die Vereinigten Staaten ihre Streitkräfte in Alarmbereitschaft."
    basis := "Die Vereinigten Staaten hoben die Bereitschaft ihrer Streitkräfte am 24. und \
      25. Oktober 1973 auf DEFCON 3 an." }),
  ("cyprus-1974", {
    title := "Türkische Invasion Zyperns"
    summary := "Nach einem von der griechischen Junta unterstützten Putsch besetzte die Türkei \
      den Norden Zyperns."
    basis := ucdpDe "in Zypern 1974" }),
  ("yugoslav-wars-1991", {
    title := "Jugoslawienkriege"
    summary := "Jugoslawien zerfiel in Kriegen um Slowenien, Kroatien und Bosnien und \
      Herzegowina, bis zum Abkommen von Dayton im Dezember 1995."
    basis := ucdpDe "in Kroatien 1991, 1992 und 1995 und in Bosnien und Herzegowina von 1992 bis \
      1995" }),
  ("karabakh-war-1991", {
    title := "Erster Bergkarabachkrieg"
    summary := "Armenien und Aserbaidschan kämpften um Bergkarabach bis zu einem \
      Waffenstillstand 1994."
    basis := ucdpDe "in Aserbaidschan von 1992 bis 1994" }),
  ("abkhazia-war-1992", {
    title := "Abchasienkrieg"
    summary := "Abchasien löste sich in einem Krieg von Georgien, der den größten Teil seiner \
      georgischen Bevölkerung vertrieb."
    basis := ucdpDe "in Georgien 1993" }),
  ("chechen-war-1994", {
    title := "Erster Tschetschenienkrieg"
    summary := "Russische Truppen marschierten in Tschetschenien ein, das seine Unabhängigkeit \
      erklärt hatte, und zogen 1996 ab."
    basis := ucdpDe "in Russland 1995 und 1996" }),
  ("kosovo-war-1999", {
    title := "Kosovokrieg"
    summary := "Die NATO bombardierte Jugoslawien, um die Vertreibung der Albaner des Kosovo zu \
      beenden; die Bundeswehr kämpfte zum ersten Mal in einem Krieg."
    basis := ucdpDe "im Kosovo 1998 und 1999, mit deutscher Beteiligung an den Kämpfen 1999" }),
  ("chechen-war-1999", {
    title := "Zweiter Tschetschenienkrieg"
    summary := "Russische Truppen marschierten erneut in Tschetschenien ein und brachten es \
      wieder unter die Kontrolle Moskaus."
    basis := ucdpDe "in Russland 1999, 2000, 2002 und 2004" }),
  ("september-11-2001", {
    title := "Terroranschläge vom 11. September"
    summary := "Al-Qaida tötete in den Vereinigten Staaten fast 3.000 Menschen. Die NATO rief \
      zum ersten Mal den Bündnisfall aus."
    basis := "Die Vereinigten Staaten hoben die Bereitschaft ihrer Streitkräfte auf DEFCON 3 \
      an." }),
  ("afghanistan-2001", {
    title := "Krieg in Afghanistan"
    summary := "Der Bundestag entsandte die Bundeswehr nach Afghanistan, wo sie bis 2021 blieb."
    basis := ucdpDe "in Afghanistan von 2005 bis 2014, wo Deutschland auf der Seite \
      der Regierung kämpfte" }),
  ("donbas-war-2014", {
    title := "Annexion der Krim und Krieg im Donbas"
    summary := "Russland annektierte die Krim; von ihm bewaffnete Separatisten kämpften im Osten \
      gegen die ukrainische Armee."
    basis := ucdpDe "in der Ostukraine 2014 und 2015" }),
  ("karabakh-war-2020", {
    title := "Zweiter Bergkarabachkrieg"
    summary := "Aserbaidschan eroberte den größten Teil des Gebiets zurück, das es 1994 verloren \
      hatte."
    basis := ucdpDe "in Aserbaidschan 2020" }),
  ("ukraine-invasion-2022", {
    title := "Russischer Angriffskrieg gegen die Ukraine"
    summary := "Russland griff die Ukraine an allen Fronten an."
    basis := ucdpDe "in der Ukraine 2022, 2023 und 2024" }),
  ("oil-crisis-1973", {
    title := "Erste Ölkrise"
    summary := "Die arabischen Förderländer drosselten die Öllieferungen an den Westen; der \
      Ölpreis vervierfachte sich, und in Deutschland gab es autofreie Sonntage."
    basis := economicBasisDe }),
  ("oil-crisis-1979", {
    title := "Zweite Ölkrise"
    summary := "Die Revolution im Iran und danach der Krieg zwischen Iran und Irak ließen den \
      Ölpreis auf mehr als das Doppelte steigen."
    basis := economicBasisDe }),
  ("financial-crisis-2008", {
    title := "Finanzkrise"
    summary := "Die Insolvenz von Lehman Brothers machte aus der amerikanischen Hypothekenkrise \
      eine weltweite Rezession; Deutschland rettete Banken und zahlte Kurzarbeitergeld."
    basis := economicBasisDe }),
  ("covid-recession-2020", {
    title := "COVID-19-Rezession"
    summary := "Die Wirtschaftsleistung sank, als die Kontaktbeschränkungen Geschäfte und \
      Gaststätten schlossen und Lieferketten rissen."
    basis := economicBasisDe }),
  ("asian-flu-1957", {
    title := "Asiatische Grippe"
    summary := "Ein neues Grippevirus (H2N2) ging um die Welt und erreichte Deutschland im \
      Herbst 1957."
    basis := "Die WHO zählt sie zu den Influenzapandemien." }),
  ("hong-kong-flu-1968", {
    title := "Hongkong-Grippe"
    summary := "Ein neues Grippevirus (H3N2) breitete sich von Hongkong aus; in Deutschland kam \
      seine tödlichste Welle im Winter 1969/70."
    basis := "Die WHO zählt sie zu den Influenzapandemien." }),
  ("swine-flu-2009", {
    title := "Schweinegrippe"
    summary := "Ein neues Grippevirus (H1N1) breitete sich von Mexiko aus; es verlief milder als \
      befürchtet."
    basis := "Die WHO erklärte am 11. Juni 2009 eine Pandemie und am 10. August 2010 ihr Ende." }),
  ("luisenthal-1962", {
    title := "Grubenunglück von Luisenthal"
    summary := "Eine Schlagwetterexplosion in einer Steinkohlengrube im Saarland, das schwerste \
      Grubenunglück der Bundesrepublik."
    basis := "299 Bergleute starben." }),
  ("hamburg-flood-1962", {
    title := "Sturmflut 1962"
    summary := "Eine Sturmflut brach die Deiche Hamburgs."
    basis := "315 Menschen starben in Hamburg." }),
  ("chernobyl-1986", {
    title := "Reaktorkatastrophe von Tschernobyl"
    summary := "Ein Reaktor des Kraftwerks Tschernobyl explodierte; radioaktiver Niederschlag \
      erreichte Süddeutschland."
    basis := "Eingestuft auf Stufe 7 der Internationalen Bewertungsskala für nukleare \
      Ereignisse." }),
  ("eschede-1998", {
    title := "ICE-Unglück von Eschede"
    summary := "Ein ICE entgleiste bei voller Fahrt nach einem Radreifenbruch und prallte gegen \
      eine Straßenbrücke."
    basis := "101 Menschen starben." }),
  ("fukushima-2011", {
    title := "Nuklearkatastrophe von Fukushima"
    summary := "Ein Tsunami überflutete das Kraftwerk Fukushima Daiichi; in drei Reaktoren kam \
      es zur Kernschmelze."
    basis := "Eingestuft auf Stufe 7 der Internationalen Bewertungsskala für nukleare \
      Ereignisse." }),
  ("ahr-flood-2021", {
    title := "Flutkatastrophe an Ahr und Erft"
    summary := "Starkregen überflutete Täler in Rheinland-Pfalz und Nordrhein-Westfalen."
    basis := "Mehr als 180 Menschen starben in Deutschland, 135 im Ahrtal." }),
  ("munich-massacre-1972", {
    title := "Olympia-Attentat von München"
    summary := "Palästinensische Terroristen nahmen bei den Olympischen Spielen die israelische \
      Mannschaft als Geiseln; die Befreiung scheiterte."
    basis := "Elf israelische Sportler und Trainer und ein deutscher Polizist starben." }),
  ("german-autumn-1977", {
    title := "Deutscher Herbst"
    summary := "Die Rote Armee Fraktion entführte und ermordete Arbeitgeberpräsident Hanns \
      Martin Schleyer, um ihre inhaftierten Anführer freizupressen."
    basis := "Die RAF tötete von 1971 bis 1993 insgesamt 34 Menschen, die meisten davon 1977." }),
  ("oktoberfest-bombing-1980", {
    title := "Oktoberfest-Attentat"
    summary := "Ein Rechtsextremist zündete am Haupteingang des Oktoberfests eine Bombe."
    basis := "13 Menschen starben, der Attentäter unter ihnen." }),
  ("nsu-2011", {
    title := "Selbstenttarnung des NSU"
    summary := "Eine rechtsterroristische Zelle hatte, wie sich zeigte, neun Einwanderer und eine \
      Polizistin ermordet; die Polizei hatte die Familien der Opfer verdächtigt."
    basis := "Der Nationalsozialistische Untergrund ermordete von 2000 bis 2007 zehn \
      Menschen." }),
  ("breitscheidplatz-2016", {
    title := "Anschlag auf dem Breitscheidplatz"
    summary := "Ein Islamist fuhr mit einem Lastwagen in einen Weihnachtsmarkt in Berlin."
    basis := "13 Menschen starben, der letzte von ihnen 2021 an seinen Verletzungen." }),
  ("hanau-2020", {
    title := "Anschlag in Hanau"
    summary := "Ein Rechtsextremist erschoss neun Menschen aus Einwandererfamilien."
    basis := "Der Täter erschoss neun Menschen, dann seine Mutter und sich selbst." }),
  ("asylum-1992", {
    title := "Asylsuchende aus dem Balkan und Osteuropa"
    summary := "Die Kriege in Jugoslawien und die Öffnung Osteuropas brachten so viele \
      Asylsuchende wie nie zuvor; das Asylrecht des Grundgesetzes wurde 1993 eingeschränkt."
    links := #[""]
    basis := "438.191 Asylanträge im Jahr 1992 und 322.599 im Jahr 1993 (BAMF): alle Anträge, \
      Erst- und Folgeanträge zusammen, die einzige vor 1995 veröffentlichte Zählung." }),
  ("ukraine-refugees-2022", {
    title := "Flüchtlinge aus der Ukraine"
    summary := "Die EU gewährte allen, die vor dem Krieg in der Ukraine flohen, vorübergehenden \
      Schutz."
    links := #[""]
    basis := "Rund eine Million Menschen aus der Ukraine wurden 2022 mit vorübergehendem Schutz \
      registriert; 2023 folgten 329.120 Asylerstanträge (BAMF)." })]

end DE

/-- The words of the reforms and events of a language, by id. -/
def reformTexts : Locale → Array (String × ReformText)
  | .en => #[]
  | .de => DE.reformsDe

/-- A label in the language: the translation, or the English where it is empty or missing. -/
private def labelled (l : Link) (label? : Option String) : Link :=
  match label? with
  | some label => if label.isEmpty then l else { l with label }
  | none => l

/-- A reform or event in a language: its title, summary, links, comparisons, expectations and
crisis in the language's words, and whether it has none there (`true` if it keeps the English).
The dates, indicators and addresses stay. -/
def localizeReform (l : Locale) (r : Reform) : Reform × Bool :=
  if l == .en then (r, false) else
  match (reformTexts l).find? (·.1 == r.id) with
  | none => (r, true)
  | some (_, t) =>
    let links := r.links.zipIdx.map fun (k, i) => labelled k t.links[i]?
    let comparisons := r.comparisons.zipIdx.map fun (c, i) =>
      match t.comparisons[i]? with
      | some (label, description) => { c with label, description }
      | none => c
    let expectations := r.expectations.zipIdx.map fun (x, i) =>
      match t.expectations[i]? with
      | some e =>
        { x with claim := e.claim,
                 size := x.size.map fun s => if e.size.isEmpty then s else e.size,
                 source := x.source.map (labelled · (some e.source)),
                 moreSources := x.moreSources.zipIdx.map fun (k, j) =>
                   labelled k e.moreSources[j]? }
      | none => x
    let crisis := r.crisis.map fun c => if t.basis.isEmpty then c else { c with basis := t.basis }
    ({ r with title := t.title, summary := t.summary, links, comparisons, expectations, crisis },
     false)

end Polity.Catalog
