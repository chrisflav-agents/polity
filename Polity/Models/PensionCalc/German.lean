import Polity.Models.PensionCalc.BaevParams

/-!
# The pension calculator in German

The words of the calculator's models (`Polity.PensionCalc.Grv`, `Polity.PensionCalc.Baev` and
their shared functions) in German: the labels and descriptions of the inputs, the descriptions of
the parameters, tables and steps. The terms are those of the law and of the Deutsche
Rentenversicherung (Entgeltpunkte, Zugangsfaktor, Regelaltersgrenze, Beitragsbemessungsgrenze)
and of the Satzung of the Versorgungsanstalt (Jahresleistungszahl, Punktwert, Durchschnittsabgabe).

The two schemes share inputs, parameters and tables, but some of their words differ under one
name: the input `earnings` and `startAge` of the Versorgungsanstalt have their own descriptions,
and both schemes have functions named `accessFactor`, `grossMonthly` and `returnEmployee` with
steps of the same names. So each scheme has its own translation, `german` for the statutory
pension and `germanBaev` for the Versorgungsanstalt, both made of the shared words below and
their own.

The tests check that every input, parameter, table and step of both schemes has its German words
here, and that nothing here names what the models no longer have.
-/

namespace Polity.PensionCalc

open Polity Polity.Lang

/-! ## Shared by both schemes -/

/-- The inputs of `Common` both schemes show with the same words. -/
def germanSharedInputs : Array (String × InputText) := #[
  ("birthYear", {
    label := "Geburtsjahr",
    description := "Ab 1963: Der Rechner wendet das Recht von 2026 an und erfasst daher Renten, \
      die 2026 oder später beginnen." }),
  ("female", {
    label := "Frau", description := "Bestimmt die Sterbetafel: Frauen leben länger." }),
  ("careerStart", {
    label := "Alter beim ersten Beitrag" }),
  ("contributionYears", {
    label := "Beitragsjahre",
    description := "Jahre mit Beiträgen aus Arbeitsentgelt, ab dem ersten gezählt. Sie enden mit \
      dem Rentenbeginn, wenn dieser früher liegt. Jedes Jahr bringt Entgeltpunkte nach dem \
      Verdienst oben; Zeiten ohne Verdienst gehören in die nächste Eingabe." }),
  ("childrenBefore1992", {
    label := "Vor 1992 geborene Kinder" }),
  ("childrenSince1992", {
    label := "Ab 1992 geborene Kinder" }),
  ("married", {
    label := "Verheiratet" }),
  ("spouseBirthYear", {
    label := "Geburtsjahr des Ehegatten" }),
  ("spouseFemale", {
    label := "Ehegatte ist eine Frau" }),
  ("spousePension", {
    label := "Eigene Rente des Ehegatten im Monat",
    description := "Brutto, in Euro von 2026. Sie wird mit dem Einkommen des Ehegatten versteuert \
      und mindert eine Hinterbliebenenrente, soweit sie einen Freibetrag übersteigt." }),
  ("insurance", {
    label := "Krankenversicherung im Ruhestand",
    options := #["Gesetzlich, pflichtversichert (KVdR)", "Gesetzlich, freiwillig", "Privat"] }),
  ("topUp", {
    label := "Zusatzbeitrag der Krankenkasse" }),
  ("privatePremium", {
    label := "Beitrag zur privaten Krankenversicherung im Monat",
    description := "Angenommen allein für die Basisabsicherung. Er ist in jedem Fall zu zahlen; \
      von der Rente hängen der Zuschuss der gesetzlichen Rentenversicherung zu ihm und die Steuer \
      ab: Der Beitrag ist abziehbar, abzüglich eines steuerfreien Zuschusses (§ 10 Abs. 1 Nr. 3 \
      EStG)." }),
  ("churchTax", {
    label := "Kirchensteuer" }),
  ("churchRate", {
    label := "Kirchensteuersatz",
    options := #["8 % (Baden-Württemberg, Bayern)", "9 % (übrige Länder)"] }),
  ("projection", {
    label := "Beitragssatz und Rentenniveau nach der Vorausberechnung der Bundesregierung",
    description := "Beitragssatz und Rentenniveau folgen bis 2040 dem Rentenversicherungsbericht \
      2026 und bleiben danach auf ihren Werten von 2040. Aus: der Beitragssatz von 2026 und ein \
      aktueller Rentenwert, der für immer den Löhnen folgt, was kein Gesetz vorsieht." }),
  ("indexation", {
    label := "Reales Wachstum der Löhne und Renten im Jahr",
    description := "Die Löhne steigen annahmegemäß um so viel schneller als die Preise und der \
      aktuelle Rentenwert mit ihnen, mal der Veränderung des vorausberechneten Rentenniveaus, \
      wenn diese gewählt ist." }),
  ("inflation", {
    label := "Inflation im Jahr",
    description := "Nur der steuerfreie, in Euro festgeschriebene Teil der Rente hängt von ihr \
      ab." }),
  ("discount", {
    label := "Realer Abzinsungssatz im Jahr",
    description := "Für den heutigen Wert der erwarteten Renten." })]

/-- The parameters both schemes read. -/
def germanParams : Array (String × String) := #[
  ("baseYear", "Jahr des Rechtsstands und der Preise"),
  ("unemploymentRate", "Beitragssatz der Arbeitslosenversicherung, zur Hälfte vom Arbeitnehmer \
    getragen"),
  ("averageEarnings", "Vorläufiges Durchschnittsentgelt 2026: ein Entgeltpunkt im Jahr"),
  ("taxFree", "Grundfreibetrag, 2026"),
  ("zone2End", "Ende der ersten Progressionszone, 2026"),
  ("zone3End", "Ende der zweiten Progressionszone, 2026"),
  ("zone4End", "Ende der Zone mit 42 %, 2026"),
  ("a2", "Koeffizient des Einkommensteuertarifs 2026"),
  ("b2", "Koeffizient des Einkommensteuertarifs 2026"),
  ("a3", "Koeffizient des Einkommensteuertarifs 2026"),
  ("b3", "Koeffizient des Einkommensteuertarifs 2026"),
  ("c3", "Koeffizient des Einkommensteuertarifs 2026"),
  ("c4", "Koeffizient des Einkommensteuertarifs 2026"),
  ("c5", "Koeffizient des Einkommensteuertarifs 2026"),
  ("pensionAllowance", "Werbungskosten-Pauschbetrag für Renteneinkünfte"),
  ("workAllowance", "Arbeitnehmer-Pauschbetrag für Werbungskosten aus Arbeitslohn, 2026"),
  ("specialAllowance", "Sonderausgaben-Pauschbetrag je Person"),
  ("soliRate", "Solidaritätszuschlag auf die Einkommensteuer"),
  ("soliFree", "Einkommensteuer, unterhalb derer kein Solidaritätszuschlag anfällt \
    (Einzelveranlagung; bei Zusammenveranlagung das Doppelte), 2026"),
  ("soliPhaseIn", "Solidaritätszuschlag höchstens in diesem Anteil der Steuer über der Freigrenze"),
  ("healthRate", "Allgemeiner Beitragssatz der gesetzlichen Krankenversicherung; Rentner tragen \
    die Hälfte"),
  ("careRate", "Beitragssatz der Pflegeversicherung ab 2025, von Rentnern allein getragen"),
  ("childlessSurcharge", s!"Beitragszuschlag für Kinderlose in der Pflegeversicherung (2026; \
    {formatNumberIn .de 0.9 1} ab 2027 nach dem Pflegeneuordnungsgesetz, noch nicht verkündet)"),
  ("healthCeiling", "Beitragsbemessungsgrenze der Kranken- und Pflegeversicherung im Jahr, 2026")]

/-- The parameters of the statutory pension only. -/
def germanGrvParams : Array (String × String) := #[
  ("ceiling", "Beitragsbemessungsgrenze im Jahr, 2026"),
  ("pensionValue", "Aktueller Rentenwert ab 1. Juli 2026: die Monatsrente aus einem Entgeltpunkt"),
  ("pensionValue2000", s!"Aktueller Rentenwert ab 1. Juli 2000, {formatNumberIn .de 48.58 2} DM, \
    in Euro"),
  ("pensionValue2025", "Aktueller Rentenwert ab 1. Juli 2025"),
  ("priceGrowthHistory", "Jährlicher Anstieg der Verbraucherpreise 2000 bis 2025 (die Analyse \
    prüft ihn am gespeicherten Index)"),
  ("childPointsBefore1992", s!"Entgeltpunkte für die Erziehung eines vor 1992 geborenen Kindes: \
    30 Monate (§ 249) zuzüglich des Zuschlags von {formatNumberIn .de 0.5 1} Entgeltpunkten ab \
    2027, 36 Monate für Renten ab 2028"),
  ("childPointsSince1992", "Entgeltpunkte für die Erziehung eines 1992 oder später geborenen \
    Kindes: 36 Monate"),
  ("holdLineEnd", "Letztes Jahr der Haltelinie, nach der das Rentenniveau nicht unter 48 % sinkt"),
  ("earlyDeduction", "Minderung des Zugangsfaktors je Monat, um den die Rente vor der \
    Regelaltersgrenze beginnt"),
  ("lateIncrease", "Erhöhung des Zugangsfaktors je Monat, um den die Rente nach der \
    Regelaltersgrenze beginnt"),
  ("longWaiting", "Wartezeit für die Altersrente für langjährig Versicherte, die vor der \
    Regelaltersgrenze beginnen kann"),
  ("veryLongWaiting", "Wartezeit für die Altersrente für besonders langjährig Versicherte, ohne \
    Abschläge ab einem früheren Alter"),
  ("earliestAge", "Frühester Rentenbeginn, mit Abschlägen, nach 35 Jahren (Altersrente für \
    langjährig Versicherte): Alter 63, für alle ab 1949 Geborenen"),
  ("widowShare", "Große Witwen- oder Witwerrente: Anteil an der Rente des Verstorbenen"),
  ("smallWidowShare", "Kleine Witwen- oder Witwerrente: Anteil an der Rente des Verstorbenen"),
  ("smallWidowMonths", "Monate nach dem Tod, für die die kleine Witwen- oder Witwerrente gezahlt \
    wird (nach altem Recht unbegrenzt)"),
  ("oldWidowShare", "Große Witwen- oder Witwerrente nach altem Recht: Anteil an der Rente des \
    Verstorbenen"),
  ("oldLawBirth", "Geburtsjahr, vor dem ein Ehegatte für das alte Recht geboren sein muss (vor \
    dem 2. Januar 1962 geboren; am 1. Januar 1962 Geborene zählen zu 1962)"),
  ("widowAge", "Alter, ab dem ein Hinterbliebener ohne Kind unter 18 die große Witwenrente erhält \
    (46 Jahre und sechs Monate bei Todesfällen 2026, steigend auf 47 bei Todesfällen ab 2029; 47 \
    wird für alle Jahre angesetzt)"),
  ("deathQuarter", "Monate nach dem Tod, in denen der Hinterbliebene die volle Rente erhält \
    (Sterbevierteljahr)"),
  ("survivorAllowance", "Nicht angerechnetes Einkommen eines Hinterbliebenen, als Vielfaches des \
    aktuellen Rentenwerts im Monat"),
  ("survivorOffset", "Anteil des Einkommens eines Hinterbliebenen über dem Freibetrag, um den die \
    Hinterbliebenenrente gemindert wird"),
  ("pensionNetShare", "Eine Rente der gesetzlichen Rentenversicherung als Einkommen eines \
    Hinterbliebenen: die Bruttorente abzüglich 14 % (Renten ab 2011)"),
  ("averageTopUp", "Durchschnittlicher Zusatzbeitragssatz 2026, maßgeblich für den Zuschuss zu \
    einer privaten Krankenversicherung")]

/-- The parameters of the Versorgungsanstalt only. -/
def germanBaevParams : Array (String × String) := #[
  ("levyRate", "Versorgungsabgabe: Anteil der Einkünfte aus der Berufstätigkeit"),
  ("averageLevyFactor", "Durchschnittsabgabe im Jahr, als Vielfaches der \
    Beitragsbemessungsgrenze der gesetzlichen Rentenversicherung (auf einen durch zwölf teilbaren \
    Eurobetrag aufgerundet)"),
  ("minLevy", "Mindestabgabe, als Vielfaches der Durchschnittsabgabe; für Angestellte, die von der \
    gesetzlichen Rentenversicherung befreit sind (§ 6 Abs. 1 Nr. 1 SGB VI), mindestens der \
    Beitrag, den die gesetzliche Rentenversicherung erheben würde"),
  ("reducedLevy", "Ermäßigte Abgabe eines nicht berufstätigen Mitglieds auf Antrag, als \
    Vielfaches der Durchschnittsabgabe (ohne Antrag die Mindestabgabe)"),
  ("maxLevy", "Höchstabgabe, als Vielfaches der Durchschnittsabgabe"),
  ("pointValue", "Punktwert ab 1. Juli 2026: die Monatsrente aus einer Jahresleistungszahl von \
    100 %, der für ein Jahr gezahlten Durchschnittsabgabe, für laufende Renten und Anwartschaften \
    gleichermaßen"),
  ("practiceDeduction", "Kürzung je Monat, um den die Rente vor der Altersgrenze beginnt, bei \
    fortgesetzter Berufsausübung"),
  ("baevLateIncrease", "Erhöhung je vollen Monat, um den die Rente nach der Altersgrenze beginnt, \
    ohne Höchstalter"),
  ("baevWidowShare", "Witwen- oder Witwerrente: Anteil an der Rente des Verstorbenen, ohne \
    Einkommensanrechnung"),
  ("deathGrant", "Sterbegeld an den überlebenden Ehegatten, in Monatsrenten")]

/-- The description of a life table in German, as `lifeTable` writes it in English. -/
def lifeTableDe (what : String) : String :=
  s!"Sterbewahrscheinlichkeit innerhalb eines Jahres, {what}, nach Geburtsjahrgang und Alter \
    (Jahrgänge {firstCohort}–{lastCohort}, Alter 0–{lastAge}; {lastAge} ist die offene \
    Altersgruppe)"

/-- The tables both schemes read. -/
def germanTables : Array (String × String) := #[
  ("rateByYear", "Beitragssatz der Rentenversicherung nach Jahr, in %"),
  ("projectedRate", "Beitragssatz der Rentenversicherung nach der Vorausberechnung der \
    Bundesregierung, in % (danach auf dem Wert von 2040 gehalten)"),
  ("ceilingRatio", "Beitragsbemessungsgrenze (West) im Verhältnis zum Durchschnittsentgelt nach \
    Jahr: die höchstens erreichbaren Entgeltpunkte eines Jahres"),
  ("normalAge", "Regelaltersgrenze nach Geburtsjahr, in Lebensmonaten"),
  ("taxableShare", "Besteuerungsanteil nach dem Jahr des Rentenbeginns, in %"),
  ("deathMale", lifeTableDe "Männer"),
  ("deathFemale", lifeTableDe "Frauen")]

/-- The tables of the statutory pension only. -/
def germanGrvTables : Array (String × String) := #[
  ("pensionLevel", "Sicherungsniveau vor Steuern nach der Vorausberechnung der Bundesregierung, \
    in % (danach auf dem Wert von 2040 gehalten)"),
  ("longServiceAge", "Alter ohne Abschläge nach 45 Jahren (besonders langjährig Versicherte) nach \
    Geburtsjahr, in Lebensmonaten"),
  ("deductibleShare", "Vom zu versteuernden Einkommen abziehbarer Anteil des Arbeitnehmerbeitrags \
    zur Rentenversicherung, in %: vor 2005 keiner (eine Näherung), ab 2005 (2 p − 100) %, ab 2023 \
    der ganze")]

/-- The tables of the Versorgungsanstalt only. -/
def germanBaevTables : Array (String × String) := #[
  ("bbgByYear", "Beitragsbemessungsgrenze (West) der gesetzlichen Rentenversicherung nach Jahr, \
    in Euro des jeweiligen Jahres"),
  ("averageByYear", "Durchschnittsentgelt der gesetzlichen Rentenversicherung nach Jahr, in Euro \
    des jeweiligen Jahres"),
  ("provisionShare", "Als Sonderausgaben abziehbarer Anteil der Beiträge zur Basisversorgung, \
    beide Hälften, in %, vor Abzug des steuerfreien Arbeitgeberanteils (vor 2005 keiner, eine \
    Näherung)"),
  ("baevNormalAge", "Altersgrenze der Versorgungsanstalt nach Geburtsjahr, in Lebensmonaten"),
  ("baevEarlyAge", "Vorgezogene Altersgrenze der Versorgungsanstalt nach Geburtsjahr, in \
    Lebensmonaten"),
  ("quitDeduction", "Kürzung je Monat, um den die Rente vor der Altersgrenze beginnt, nach \
    endgültiger Aufgabe der Berufsausübung, nach Geburtsjahr, in %")]

/-- The steps both schemes have with the same words. -/
def germanSharedSteps : Array ((String × String) × String) := #[
  (("grossMonthly", "monthly"), "Bruttorente im Monat bei Rentenbeginn"),
  (("netMonthly", "gross"), "Bruttorente im Monat bei Rentenbeginn"),
  (("netMonthly", "health"), "Kranken- und Pflegeversicherung im Monat"),
  (("netMonthly", "tax"), "Einkommensteuer, Solidaritätszuschlag und Kirchensteuer, die durch die Rente \
    hinzukommen, im Monat"),
  (("expectedLifetime", "total"), "Erwartete Renten, eigene und Hinterbliebenenrente, brutto, \
    nicht abgezinst"),
  (("pensionWealth", "rate"), "Realer Abzinsungssatz")]

/-- Units, the keys of tables and the labels of sources that are not German already. -/
def germanTerms : Array (String × String) := #[
  ("years", "Jahre"),
  ("months", "Monate"),
  ("year", "Jahr"),
  ("birth year", "Geburtsjahr"),
  ("birth cohort", "Geburtsjahrgang"),
  ("age", "Alter"),
  ("year the pension starts", "Jahr des Rentenbeginns"),
  ("Rules in force on 26 December 2026", "Rechtsstand vom 26. Dezember 2026"),
  ("World Bank, World Development Indicators, FP.CPI.TOTL, Germany (data/series/DE/cpi.json)",
    "Weltbank, World Development Indicators, FP.CPI.TOTL, Deutschland (data/series/DE/cpi.json)"),
  (lifeTableSource.label, "Destatis, Kohortensterbetafeln für Deutschland 1926–2026, Variante 2 \
    (mittel), 16. September 2026 (data/sources/DE/cohort-life-tables-destatis.csv)")]

/-! ## The statutory pension -/

/-- The statutory pension's model in German. -/
def german : Translation where
  inputs := germanSharedInputs ++ #[
    ("earnings", {
    label := "Verdienst, als Vielfaches des Durchschnitts",
      description := s!"Bruttoverdienst als Vielfaches des Durchschnittsentgelts aller \
        Versicherten: beim Durchschnitt ein Entgeltpunkt im Jahr, begrenzt auf die \
        Beitragsbemessungsgrenze (2026 das {formatNumberIn .de 1.95 2}-Fache des \
        Durchschnitts)." }),
    ("creditedYears", {
    label := "Weitere Jahre für die Wartezeiten von 35 und 45 Jahren",
      description := "Jahre ohne Verdienst, die auf die Wartezeiten angerechnet werden, hier aber \
        keine Entgeltpunkte bringen: Erziehung eines Kindes unter 10 \
        (Berücksichtigungszeiten), Arbeitslosengeld, Krankengeld. Die Entgeltpunkte für \
        Kindererziehung ergeben sich aus den Kindern unten." }),
    ("childCredit", {
    label := "Kindererziehungszeiten mir zugeordnet",
      description := "Die Entgeltpunkte für die Erziehung eines Kindes erhält ein Elternteil, \
        meist die Mutter." }),
    ("startAge", {
    label := "Alter bei Rentenbeginn",
      description := "Von 63, dem frühesten gesetzlichen Alter, bis 70, monatsweise." }),
    ("marriedBefore2002", {
    label := "Vor 2002 geheiratet",
      description := "Ist ein Ehegatte vor 1962 geboren, gilt das alte Hinterbliebenenrecht: \
        60 % statt 55 % und die kleine Witwen- oder Witwerrente ohne zeitliche Begrenzung." }),
    ("rentenwertPath", {
    label := "Der aktuelle Rentenwert nach 2026",
      options := #["Mit den Löhnen, multipliziert mit dem vorausberechneten Rentenniveau",
        "Mit seinem realen Wachstum von 2000 bis 2025", "Mit den Preisen"],
      description := "Nach dem Gesetz folgt er den Löhnen, gebremst durch den \
        Nachhaltigkeitsfaktor. Von 2000 bis 2025 stieg er etwa so schnell wie die Preise: Die \
        zweite Wahl bewertet die gesetzliche Rente nach ihrer eigenen Entwicklung, wie die \
        Voreinstellung bei der Versorgungsanstalt deren Punktwert. Die Beiträge sind bei jeder \
        Wahl gleich." })]
  params := germanParams ++ germanGrvParams
  tables := germanTables ++ germanGrvTables
  steps := germanSharedSteps ++ #[
    (("points", "work"), "Entgeltpunkte aus Beiträgen"),
    (("points", "room"), "Bis zur Beitragsbemessungsgrenze verbleibende Entgeltpunkte im Jahr für \
      die Kindererziehung"),
    (("points", "children"), "Entgeltpunkte für Kindererziehung"),
    (("accessFactor", "normal"), "Regelaltersgrenze"),
    (("accessFactor", "waiting"), "Auf die Wartezeiten angerechnete Jahre bis zum Rentenbeginn"),
    (("accessFactor", "early"), "Monate vor der Regelaltersgrenze, mit Abschlägen"),
    (("accessFactor", "late"), "Monate nach der Regelaltersgrenze"),
    (("accessFactor", "factor"), "Zugangsfaktor"),
    (("grossMonthly", "ep"), "Entgeltpunkte"),
    (("grossMonthly", "zf"), "Zugangsfaktor"),
    (("grossMonthly", "value"), "Aktueller Rentenwert bei Rentenbeginn, in Euro von 2026"),
    (("returnEmployee", "irr"), "Interner Zinsfuß der Arbeitnehmerbeiträge, brutto"),
    (("returnFull", "irr"), "Interner Zinsfuß des gesamten Beitrags, brutto"),
    (("returnEmployeeNet", "irr"), "Interner Zinsfuß der Arbeitnehmerbeiträge, nach Steuern und \
      Krankenversicherung"),
    (("returnFullNet", "irr"), "Interner Zinsfuß des gesamten Beitrags, nach Steuern und \
      Krankenversicherung")]
  terms := germanTerms

/-! ## The Versorgungsanstalt -/

/-- The Versorgungsanstalt's model in German. -/
def germanBaev : Translation where
  inputs := germanSharedInputs ++ #[
    ("earnings", {
    label := "Verdienst, als Vielfaches des Durchschnitts",
      description :=
        let hoechst := maxLevy.value * averageLevyFactor.value * ceiling.value /
          (levyRate.value / 100) / averageEarnings.value
        s!"Bruttoeinkommen aus der Berufstätigkeit als Vielfaches des Durchschnittsentgelts aller \
        Versicherten ({formatNumberIn .de averageEarnings.value 0} € im Jahr 2026). In der \
        Versorgungsanstalt zählt es ganz: Die Abgabe beträgt \
        {formatNumberIn .de levyRate.value 0} % davon, für Angestellte mindestens den \
        gesetzlichen Beitrag, höchstens die Höchstabgabe, die 2026 beim \
        {formatNumberIn .de hoechst 1}-Fachen des Durchschnitts erreicht ist. Die gesetzliche \
        Rentenversicherung berücksichtigt den Verdienst nur bis zu ihrer \
        Beitragsbemessungsgrenze, 2026 dem \
        {formatNumberIn .de (ceiling.value / averageEarnings.value) 2}-Fachen des \
        Durchschnitts." }),
    ("selfEmployed", {
    label := "Selbständig",
      description := "In der Versorgungsanstalt: Selbständige Mitglieder zahlen 12 % ihres \
        Einkommens aus der Berufstätigkeit allein; angestellte Mitglieder, die von der \
        gesetzlichen Rentenversicherung befreit sind, zahlen mindestens, was diese erheben würde, \
        und der Arbeitgeber trägt die Hälfte davon." }),
    ("startAge", {
    label := "Alter bei Rentenbeginn",
      description := "Von 62, dem frühesten Alter in der Versorgungsanstalt für ab 1961 Geborene, \
        oder 63 in der gesetzlichen Rentenversicherung, bis 70, monatsweise." }),
    ("giveUpPractice", {
    label := "Gibt die Berufsausübung bei Rentenbeginn endgültig auf",
      description := s!"In der Versorgungsanstalt: Eine volle Rente vor der Altersgrenze setzt \
        dies voraus und wird dann um {formatNumberIn .de 0.34 2} % je Monat gekürzt (ab \
        Jahrgang 1961). Ohne dies kann vor der Altersgrenze nur eine Teilrente beginnen, die der \
        Rechner nicht berechnet: Die Rente beginnt dann frühestens mit der Altersgrenze." }),
    ("pointGrowth", {
    label := "Reales Wachstum des Punktwerts im Jahr",
      description := s!"Die Versorgungsanstalt erhöht ihren Punktwert, für Renten und \
        Anwartschaften gleichermaßen, soweit ihre Rechnungsergebnisse es erlauben. Von 2000 bis \
        2025 stieg er um {formatNumberIn .de 0.9 1} % im Jahr weniger als die Preise; die Analyse \
        berechnet dies aus den veröffentlichten Werten." })]
  params := germanParams ++ germanBaevParams
  tables := germanTables ++ germanBaevTables
  steps := germanSharedSteps ++ #[
    (("accessFactor", "normal"), "Altersgrenze der Versorgungsanstalt"),
    (("accessFactor", "early"), "Monate vor der Altersgrenze"),
    (("accessFactor", "late"), "Monate nach der Altersgrenze"),
    (("accessFactor", "cut"), "Kürzung je Monat des vorzeitigen Bezugs"),
    (("accessFactor", "factor"), "Faktor auf die Summe der Jahresleistungszahlen"),
    (("grossMonthly", "jlz"), "Summe der Jahresleistungszahlen"),
    (("grossMonthly", "zf"), "Faktor für den Rentenbeginn"),
    (("grossMonthly", "value"), "Punktwert bei Rentenbeginn, in Euro von 2026"),
    (("returnEmployee", "irr"), "Interner Zinsfuß des Mitgliedsanteils an der Abgabe, brutto"),
    (("returnFull", "irr"), "Interner Zinsfuß der gesamten Abgabe, brutto"),
    (("returnEmployeeNet", "irr"), "Interner Zinsfuß des Mitgliedsanteils an der Abgabe, nach \
      Steuern und Krankenversicherung"),
    (("returnFullNet", "irr"), "Interner Zinsfuß der gesamten Abgabe, nach Steuern und \
      Krankenversicherung")]
  terms := germanTerms

/-- Parameters and tables the analysis of the calculator cites that the models do not read, in
German; and the labels of their sources that are partly English. -/
def germanCited : Translation where
  params := #[
    ("contributionRate", "Beitragssatz der gesetzlichen Rentenversicherung, 2026 und 2027"),
    ("technicalRate", "Rechnungszins, mit dem der Punktwert 2022 bis 2026 berechnet wurde"),
    ("childlessSurchargeNew", "Kinderlosenzuschlag zum Pflegebeitrag ab 2027 nach dem \
      Pflegeneuordnungsgesetz, von Bundestag und Bundesrat beschlossen, noch nicht verkündet"),
    ("oldLawMarriage", "Das alte Hinterbliebenenrecht gilt für Ehen, die vor diesem Jahr \
      geschlossen wurden, wenn ein Ehegatte vor dem unten genannten Jahr geboren ist")]
  tables := #[
    ("pointHistory", "Punktwert der Versorgungsanstalt ab 1. Juli jedes Jahres, in Euro")]
  terms := germanTerms ++ #[
    ("Versorgungsanstalt, VA-Aktuell 2/2000 to 2/2008, Versorgungsbriefe 2010 to June 2026 \
      and the news of each 1 July (§ 28 Abs. 4 der Satzung)",
      "Versorgungsanstalt, VA-Aktuell 2/2000 bis 2/2008, Versorgungsbriefe 2010 bis Juni 2026 \
      und die Mitteilungen zum 1. Juli jedes Jahres (§ 28 Abs. 4 der Satzung)"),
    ("Versorgungsanstalt, Versorgungsbrief Juni 2026, pp. 24 and 29",
      "Versorgungsanstalt, Versorgungsbrief Juni 2026, S. 24 und 29"),
    ("Gesetz zur Neuordnung der Pflegeversicherung, Art. 1 Nr. 47 Buchst. c (§ 55 Abs. 3 \
      SGB XI), Gesetzesbeschluss des Bundestages of 11 December 2026, BR-Drs. 727/26, p. 37",
      "Gesetz zur Neuordnung der Pflegeversicherung, Art. 1 Nr. 47 Buchst. c (§ 55 Abs. 3 \
      SGB XI), Gesetzesbeschluss des Bundestages vom 11. Dezember 2026, BR-Drs. 727/26, S. 37")]

end Polity.PensionCalc
