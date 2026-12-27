import Polity.Models.Catalog

/-!
# The models in other languages

The words of a model's page in each language other than English, keyed by the model's id: its
name, summary, description, formulas, assumptions and references. The parameters of a model of
the model language are translated with the model (`Polity.Lang.Translation`); those of other
models here. A model not in a language's table is shown in English and marked as not yet
translated (`Model.fallback`).
-/

namespace Polity.Models

/-- A model's words in another language. Empty fields keep the English. -/
structure ModelText where
  name : String
  summary : String
  description : Array String := #[]
  formulas : Array String := #[]
  assumptions : Array String := #[]
  /-- The parameters' names, in the order of `Model.parameters`; their values stay. -/
  parameters : Array String := #[]
  /-- The parameters' values, in the same order, where they hold words; empty keeps the values. -/
  parameterValues : Array String := #[]
  references : Array String := #[]

/-- The names of the parameters of a model of the model language in a language, from its
translation. -/
def paramNames (l : Locale) (s : PensionCalc.Scheme) : Array String :=
  let t := s.translations.get? l
  (s.module.entries.foldl (fun acc f => (Lang.closureOf #[f]).foldl
      (fun acc g => g.body.reads acc) acc) (#[], #[])).1.map fun p =>
    ((t.bind (·.param? p.name)).getD p.description)

/-- The model of the statutory pension in German. -/
def pensionCalculatorDe : ModelText where
  name := "Die gesetzliche Rente einer Person"
  summary := "Die Brutto- und Nettorente einer Person aus der gesetzlichen Rentenversicherung nach \
    dem Alter bei Rentenbeginn und was sie im Erwartungswert wert ist: erwartete Summen, der \
    heutige Wert und der interne Zinsfuß, nach den Kohortensterbetafeln."
  description := #[
    "Die Monatsrente ist das Produkt aus Entgeltpunkten, Zugangsfaktor und aktuellem Rentenwert. \
    Die Entgeltpunkte stammen aus den Beitragsjahren, der Verdienst jedes Jahres begrenzt auf die \
    Beitragsbemessungsgrenze dieses Jahres, und aus der Kindererziehung. Der Zugangsfaktor ist \
    für jeden Monat vor der Regelaltersgrenze des Geburtsjahrgangs um 0,3 % niedriger (es sei \
    denn, 45 Jahre berechtigen zu einer abschlagsfreien Rente ab einem Alter zwischen 63 und 65) \
    und für jeden Monat danach um 0,5 % höher; die Rente kann frühestens mit 63 beginnen, nach \
    35 Jahren. Die Entgeltpunkte für Kindererziehung sind durch die Beitragsbemessungsgrenze \
    begrenzt. Der aktuelle Rentenwert folgt den Löhnen, mal der Veränderung des Rentenniveaus, \
    die die Bundesregierung bis 2040 vorausberechnet; der Beitragssatz folgt derselben \
    Vorausberechnung. Das Modell rechnet ohne die gesetzlichen Rundungsschritte (§§ 121, 123 \
    SGB VI).",
    "Die Nettorente ist die Bruttorente abzüglich des halben allgemeinen Beitrags zur \
    Krankenversicherung und des halben Zusatzbeitrags der Kasse, des ganzen Beitrags zur \
    Pflegeversicherung (mit dem Kinderlosenzuschlag) sowie der Einkommensteuer, des \
    Solidaritätszuschlags und der Kirchensteuer, um die die Rente die Steuer des Haushalts \
    erhöht: mit dem nach dem Jahr des Rentenbeginns festgelegten Besteuerungsanteil, dem in \
    Euro festgeschriebenen und durch die Inflation entwerteten steuerfreien Teil, dem Tarif von \
    2026 und, solange der Ehegatte lebt, der gemeinsamen Steuer auf beide Einkommen abzüglich der \
    gemeinsamen Steuer auf das Einkommen des Ehegatten allein.",
    "Die Zahlungen jedes Jahres werden mit der Wahrscheinlichkeit gewichtet, am Leben zu sein, \
    nach den Kohortensterbetafeln von Destatis für Geburtsjahr und Geschlecht der Person, unter \
    der Bedingung, heute zu leben. Ein Ehegatte erhält nach dem Tod der Person 55 % der Rente \
    (25 % für zwei Jahre unter 47; nach altem Recht für Ehen vor 2002 60 % und 25 % ohne \
    zeitliche Begrenzung), abzüglich 40 % seines eigenen Nettoeinkommens über dem Freibetrag, \
    gewichtet mit der Wahrscheinlichkeit, dass die Person gestorben ist und der Ehegatte lebt, \
    unabhängig voneinander.",
    "Der interne Zinsfuß ist der reale Abzinsungssatz, bei dem die erwarteten Renten so viel wert \
    sind wie die erwarteten Beiträge: der Arbeitnehmeranteil oder der ganze Beitrag, den der \
    Arbeitgeber als Teil der Lohnkosten zahlt. Nach Steuern zählen die Beiträge abzüglich der \
    Einkommensteuer, die ihr Abzug erspart, im Anteil, den das Recht des jeweiligen Jahres \
    zulässt (vor 2005 keiner, eine Näherung; von 2005 bis 2022 steigend von 20 % auf 88 %; ab \
    2023 der ganze), und der Arbeitgeberanteil abzüglich der Steuer, die er als Lohn tragen \
    würde; die Renten abzüglich Krankenversicherung und Steuer. Die Rendite ist die eines heute \
    Lebenden, mit den gezahlten Beiträgen als gezahlt gezählt: Sie setzt voraus, bis heute \
    überlebt zu haben.",
    "Das Modell ist einmal in der Modellsprache von polity geschrieben (docs/model-language.md); \
    die Analyse wertet es in Lean aus, die Website führt das daraus erzeugte TypeScript aus."]
  formulas := #[
    "Monatsrente = Entgeltpunkte × Zugangsfaktor × aktueller Rentenwert",
    "Zugangsfaktor = 1 − 0,003 × Monate früher + 0,005 × Monate später",
    "S(a) = Π_{k = heute}^{a − 1} (1 − q_k), die Wahrscheinlichkeit, im Alter a zu leben",
    "erwartete Renten = Σ_a ½ (S(a) + S(a + 1)) × Rente(a)",
    "Interner Zinsfuß: Σ_a (erwartete Renten(a) − erwartete Beiträge(a)) ÷ (1 + r)^(a + ½ − heute) \
    = 0"]
  assumptions := #[
    "Die Löhne steigen mit einer einheitlichen realen Rate; Beitragssatz und Rentenniveau folgen \
    bis 2040 der Vorausberechnung der Bundesregierung (Rentenversicherungsbericht 2026, mittlere \
    Variante) und behalten danach ihre Werte von 2040, sodass die Renditen von Renten, die lange \
    nach 2040 gezahlt werden, Obergrenzen sind.",
    "Die Person verdient in jedem Beitragsjahr dasselbe Vielfache des Durchschnitts, und die \
    Jahre liegen ohne Lücke hintereinander; die Vergangenheit wird mit demselben realen Wachstum \
    bewertet, zum Beitragssatz und zur Beitragsbemessungsgrenze des jeweiligen Jahres.",
    "Das Recht von 2026 gilt lebenslang, auch der Einkommensteuertarif, der annahmegemäß mit den \
    Preisen steigt, und der Rechner erfasst ab 1963 Geborene, deren Rente 2026 oder später \
    beginnt; die volle Anrechnung der Erziehung vor 1992 geborener Kinder (Gesetz vom Dezember \
    2025) gilt; noch nicht verkündete Gesetze (der Einkommensteuertarif 2027, das \
    Pflegeneuordnungsgesetz) gelten nicht.",
    "Die Kohortensterbetafeln (mittlere Variante) beschreiben die Person und den Ehegatten, die \
    unabhängig voneinander sterben; sie sind Durchschnitte eines ganzen Jahrgangs, nicht der \
    Gesundheit, der Bildung oder des Einkommens der Person, mit denen die Lebenserwartung \
    steigt.",
    "Hinterbliebenenrenten werden nur für Todesfälle nach dem Rentenbeginn gezählt; Waisenrenten, \
    Renten wegen Erwerbsminderung, die Grundrente und eine Wiederheirat bleiben außer Betracht.",
    "Andere Einkünfte als Renten bleiben bei den Steuern und in der freiwilligen \
    Krankenversicherung außer Betracht."]
  parameters := paramNames .de PensionCalc.grv
  references := #[
    "SGB VI §§ 35–38, 46, 51, 56, 63–77, 97, 158, 235–236b, 242a, 249, 255, 255e; EStG §§ 3, 9a, \
    10, 22, 32a; SolZG; SGB III § 341; SGB V §§ 241, 247, 249a; SGB XI §§ 55, 59 \
    (gesetze-im-internet.de, 26. Dezember 2026)",
    "Bundesregierung (2026): Rentenversicherungsbericht 2026, BT-Drs. 21/9300",
    "Destatis, Kohortensterbetafeln für Deutschland 1926–2026 (2026)",
    "Ohsmann, S. und Stolz, U. (2004): Entwicklung der Rendite in der gesetzlichen \
    Rentenversicherung. Die Angestelltenversicherung 51(2), 56–62"]

/-- The model of the Versorgungsanstalt in German. -/
def versorgungsanstaltDe : ModelText where
  name := "Die Rente eines Mitglieds der Versorgungsanstalt für Ärzte in Baden-Württemberg"
  summary := "Die Brutto- und Nettorente eines Mitglieds aus dem berufsständischen \
    Versorgungswerk der Ärzte, Zahnärzte und Tierärzte in Baden-Württemberg nach dem Alter bei \
    Rentenbeginn und was sie im Erwartungswert wert ist, auf demselben Raster, mit denselben \
    Sterbetafeln und Steuern wie das Modell der gesetzlichen Rente."
  description := #[
    s!"Die Versorgungsabgabe jedes Jahres beträgt 12 % des Einkommens aus der Berufstätigkeit; \
    ein angestelltes Mitglied, das von der gesetzlichen Rentenversicherung befreit ist, zahlt \
    mindestens, was die gesetzliche Rentenversicherung auf das Arbeitsentgelt bis zu ihrer \
    Beitragsbemessungsgrenze erheben würde, zur Hälfte vom Arbeitgeber getragen. Die Abgabe \
    beträgt mindestens 20 % und höchstens 170 % der Durchschnittsabgabe, des 0,172-Fachen der \
    gesetzlichen Beitragsbemessungsgrenze, aufgerundet auf einen durch zwölf teilbaren \
    Eurobetrag. Die Abgabe im Verhältnis zur Durchschnittsabgabe ist die Jahresleistungszahl des \
    Jahres, in jedem Alter dieselbe; die Monatsrente ist die Summe der Jahresleistungszahlen mal \
    dem Punktwert ({formatNumberIn .de PensionCalc.pointValue.value 2} € ab Juli 2026), gekürzt \
    um 0,34 % (ab Jahrgang 1961) für jeden Monat vor der Altersgrenze von 67 nach Aufgabe der \
    Berufsausübung, sonst um 0,45 %, frühestens ab 62, und erhöht um 0,45 % für jeden Monat \
    danach, ohne Höchstalter.",
    "Der Punktwert wird jedes Jahr nach dem Jahresabschluss der Versorgungsanstalt festgesetzt, \
    für Renten und Anwartschaften gleichermaßen; sein Wachstum nach 2026 ist eine Annahme, die \
    der Leser setzt, in der Voreinstellung sein reales Wachstum von 2000 bis 2025. Ein \
    überlebender Ehegatte erhält 60 % der Rente, ohne Einkommensanrechnung und ohne \
    Altersvoraussetzung, und ein Sterbegeld von zwei Monatsrenten.",
    "Die Renten werden wie die gesetzliche Rente besteuert, mit dem Besteuerungsanteil des Jahres \
    des Rentenbeginns; die Abgabe ist wie ein Beitrag zu ihr abziehbar. Ein Mitglied in der \
    gesetzlichen Krankenversicherung zahlt den ganzen allgemeinen Beitragssatz, den \
    Zusatzbeitrag und den Beitrag zur Pflegeversicherung auf die Rente allein; ein privat \
    versichertes Mitglied zahlt eine Prämie, die nicht von der Rente abhängt. Überleben, \
    Barwerte und interne Zinsfüße sind die des Modells der gesetzlichen Rente."]
  formulas := #[
    "Jahresleistungszahl = Abgabe ÷ (0,172 × Beitragsbemessungsgrenze, aufgerundet auf ein \
    Vielfaches von 12)",
    "Monatsrente = Σ Jahresleistungszahlen × Faktor für den Rentenbeginn × Punktwert",
    "Faktor = 1 − Kürzung × Monate früher + 0,0045 × Monate später"]
  assumptions := #[
    "Der Punktwert wächst nach 2026 mit einer einheitlichen realen Rate, die der Leser setzt; die \
    Versorgungsanstalt sagt keine Anpassung zu, und ihre Satzung kann bereits laufende Renten \
    ändern.",
    "Das Mitglied verdient jedes Jahr dasselbe Vielfache des Durchschnitts, das ganze \
    Berufsleben angestellt oder selbständig; die Abgabe wird auf das Einkommen desselben Jahres \
    berechnet, nicht auf das des vorletzten Jahres; der Faktor 0,172 der Satzung von 2021 wird \
    auf jedes vergangene Jahr angewandt.",
    "Der Beitragssatz der gesetzlichen Rentenversicherung, der die Abgabe eines Angestellten \
    bestimmt, folgt bis 2040 der Vorausberechnung der Bundesregierung, wenn diese gewählt ist.",
    "Außer Betracht bleiben: die Berufsunfähigkeitsrente, Waisenrenten und der Kinderzuschlag, \
    freiwillige Mehrzahlungen, Teilrenten, Hinterbliebenenrenten nach einem Tod vor dem \
    Rentenbeginn und die Kürzung einer Hinterbliebenenrente für einen mehr als 15 Jahre jüngeren \
    Ehegatten ohne Kind aus der Ehe.",
    "Die Kohortensterbetafeln der Gesamtbevölkerung beschreiben das Mitglied, obwohl die eigenen \
    Tafeln des Versorgungswerks (Heubeck, berufsständische Richttafeln) das längere Leben seiner \
    Mitglieder abbilden."]
  parameters := paramNames .de PensionCalc.baev
  references := #[
    "Satzung der Baden-Württembergischen Versorgungsanstalt für Ärzte, Zahnärzte und Tierärzte, \
    Fassung vom 1. Januar 2021, §§ 22–29, 40",
    "Versorgungsanstalt (2026): Versorgungsbrief Juni 2026 (Geschäftsbericht 2025)",
    "SGB V §§ 5, 229, 237, 240, 248, 250; SGB VI §§ 6, 172a; SGB XI §§ 57, 59; EStG §§ 10, 22 \
    (gesetze-im-internet.de, 26. Dezember 2026)"]

/-- The cost of pensions per old person in German. -/
def costPerOldPersonDe : ModelText where
  name := "Rentenausgaben je älteren Menschen"
  summary := "Was ein Land für jeden Menschen ab 65 für Renten ausgibt, als Anteil am \
    Nationaleinkommen je Person im erwerbsfähigen Alter."
  description := #[
    "Die Länder geben sehr unterschiedliche Anteile ihres BIP für Renten aus, vor allem, weil sie \
    unterschiedlich viele ältere Menschen haben. Teilt man den Anteil durch die Zahl der Menschen \
    ab 65 je Person zwischen 15 und 64 Jahren, rechnet man das Alter der Bevölkerung heraus. \
    Übrig bleiben die Ausgaben für jeden älteren Menschen, als Anteil an der Wirtschaftsleistung \
    je Person im erwerbsfähigen Alter.",
    "Die OECD gibt die Ausgaben als Anteil am BIP an. Multipliziert mit dem Verhältnis von BIP \
    zum Bruttonationaleinkommen (BNE) desselben Jahres, beide in Landeswährung, werden sie zu \
    einem Anteil am Nationaleinkommen. Das BNE ist das BIP ohne die Einkommen, die das Land \
    verlassen: die Gewinne ausländischer Unternehmen, die das BIP Irlands um 40 % größer machen \
    als sein Nationaleinkommen, und die Löhne der Grenzpendler aus dem Ausland, die dasselbe für \
    Luxemburg tun. Gemessen am BIP sähen beide billiger aus, als sie sind.",
    "Da beide Seiten Anteile am Einkommen desselben Landes im selben Jahr sind, heben sich \
    Währungen und Preisniveaus auf."]
  formulas := #[
    "Kosten = Ausgaben (% des BIP) × BIP ÷ BNE ÷ (Menschen ab 65 ÷ Menschen von 15 bis 64) × 100"]
  assumptions := #[
    "Altenquotient und BIP stammen aus demselben Jahr wie die Ausgaben oder, wenn dieses Jahr \
    fehlt, aus einem bis zu zwei Jahre entfernten.",
    "Private Rentenausgaben, wo sie mitgezählt werden, sind die verpflichtenden und freiwilligen \
    privaten Ausgaben der OECD; sie werden nicht für jedes Land veröffentlicht.",
    "Die Ausgaben sind brutto, vor den Steuern, die Rentner auf ihre Renten zahlen. Wo Renten \
    hoch besteuert werden, fließt ein Teil der Ausgaben an den Staat zurück, und die Kosten \
    sehen höher aus, als sie netto sind.",
    "Die Kosten sind ein Verhältnis, kein Geldbetrag, den jeder ältere Mensch erhält: Die \
    Ausgaben umfassen Hinterbliebenenrenten, Renten, die vor 65 gezahlt werden, und Renten an im \
    Ausland lebende Menschen, gezählt werden aber die Menschen ab 65, die im Land leben.",
    "Sie berücksichtigen nicht, wann die Menschen in Rente gehen und wie viel die Älteren noch \
    arbeiten."]

/-- The frontier of cost and outcome in German. -/
def costFrontierDe : ModelText where
  name := "Grenze von Kosten und Ergebnis"
  summary := "Die Länder, die kein anderes Land bei Kosten und Ergebnis zugleich übertrifft: \
    Entlang dieser Grenze kostet ein besseres Ergebnis mehr."
  description := #[
    "Ein Land wird übertroffen, wenn ein anderes ebenso wenig oder weniger kostet und ein ebenso \
    gutes oder besseres Ergebnis hat und bei einem der beiden echt besser ist. Die Länder, die \
    niemand übertrifft, bilden die Grenze, nach dem Ökonomen Vilfredo Pareto auch \
    Pareto-Grenze genannt.",
    "Ein Land abseits der Grenze könnte, nur an diesen beiden Größen gemessen, dasselbe Ergebnis \
    für weniger Geld haben oder ein besseres für dasselbe. Warum, sagt die Grenze nicht: Andere \
    Größen, die das Bild nicht zeigt, können den Abstand erklären."]
  formulas := #[
    "a übertrifft b ⇔ Kosten(a) ≤ Kosten(b) ∧ Ergebnis(a) ≥ Ergebnis(b) ∧ \
      (Kosten(a) < Kosten(b) ∨ Ergebnis(a) > Ergebnis(b))",
    "Grenze = { b | kein a übertrifft b }, nach Kosten geordnet"]
  assumptions := #["Niedrigere Kosten sind besser, und ein höheres Ergebnis ist besser."]

/-- The model of a working life in German. -/
def lifeCycleDe : ModelText where
  name := "Beitrag über ein Erwerbsleben"
  summary := "Der Anteil jedes Lohns, den ein Arbeitnehmer bei einer gegebenen Rendite über der \
    Inflation für eine gegebene Rente einzahlen muss."
  description := #[
    "Ein Arbeitnehmer zahlt in jedem Arbeitsjahr denselben Anteil seines Lohns ein. Die Löhne \
    steigen mit einer festen Rate über der Inflation. Der Beitrag jedes Jahres erzielt bis zum \
    Ruhestand eine feste reale Rendite. Die Rente ist ein fester Anteil des letzten Lohns und \
    steigt in jedem Jahr des Ruhestands mit den Löhnen; was von den Ersparnissen übrig ist, \
    erzielt weiter dieselbe Rendite.",
    "Der Beitragssatz ist der, bei dem die Ersparnisse zum Rentenbeginn die Renten genau \
    bezahlen. Eine Rente, die aus den laufenden Löhnen gezahlt wird, erzielt in diesem Sinn das \
    Wachstum der Lohnsumme (Samuelson 1958, Aaron 1966); eine angesparte und angelegte erzielt, \
    was die Märkte zahlen."]
  formulas := #[
    "C(r) = Σₖ₌₀ⁿ⁻¹ gᵏ (1 + r)ⁿ⁻¹⁻ᵏ ÷ gⁿ⁻¹, die Ersparnisse zum Rentenbeginn je Einheit des \
    letzten Lohns",
    "P(r) = Σⱼ₌₀ᵐ⁻¹ gʲ⁺¹ ÷ (1 + r)ʲ, der Wert der Renten zum Rentenbeginn je Einheit des letzten \
    Lohns",
    "Beitragssatz = Ersatzquote × P(r) ÷ C(r)"]
  assumptions := #[
    "Erwerbsleben, Ruhestand und Lohnwachstum sind für alle gleich und fest.",
    "Die Renditen sind stetig und sicher: kein Verlustjahr, keine Gebühren, keine Steuern, keine \
    Kosten für die Umwandlung der Ersparnisse in eine lebenslange Rente. Eine Marktrendite trägt \
    ein Risiko, das das Wachstum der Lohnsumme nicht in gleicher Weise trägt; die beiden Sätze \
    sind also, was jede Rendite kaufen würde, wenn sie sicher erzielt würde.",
    "Der Wechsel von einem System zum anderen lässt eine Generation doppelt zahlen, für die \
    Renten ihrer Eltern und für die eigenen; das Modell lässt das außer Acht.",
    "Jeder Parameter ist angenommen, nicht gemessen. Die Analyse zeigt das Ergebnis auch für 25 \
    Jahre Ruhestand."]
  parameters := #["Arbeitsjahre", "Jahre im Ruhestand", "Reales Lohnwachstum", "Rente"]
  parameterValues := #["45, angenommen: Arbeit von 20 bis 65",
    "20, angenommen: etwa die Lebenserwartung mit 65", "1 % im Jahr, angenommen",
    "48 % des letzten Lohns, angenommen. Die gesetzliche Haltelinie in Deutschland \
    (Sicherungsniveau vor Steuern) ist ein anderes Maß: eine Standardrente im Verhältnis zum \
    Durchschnittslohn, nicht zum eigenen letzten Lohn"]
  references := #[
    "Samuelson, P. A. (1958), An Exact Consumption-Loan Model of Interest, Journal of Political \
    Economy 66(6).",
    "Aaron, H. (1966), The Social Insurance Paradox, Canadian Journal of Economics 32(3)."]

/-- The return of paying from current wages in German. -/
def wageBillReturnDe : ModelText where
  name := "Rendite der Umlagefinanzierung"
  summary := "Das durchschnittliche Wachstum der Lohnsumme über der Inflation in zwanzig Jahren: \
    was eine aus den laufenden Löhnen gezahlte Rente erzielt."
  description := #[
    "Wenn die heutigen Arbeitnehmer die heutigen Rentner bezahlen, finanzieren die Beiträge jedes \
    Jahres die Renten dieses Jahres. Die Renten können nur so schnell wachsen wie die Lohnsumme, \
    aus der die Beiträge stammen: die Zahl der Arbeitnehmer mal ihre Löhne. Dieses Wachstum ist \
    die Rendite des Systems.",
    "Die Lohnsumme ist hier das Arbeitnehmerentgelt der Volkswirtschaftlichen \
    Gesamtrechnungen, einschließlich der Arbeitgeberbeiträge, bereinigt mit dem \
    Verbraucherpreisindex. Die Rendite ist das durchschnittliche jährliche Wachstum über zwanzig \
    Jahre: vom Stand 2004 bis zu dem von 2024, dieselben zwanzig Jahre 2005–2024, über die die \
    OECD die Renditen der Pensionsfonds mittelt.",
    "Die Lohnsumme wächst, weil mehr Menschen arbeiten oder weil jeder mehr verdient. Teilt man \
    sie durch das Wachstum des Durchschnittslohns je Vollzeitstelle, trennt man beides."]
  formulas := #["Rendite = ((W_letztes ÷ P_letztes) ÷ (W_erstes ÷ P_erstes))^(1 ÷ Jahre) − 1"]
  assumptions := #[
    "Die vergangenen zwanzig Jahre sagen etwas über die nächsten vierzig. In ihnen stieg die \
    Beschäftigung in vielen Ländern, auch in Deutschland; eine schrumpfende Erwerbsbevölkerung \
    senkt die Rendite, wenn die Löhne nicht schneller wachsen.",
    "Die Volkswirtschaftlichen Gesamtrechnungen der letzten Jahre sind vorläufig und können \
    revidiert werden."]

/-- The median in German. -/
def medianDe : ModelText where
  name := "Median"
  summary := "Der mittlere Wert: Die Hälfte der Länder liegt darüber, die Hälfte darunter."
  description := #[
    "Der Median einer Menge von Zahlen ist die mittlere, wenn sie sortiert sind, oder der \
    Mittelwert der beiden mittleren, wenn es eine gerade Anzahl ist. Anders als der \
    Durchschnitt wird er von wenigen extremen Werten nicht verschoben."]

/-- Amounts in today's prices in German. -/
def realPricesDe : ModelText where
  name := "In heutigen Preisen"
  summary := "Ein Geldbetrag in den Preisen eines Jahres, meist des letzten, mit dem \
    Verbraucherpreisindex umgerechnet."
  description := #[
    "Ein Euro von 2005 kaufte mehr als ein Euro heute. Multipliziert man den Betrag jedes Jahres \
    mit dem Verbraucherpreisindex des Basisjahres geteilt durch den seines eigenen Jahres, erhält \
    man, was er in den Preisen des Basisjahres wert war: Beträge verschiedener Jahre lassen sich \
    dann vergleichen.",
    "Der Verbraucherpreisindex misst die Preise dessen, was die Haushalte im Durchschnitt kaufen. \
    Für einen Haushalt, der mehr als der Durchschnitt für Miete oder Energie ausgibt, sind die \
    Preise anders gestiegen."]
  formulas := #["realer Wert(t) = Wert(t) × VPI(Basis) ÷ VPI(t)"]
  assumptions := #["Unterjährige Reihen werden mit dem Jahresindex ihres Jahres bereinigt."]

/-- A reform against the trend before it, in German. -/
def trendEvaluationDe : ModelText where
  name := "Reform im Vergleich zum Trend davor"
  summary := "Ein an die Jahre vor einer Reform angepasster Trend, mit seinem \
    95-%-Prognoseintervall fortgeschrieben: was die Reihe wahrscheinlich getan hätte, wenn sich \
    nichts geändert hätte."
  description := #[
    "Ein Trend wird nach der Methode der kleinsten Quadrate an die Beobachtungen der Jahre \
    angepasst, bevor die Reform in Kraft trat, oder bevor sie angekündigt wurde, wenn man sich \
    von da an auf sie einstellen konnte. Er wird über die Jahre danach fortgeschrieben, mit dem \
    95-%-Prognoseintervall der Anpassung: dem Bereich, in den eine neue Beobachtung 95 von \
    100 Malen fiele, wenn der Trend wie zuvor weiterliefe.",
    "Eine Beobachtung zählt nur dann als vor der Reform, wenn ihr Zeitraum schon abgelaufen war, als die \
    Reform bekannt wurde, und als danach, sobald ihr Zeitraum nach dem Inkrafttreten endet: Das \
    Jahr einer Reform, die im September in Kraft trat, gehört zu den Jahren danach, nicht zum \
    Trend.",
    "Ein Trend wird nicht über einen Bruch der Reihe hinweg angepasst, den der Anbieter \
    kennzeichnet oder der Katalog verzeichnet. Bricht die Reihe in den Jahren davor, wird der \
    Trend an die Jahre ab dem Bruch angepasst. Bricht sie nach der Reform, werden nur die Jahre \
    nach der Reform bis zum Bruch ausgewertet; bricht sie vor dem ersten von ihnen, sind die \
    Jahre davor mit denen danach nicht vergleichbar, und es wird keine Abweichung angegeben. An \
    einem gespeicherten Trend, der über einen Bruch hinweg angepasst wurde, wird nicht gemessen.",
    "Nach der Reform wird jede Beobachtung mit dem Trend verglichen: Die Abweichung ist die \
    Beobachtung abzüglich des Trends, und eine Beobachtung außerhalb des Intervalls wäre \
    unwahrscheinlich, wenn allein der Trend wirkte. Dasselbe Modell wird an die Jahre nach der Reform \
    angepasst, um die Raten zu vergleichen.",
    "Drei Trends sind möglich: eine Gerade, stetiges Wachstum (eine Gerade durch die \
    Logarithmen) und ein konstantes Niveau, der Durchschnitt der Jahre davor. Jede Reihe hat den, \
    der zu ihr passt; Geldbeträge werden preisbereinigt betrachtet.",
    "Für eine Reform, die sich in den Daten noch nicht zeigt, wird der Trend angepasst und \
    gespeichert, bevor Daten nach der Reform veröffentlicht sind (`polity freeze`), und nicht \
    neu angepasst, sobald sie vorliegen: Der Maßstab steht vor dem Ergebnis fest. Ein \
    gespeicherter Trend, der sich als über einen Bruch hinweg angepasst erweist, wird ab dem \
    Bruch neu angepasst, solange keine Daten nach der Reform vorliegen, und die Seite sagt, \
    wann.",
    "Die Abweichung zeigt, was geschah, nicht, was es verursachte: Andere Reformen und \
    Ereignisse derselben Jahre bewegen dieselben Reihen. Die im Katalog verzeichneten werden \
    bei jeder Auswertung genannt: die Reformen, von denen erwartet wurde, dass sie dieselbe \
    Reihe bewegen, und die Rezessionen und die Pandemie, die alle Reihen bewegen."]
  formulas := #[
    "Trend(t) = a + b·t, nach der Methode der kleinsten Quadrate an die Jahre davor angepasst",
    "95-%-Intervall(t) = Trend(t) ± t₀,₉₇₅(n − 2) · s · √(1 + 1/n + (t − t̄)² / Σ(tᵢ − t̄)²)",
    "Niveau: Trend(t) = ȳ, der Mittelwert der Jahre davor; 95-%-Intervall = ȳ ± t₀,₉₇₅(n − 1) · s \
    · √(1 + 1/n)",
    "Abweichung(t) = beobachtet(t) − Trend(t)"]
  parameters := #["Jahre auf jeder Seite"]
  assumptions := #[
    "Ohne die Reform wäre die Reihe so weitergelaufen wie in den Jahren davor.",
    "Die Beobachtungen streuen unabhängig um den Trend; bei einer Reihe, die sich in langen \
    Wellen bewegt, ist das Intervall zu eng."]
  references := #["Student (1908), The Probable Error of a Mean, Biometrika 6(1)."]

/-- The outcome for the money in German. -/
def healthRegressionDe : ModelText where
  name := "Ergebnis für das Geld"
  summary := "Eine Regressionsgerade eines Gesundheitsergebnisses auf den Logarithmus der \
    Ausgaben je Einwohner, über die Länder: wie viel besser oder schlechter jedes Land \
    abschneidet, als seine Ausgaben erwarten lassen."
  description := #[
    "Jedes Land ist ein Punkt: seine Ausgaben je Einwohner im letzten Jahr mit beiden Angaben \
    und sein Ergebnis in diesem Jahr. Die Gerade wird nach der Methode der kleinsten Quadrate an \
    das Ergebnis über dem natürlichen Logarithmus der Ausgaben angepasst, weil jeder zusätzliche \
    Euro weniger Gesundheit kauft als der vorige: Über die Länder flacht das Ergebnis mit \
    steigenden Ausgaben ab.",
    "Die Steigung gibt an, wie sich das Ergebnis ändert, wenn sich die Ausgaben verdoppeln \
    (Steigung × ln 2). Das Residuum eines Landes, sein Ergebnis abzüglich des Werts der Geraden \
    bei seinen Ausgaben, gibt an, wie viel besser oder schlechter es abschneidet als Länder mit \
    denselben Ausgaben. R² gibt an, welchen Teil der Streuung der Ergebnisse die Ausgaben \
    erklären; der p-Wert, wie wahrscheinlich eine so steile Steigung wäre, wenn die Ausgaben \
    keinen Unterschied machten.",
    "Die Ausgaben werden in Kaufkraftstandards (KKS) gemessen: Euro, bereinigt um das \
    Preisniveau jedes Landes, sodass ein KKS überall etwa gleich viel kauft."]
  formulas := #[
    "Ergebnis = a + b · ln(Ausgaben je Einwohner) + Residuum, nach kleinsten Quadraten angepasst",
    "Änderung je Verdopplung der Ausgaben = b · ln 2",
    "t = b ÷ se(b), mit n − 2 Freiheitsgraden"]
  assumptions := #[
    "Die Ausgaben sind nicht die einzige Ursache des Ergebnisses: Einkommen, Rauchen, Ernährung, \
    Alkohol, Ungleichheit und Alter unterscheiden sich zwischen den Ländern, und die Gerade \
    lässt sie im Residuum.",
    "Die Länder werden in ihrem letzten Jahr mit beiden Angaben verglichen, das um ein oder zwei \
    Jahre abweichen kann.",
    "Die behandelbare Sterblichkeit misst Todesfälle, die eine Behandlung hätte verhindern \
    können; über die Lebensqualität, die das System bringt, oder über Wartezeiten und Zugang \
    sagt sie nichts."]
  references := #[
    "OECD/Eurostat (2022), Avoidable mortality: OECD/Eurostat lists of preventable and \
    treatable causes of death.",
    "Preston, S. H. (1975), The changing relation between mortality and level of economic \
    development, Population Studies 29(2)."]

/-- The high performers in German. -/
def highPerformersDe : ModelText where
  name := "Leistungsstarke Länder"
  summary := "Die Länder, die je Einwohner weniger ausgeben als der Median und ein besseres \
    Ergebnis haben als der Median."
  description := #[
    "Welche Länder als erfolgreich bei geringem Aufwand gelten, wird nicht von Hand gewählt, \
    sondern folgt aus einer Regel: Ausgaben unter dem Median der verglichenen Länder und ein \
    Ergebnis besser als deren Median. Die Regel ist absichtlich grob: Ein Leser kann sie an den \
    beiden Zahlen jedes Landes nachprüfen."]
  formulas := #["leistungsstark ⇔ Ausgaben < Median(Ausgaben) ∧ Ergebnis besser als \
    Median(Ergebnis)"]

/-- Health spending in wages in German. -/
def spendingInWagesDe : ModelText where
  name := "Gesundheitsausgaben in Löhnen"
  summary := "Die Gesundheitsausgaben je Einwohner als Anteil am durchschnittlichen \
    Jahreslohn: wie viel Versorgung, die vor allem aus der Arbeit von Menschen besteht, das Geld \
    eines Landes kauft."
  description := #[
    "Kaufkraftstandards bereinigen die Ausgaben um das allgemeine Preisniveau: Ein KKS kauft in \
    jedem Land etwa denselben Korb von Waren und Dienstleistungen. Versorgung ist aber vor allem \
    Arbeit, und die Löhne unterscheiden sich zwischen den Ländern viel stärker als die Preise \
    international gehandelter Waren. In einem Land, in dem die Löhne gemessen an den Preisen \
    niedrig sind, bezahlt ein für Gesundheit ausgegebener KKS mehr Stunden von Ärzten und \
    Pflegekräften als in einem Land mit hohen Löhnen. Ökonomen nennen die Ursache die \
    Baumolsche Kostenkrankheit: Dienstleistungen, deren Produktivität langsam wächst, werden \
    dort teurer, wo die Löhne hoch sind.",
    "Teilt man die Gesundheitsausgaben je Einwohner durch den durchschnittlichen Jahreslohn je \
    Vollzeitbeschäftigten, beide in Landeswährung desselben Jahres, zählt man die Ausgaben in \
    Einheiten heimischer Arbeit. Das Verhältnis braucht weder einen Wechselkurs noch eine \
    Kaufkraftparität.",
    "Die beiden Sichtweisen beantworten verschiedene Fragen. In KKS sind die Ausgaben das, worauf \
    die Menschen an anderen Käufen verzichten; in Löhnen ungefähr, wie viel Arbeit sie kaufen. \
    Keine misst die Menge der Versorgung, wofür gesundheitsspezifische Kaufkraftparitäten nötig \
    wären."]
  formulas := #["Ausgaben in Löhnen = Gesundheitsausgaben je Einwohner ÷ durchschnittlicher \
    Jahreslohn × 100"]
  assumptions := #[
    "Der Durchschnittslohn der gesamten Wirtschaft steht für die Bezahlung der Beschäftigten im \
    Gesundheitswesen. Wo Ärzte oder Pflegekräfte im Vergleich zu anderen Ländern viel mehr oder \
    viel weniger als der Durchschnitt verdienen, schätzt das Verhältnis falsch ein, wie viel \
    Arbeit das Geld kauft.",
    "Nur ein Teil der Gesundheitsausgaben bezahlt Löhne. Arzneimittel und Medizinprodukte werden \
    auf Weltmärkten zu Preisen gekauft, die nicht den heimischen Löhnen folgen; für diesen Teil \
    sind KKS oder Wechselkurse der bessere Maßstab.",
    "Als Lohn zählen die Bruttolöhne und -gehälter je Vollzeitäquivalent, ohne die \
    Sozialbeiträge der Arbeitgeber, die in manchen Ländern mehr zu den Arbeitskosten beitragen \
    als in anderen."]
  references := #[
    "Baumol, W. J. (1967), Macroeconomics of unbalanced growth: the anatomy of urban crisis, \
    American Economic Review 57(3).",
    "OECD (2023), Average annual wages (indicator), definitions and sources.",
    "Eurostat/OECD (2012), Eurostat-OECD Methodological Manual on Purchasing Power Parities."]

/-- Index numbers in German. -/
def indexNumbersDe : ModelText where
  name := "Index, Basisjahr = 100"
  summary := "Eine Reihe geteilt durch ihren Mittelwert in einem Basisjahr, mal 100: Reihen in \
    verschiedenen Einheiten lassen sich auf einer Skala zeichnen."
  description := #[
    "Ein Index von 120 bedeutet 20 % mehr als im Basisjahr. Zwei auf dasselbe Jahr bezogene \
    Reihen zeigen, welche seitdem schneller gewachsen ist, aber nicht, welche größer war: Die \
    Wahl des Basisjahres entscheidet, wo sie beginnen."]
  formulas := #["Index(t) = Wert(t) ÷ Mittelwert der Werte im Basisjahr × 100"]

/-- The synthetic control in German. -/
def syntheticControlDe : ModelText where
  name := "Synthetische Kontrolle"
  summary := "Wie sich eine Zielgröße in einem Land ohne eine Reform entwickelt hätte, geschätzt als \
    der gewichtete Durchschnitt anderer Länder, der ihr in den Jahren davor am besten folgt."
  description := #[
    "Das Land mit der Reform wird mit einem synthetischen Zwilling verglichen: einem gewichteten \
    Durchschnitt von Ländern, die die Reform nicht erreichte, den Vergleichsländern. Die Gewichte \
    sind nicht negativ und ergeben zusammen eins; der Zwilling ist also eine Mischung realer \
    Länder und extrapoliert nie über sie hinaus. Sie werden so gewählt, dass die Zielgröße des \
    Zwillings der des Landes in den Jahren vor der Reform so genau wie möglich folgt, nach der \
    Methode der kleinsten Quadrate. Danach ist der Abstand zwischen dem Land und seinem \
    Zwilling die Schätzung dessen, was die Reform verändert hat.",
    "Ob ein Abstand ungewöhnlich ist, zeigen Placebos. Jedes Vergleichsland wird der Reihe nach \
    so behandelt, als hätte es die Reform im selben Jahr gehabt, mit den übrigen \
    Ländern als seinem Kreis der Vergleichsländer. Für jedes wird die Wurzel der mittleren \
    quadratischen Abweichung nach der Reform durch die davor geteilt, damit ein Land, dem sein Zwilling vorher \
    schlecht folgt, nicht als große Wirkung zählt. Der Rang des Landes mit der Reform unter \
    diesen Verhältnissen, geteilt durch die Zahl der Länder, ist ein Permutations-p-Wert: die \
    Wahrscheinlichkeit eines mindestens so großen Verhältnisses, wenn die Reform einem \
    zufälligen Land gegeben worden wäre. Ein Placebo, dem sein Zwilling vorher schlecht folgte, \
    ist ein schlechter Vergleich, und sein Verhältnis ist zufällig groß oder klein; der Rang wird \
    deshalb auch nur unter den Placebos angegeben, deren Anpassungsfehler vorher höchstens \
    einige Male so groß ist wie der des Landes mit der Reform, eine Auswahl nach Abadie, Diamond \
    und Hainmueller (2010). Das Verhältnis ist groß, gleich in welche Richtung der Abstand geht.",
    "Derselbe Vergleich mit gleichen Gewichten für alle Vergleichsländer ist ein \
    Differenz-von-Differenzen-Vergleich: die Veränderung des Abstands zwischen dem Land und dem \
    Mittel der anderen von den Jahren davor zu den Jahren danach.",
    "Die Gewichte werden durch ein beschleunigtes projiziertes Gradientenverfahren auf dem \
    Simplex gefunden, dessen Impuls neu startet, wenn ein Schritt gegen ihn läuft. Das Problem \
    ist konvex, also wird der kleinste Anpassungsfehler gefunden. Wo sich Vergleichsländer sehr \
    ähnlich entwickeln, ist der Anpassungsfehler nahezu flach: Er stellt sich nach wenigen \
    tausend Schritten ein, die Gewichte und die von ihnen abhängigen Abstände danach erst viel \
    später. Das Verfahren hält deshalb erst an, wenn sich kein Gewicht in einem Schritt um mehr \
    als 10⁻¹² ändert, was bis zu einige zehntausend Schritte dauert. Wo es mehr \
    Vergleichsländer als Jahre davor gibt, können mehrere Sätze von Gewichten gleich gut passen, \
    und der gefundene ist einer davon; die Anpassungen, die jeweils ein Vergleichsland \
    weglassen, zeigen, wie sehr das Ergebnis davon abhängt."]
  formulas := #[
    "w = argmin Σₜ₍vorher₎ (yₜ − Σⱼ wⱼ xⱼₜ)²  unter wⱼ ≥ 0, Σⱼ wⱼ = 1",
    "synthetisch(t) = Σⱼ wⱼ xⱼₜ;  Abstand(t) = y(t) − synthetisch(t)",
    "Verhältnis = √(mittlerer Abstand² nachher) ÷ √(mittlerer Abstand² vorher);  p = Rang des \
    Verhältnisses ÷ Zahl der Länder",
    "gefiltertes p = Rang unter den Placebos mit Anpassungsfehler vorher ≤ k × dem des Landes mit \
    der Reform ÷ ihrer Zahl + 1",
    "Differenz-von-Differenzen = mittlerer Abstand nachher − mittlerer Abstand vorher, mit \
    wⱼ = 1 ÷ Zahl der Vergleichsländer"]
  assumptions := #[
    "Kein Vergleichsland hatte nach dem Reformjahr eine eigene Reform oder einen eigenen Schock, \
    der die Zielgröße bewegte: Ein Vergleichsland, das eine eigene Krise trifft, lässt das Land mit \
    der Reform besser aussehen, als es war. Vergleichsländer werden nach einer angegebenen Regel \
    aufgenommen oder weggelassen, und das Ergebnis wird für andere Kreise von Vergleichsländern gezeigt.",
    "Die Reform bewegte die Zielgröße der Vergleichsländer nicht: kein Übergreifen über Handel oder \
    Löhne vom Land mit der Reform auf seine Nachbarn.",
    "Was die Zielgröße des Landes in den Jahren davor bestimmte, beobachtet oder nicht, wirkt danach \
    auf dieselbe Weise weiter: Ein Zwilling, der dem Land nur zufällig folgte, bildet es \
    nicht ab. Eine lange und genaue Anpassung davor macht das wahrscheinlicher; der Anpassungsfehler \
    vorher wird angegeben.",
    "Die Gewichte werden an die Zielgröße selbst in jedem Jahr davor angepasst, nicht an andere \
    erklärende Merkmale wie Einkommen oder Wirtschaftsstruktur; so kann die Wahl dieser Merkmale \
    das Ergebnis nicht lenken.",
    "Ein Placebo-p-Wert ist nur so fein wie die Zahl der Vergleichsländer: Bei n Ländern kann er \
    nicht kleiner sein als 1 ÷ n.",
    "Die Zielgröße wird in jedem Land und Jahr gleich gemessen; ein Bruch in der Reihe eines \
    Landes erzeugt einen eigenen Abstand."]

/-- The model of AI and the labour market in German. -/
def aiLabourMarketDe : ModelText where
  name := "Aufgaben, KI und der Arbeitsmarkt"
  summary := "Eine Volkswirtschaft, in der KI Aufgaben von zwei Gruppen von Arbeitskräften \
    übernimmt, jede mit einem eigenen Arbeitsmarkt, Jahr für Jahr ab 2025: Arbeitslosigkeit, \
    Löhne, Lohnquote, Produktion, Konsum und Ungleichheit."
  description := #[
    "Die Produktion entsteht aus gewöhnlichem Kapital und einer Reihe von Aufgaben (Acemoglu und \
    Restrepo). Jede Aufgabe wird entweder von Arbeitskräften einer von zwei Gruppen erledigt oder, \
    sobald sie automatisiert ist, von KI-Kapital: Software, Rechenleistung, Robotern. Die Gruppen \
    sind Arbeitskräfte ohne Hochschulabschluss, deren Arbeit stärker aus Routine besteht, und \
    solche mit Hochschulabschluss. Vier Kräfte verschieben Aufgaben: Was KI kann, wächst entlang einer \
    logistischen Kurve der Fähigkeiten; Unternehmen automatisieren, was KI kann, in endlichem \
    Tempo und nur dort, wo sie billiger ist als Arbeit; neue Aufgaben, bei denen Arbeit im Vorteil \
    ist, entstehen fortlaufend und verdünnen den automatisierten Anteil; und KI macht \
    Arbeitskräfte in den Aufgaben, die ihnen bleiben, produktiver.",
    "Arbeit und von KI erledigte Aufgaben werden mit einer Substitutionselastizität unter eins \
    kombiniert: Je weniger es von der Arbeit gibt, die nur Menschen erledigen, desto mehr ist sie \
    wert. Zwischen den beiden Gruppen von Arbeitskräften liegt die Elastizität über eins, wie es \
    Schätzungen der Lohnprämie für einen Hochschulabschluss nahelegen.",
    "Jede Gruppe hat einen Arbeitsmarkt mit Suchfriktionen (Diamond, Mortensen und Pissarides): \
    Unternehmen schreiben Stellen aus, Löhne werden verhandelt, und Arbeitskräfte verlieren und \
    finden Stellen mit Raten, die davon abhängen, wie angespannt der Markt ist. Eine Arbeitskraft, \
    deren Aufgaben automatisiert werden, verliert ihre Stelle mit einer gewissen \
    Wahrscheinlichkeit und muss umschulen, bevor sie wieder sucht: Das ist die strukturelle \
    Arbeitslosigkeit. Die friktionelle Arbeitslosigkeit ist die Quote, die die aktuellen Ströme \
    ohne Verdrängung aufrechterhielten. Arbeitslose wandern allmählich in die besser bezahlte \
    Gruppe ab.",
    "Die Haushalte sparen einen Teil ihres Einkommens, der mit der Rendite des Kapitals steigt, \
    und halten gewöhnliches und KI-Kapital so, dass beide nach Steuern dasselbe einbringen. Der \
    Staat besteuert Arbeit, Kapital und das Nettoeinkommen des KI-Kapitals und zahlt \
    Sozialleistungen, ein Grundeinkommen und Umschulung; ein Transfer im Verhältnis zum \
    Markteinkommen gleicht seinen Haushalt aus. Die Einkommen der Kapitaleigner und der \
    beschäftigten und arbeitslosen Arbeitskräfte jeder Gruppe ergeben einen Gini-Koeffizienten: \
    eine Untergrenze, da die Einkommen innerhalb jeder Gruppe gleich sind.",
    "Das Modell rechnet in Quartalsschritten und berichtet jedes Jahr. Geldwerte sind relativ zur \
    Produktion je Erwachsenen im ersten Jahr angegeben."]
  assumptions := #[
    "Ein Gut: Die relativen Preise von Waren und Dienstleistungen ändern sich nicht, nur der des \
    KI-Kapitals.",
    "Die Technologie ist ein Pfad, kein Ergebnis: die Fähigkeiten, der Anteil der Aufgaben, den KI \
    je erledigen kann, und die Rate neuer Aufgaben sind Entscheidungen des Szenarios. Neue \
    Aufgaben sind nicht produktiver als alte.",
    "Das Sparen folgt einer Regel, nicht einem Plan: Es steigt mit der Rendite des Kapitals bis \
    auf 40 % des Einkommens.",
    "Eine geschlossene Volkswirtschaft mit zwei Gruppen von Arbeitskräften und festen Anteilen \
    am Vermögen.",
    "Verdrängung, Umschulung und Wechsel zwischen den Gruppen sind reduzierte Formen ohne \
    empirische Entsprechung in den verwendeten Daten: Sie bestimmen die Höhe des Höchststands der \
    Arbeitslosigkeit.",
    "Das Arbeitsangebot reagiert nicht auf Löhne oder ein Grundeinkommen, außer über die \
    Maßnahme zur Arbeitszeit."]
  formulas := #[
    "Y = Z · K^β · X^(1−β)",
    "X = CES_σ((S_C, S_L), (C, B)),  B = S_L · CES_σL(S_g ÷ S_L, h A_g E_g ÷ S_L)",
    "S_C = Σ_g a_g m_g,  S_g = (1 − a_g) m_g",
    "c(t) = 1 ÷ (1 + e^(−k (t − t_mid)))",
    "dφ_g/dt = k c(t) (φ̄_g − φ_g) − ν_g φ_g",
    "da_g/dt = κ π_g (φ_g − a_g)⁺ − ν_g a_g",
    "π_g = logistic(ln[(w_g ÷ h A_g) ÷ (p_C (r ÷ (1 − τ_C) + δ_C + g_p))] ÷ ς)",
    "c_g y_g ÷ q(θ_g) = (1 − η)(y_g − z_g) ÷ (r̄ + s_g + η f(θ_g)),  f(θ) = μ θ^(1−ξ)",
    "w_g = min(y_g, (1 − η) z_g + η y_g (1 + c_g θ_g)),  z_g = (b + ℓ) w_g(vorher)",
    "verdrängt_g = χ · κ π_g (φ_g − a_g)⁺ dt ÷ (1 − a_g) · E_g",
    "Lohnquote = Σ_g w_g E_g ÷ Y",
    "Gini = Σ_i Σ_j p_i p_j |y_i − y_j| ÷ (2 P Σ_i p_i y_i)"]
  references := #[
    "Acemoglu, D. und Restrepo, P. (2018). The race between man and machine. American \
    Economic Review 108(6).",
    "Acemoglu, D. und Restrepo, P. (2022). Tasks, automation, and the rise in US wage \
    inequality. Econometrica 90(5).",
    "Pissarides, C. (2000). Equilibrium Unemployment Theory, 2. Aufl. MIT Press.",
    "Katz, L. und Murphy, K. (1992). Changes in relative wages, 1963–1987. Quarterly Journal \
    of Economics 107(1).",
    "AI and society: Spezifikation des Modells. \
    https://github.com/chrisflav/ai-and-society/blob/main/docs/model.md"]
  parameters := #[
    "σ, Elastizität zwischen KI- und Arbeitsaufgaben",
    "σ_L, Elastizität zwischen den Gruppen",
    "β, Kapitalelastizität",
    "t_mid, k, Mittelpunkt und Steilheit der Fähigkeiten",
    "φ̄, Anteil der Aufgaben, den KI bei vollen Fähigkeiten erledigen kann",
    "κ, Einführungsrate",
    "ν, neue Aufgaben",
    "α, Produktivitätsgewinn durch KI bei vollen Fähigkeiten",
    "μ, Rate, mit der Arbeitslose eine Stelle finden",
    "s, Trennungsraten",
    "χ, Anteil der verdrängten Arbeitskräfte, die ihre Stelle verlieren",
    "ρ_M, Umschulungsrate",
    "δ_C, g_p, Abschreibung und Preisrückgang des KI-Kapitals",
    "τ_L, τ_K, Steuern auf Arbeit und Kapital"]
  parameterValues := #[
    "0,7 (Literatur, 0,5–0,9)",
    "1,4 (Katz und Murphy 1992)",
    "0,356 (geschätzt)",
    "2040, 0,2 je Jahr (Szenario)",
    "0,45 / 0,40 (Szenario)",
    "0,094 je Jahr (Verbreitung früherer Technologien)",
    "0,4 % / 0,6 % der Aufgaben je Jahr (Acemoglu und Restrepo 2019)",
    "10 % / 15 % (Feldexperimente)",
    "5,53 je Jahr (Ströme des CPS)",
    "0,244 / 0,127 je Jahr (geschätzt)",
    "0,5 (keine Schätzung, 0,25–0,75)",
    "0,5 je Jahr (keine Schätzung, 0,25–1)",
    "0,286, 0,041 je Jahr (BEA, IKT)",
    "30 %, 25 %"]

/-- The calibration and back-test of the model of AI and the labour market in German. -/
def aiLabourCalibrationDe : ModelText where
  name := "Kalibrierung und Backtest des KI-Arbeitsmarktmodells"
  summary := "Wie die Parameter des Modells von KI und Arbeitsmarkt aus Daten der Vereinigten \
    Staaten von 2015–2024 gesetzt werden und wie sich das Modell schlägt, wenn es ab 1980 auf die \
    Computerisierung angewandt wird."
  description := #[
    "Parameter mit einer direkten Entsprechung in den Daten werden aus ihnen bestimmt: Abschreibung \
    und Preisrückgang des KI-Kapitals sind die der Informations- und Kommunikationstechnik (IKT) \
    in den Anlagevermögensrechnungen des BEA, die Rate, mit der Arbeitslose eine Stelle finden, \
    stammt aus den Strömen des Current Population Survey, das Einführungstempo aus der \
    Verbreitung von 31 Haushaltstechnologien seit 1900.",
    "Sieben Parameter ohne Entsprechung werden so geschätzt, dass das erste Jahrzehnt des Modells \
    acht Kennzahlen der Daten trifft: die Lohnquote, das IKT-Kapital im Verhältnis zum BIP, die \
    Lohnprämie für einen Hochschulabschluss, die Investitionen, das Wachstum des BIP je Kopf, die \
    Arbeitslosigkeit mit und ohne Hochschulabschluss und ein stabiles Verhältnis von Vermögen zu \
    Produktion. Jede Kennzahl wird danach gewichtet, wie genau sie bekannt ist, beurteilt nach der \
    Streuung alternativer Maße. Das Wachstum wird in einem Lauf ohne neue KI getroffen, da es in \
    den Jahren der Daten keine gab.",
    "Die Suche dauert etwa eine halbe Stunde und wird von der Studie durchgeführt \
    (`ai-society calibrate`); polity übernimmt ihre Schätzungen und prüft, dass sie die Kennzahlen \
    reproduzieren.",
    "Der Backtest rechnet dasselbe Modell ab 1980, mit der IKT als KI-Kapital. Er ist auf die \
    Wirtschaft von 1980, den Verlauf des IKT-Kapitals, das Wachstum der Produktion je \
    Erwerbstätigen und den Anteil der Hochschulabsolventen 2015 kalibriert und lässt die \
    Lohnquote, die Löhne nach Bildung und die Arbeitslosigkeit frei. Eine Variante fügt einen \
    eigenen Produktivitätstrend für Arbeitskräfte mit Hochschulabschluss hinzu, so geschätzt, \
    dass er die Lohnprämie von 2015 trifft."]
  formulas := #[
    "Schätzung = argmin Σ_k ((m_k(θ) − d_k) ÷ sd_k)²",
    "Var θ ≈ (J'WJ)⁻¹,  J = ∂m ÷ ∂θ,  W = diag(1 ÷ sd²)",
    "δ_K = (δ Ω − δ_C c) ÷ (Ω − c)",
    "κ = k ÷ 2, k die mittlere logistische Steigung früherer Technologien"]
  assumptions := #[
    "Die Unsicherheiten der Zielgrößen sind Urteile, keine Stichprobenfehler.",
    "Die IKT steht für das KI-Kapital: ihre Abschreibung, ihr Preisrückgang und ihr \
    Anfangsanteil.",
    "Die Elastizität σ, Verdrängung und Umschulung und die künftigen Fähigkeiten sind durch die \
    Daten nicht identifiziert: Jeder Wert von σ zwischen 0,5 und 0,9 passt etwa gleich gut."]
  parameters := #[
    "Lohnquote, 2015–2023",
    "IKT-Kapital, 2015–2024",
    "Lohnprämie, 2015–2024",
    "Investitionen, 2015–2024",
    "Wachstum des BIP je Kopf, 2000–2024",
    "Arbeitslosigkeit ohne und mit Hochschulabschluss"]
  parameterValues := #[
    "0,589 (PWT)",
    "11,5 % des BIP (BEA)",
    "2,07 (Census)",
    "21,5 % des BIP (BEA)",
    "1,34 % je Jahr im Datenstand des BEA, den die Studie verwendet",
    "4,2 %, 2,25 % (BLS)"]
  references := #[
    "Shimer, R. (2012). Reassessing the ins and outs of unemployment. Review of Economic \
    Dynamics 15(2).",
    "Comin, D. und Hobijn, B. (2004). Cross-country technology adoption. Journal of Monetary \
    Economics 51(1).",
    "Feenstra, R., Inklaar, R. und Timmer, M. (2015). The next generation of the Penn World \
    Table. American Economic Review 105(10).",
    "AI and society: Kalibrierung und Backtest. \
    https://github.com/chrisflav/ai-and-society/blob/main/docs/calibration.md"]

/-- The value chain of AI in German. -/
def aiValueChainDe : ModelText where
  name := "Die Wertschöpfungskette der KI"
  summary := "Wie sich der Gewinn aus KI auf Arbeitskräfte, Rechenleistung und Energie, \
    Modellanbieter, Vermittler, die Eigentümer der Unternehmen, die KI nutzen, und die Verbraucher \
    verteilt."
  description := #[
    "Der Baustein rechnet die Wirtschaft eines Szenarios zweimal, wie angegeben und ohne \
    Fortschritt der KI, und bildet die Differenz: den Gewinn an Nettoproduktion, den Gewinn an \
    Löhnen und die Ausgaben für KI-Dienste, alles zu Wettbewerbspreisen. Er wirkt nicht auf die \
    Wirtschaft zurück.",
    "KI-Dienste erreichen die Unternehmen, die sie nutzen, über drei Stufen: Rechenleistung und \
    Energie, Modellanbieter und Vermittler. Jede Stufe erhebt einen Aufschlag: die Rechenleistung \
    einen, der mit dem Aufbau der Kapazitäten sinkt; Anbieter und Vermittler den des \
    Cournot-Wettbewerbs zwischen einer Zahl von Unternehmen, begrenzt durch die Alternative eines \
    Modells mit offenen Gewichten oder einer Eigenentwicklung des Dienstes. Die Nutzer kaufen \
    beim höheren Preis weniger, entlang einer Nachfragekurve, deren Überschuss bei Preisen in Höhe der Kosten dem \
    Gewinn der Wirtschaft entspricht, was ihre Elastizität festlegt.",
    "Was nach dem Wohlfahrtsverlust, den Fixkosten der Anbieter, dem Gewinn der Arbeitskräfte und \
    den Renten der drei Stufen bleibt, geht an die Unternehmen, die KI nutzen; einen Teil davon \
    geben sie in niedrigeren Preisen an ihre Kunden weiter. Die Barwerte der Teile, mit 3 % je \
    Jahr abgezinst, ergeben den Anteil jeder Gruppe am Überschuss."]
  formulas := #[
    "m = (1 + μ_I)(p_M + θ_I),  p_M = (1 − ω)(1 + μ_M)(p_H + θ_M) + ω (p_H + θ_M),  \
      p_H = (1 + μ_H) θ_H",
    "μ = L ÷ (1 − L),  L = min(1 ÷ (N ε), 0,9)",
    "ε = 1 + Q* ÷ ΔY*",
    "q = m^(−ε),  DWL = Q* [(m^(1−ε) − 1) ÷ (1 − ε) − (m − 1) m^(−ε)]",
    "S = ΔY* − DWL − F,  Arbeitskräfte = (1 − DWL ÷ ΔY*) ΔWB*",
    "Unternehmen = S − Arbeitskräfte − Rechenleistung − Anbieter − Vermittler,  \
      Verbraucher = ρ · Unternehmen"]
  assumptions := #[
    "Die Parameter sind vorläufig, aus Belegen zu Margen, Preisen und Marktanteilen abgeleitet, nicht \
    kalibriert.",
    "Der Gewinn der Arbeitskräfte ist der der Wirtschaft im Wettbewerb, skaliert mit dem \
    Wohlfahrtsverlust: Er reagiert konstruktionsbedingt nicht auf die Kette.",
    "Bei einer Nachfrage mit konstanter Elastizität kann ein Monopolist weniger als 1/e (37 %) \
    des möglichen Überschusses behalten; bei linearer Nachfrage behält er die Hälfte. Keine \
    Evidenz entscheidet zwischen beiden.",
    "Marktstruktur und Preisweitergabe sind Pfade, keine Ergebnisse von Markteintritt oder \
    Regulierung."]
  parameters := #[
    "Kostenanteile: Rechenleistung, Anbieter, Vermittler",
    "Aufschlag der Rechenleistung",
    "Anbieter von Spitzenmodellen",
    "Aufschlag gegenüber offenen Modellen und ihr Anteil",
    "Vermittler, Aufschlag einer Eigenentwicklung",
    "Weitergabe an die Preise",
    "Abzinsungssatz"]
  parameterValues := #[
    "0,5, 0,2, 0,3",
    "150 %, sinkend auf 30 %, Halbwertszeit 4 Jahre",
    "3",
    "100 % → 20 %; 20 % → 35 % der Nutzung",
    "8, 30 %",
    "50 % → 70 %",
    "3 %"]
  references := #[
    "Nordhaus, W. (2004). Schumpeterian profits in the American economy. NBER Working Paper \
    10433.",
    "AI and society: Wer die Gewinne aus KI erhält. \
    https://github.com/chrisflav/ai-and-society/blob/main/docs/value-capture.md"]

/-- The model of crises counted by rule in German. -/
def crisisRulesDe : ModelText where
  name := "Krisen nach Regeln gezählt"
  summary := "Ein Ereignis zählt nur dann als Krise, wenn es die schriftlich festgelegte Regel \
    seines Bereichs erfüllt, mit einer Schwelle und einer Quelle."
  description := #[
    "Ob manche Jahrzehnte mehr Krisen hatten als andere, hängt davon ab, was als Krise zählt. \
    Jeder Bereich (Krieg und militärische Bedrohung, Wirtschaft, Pandemien, Katastrophen, \
    Terrorismus, Fluchtbewegungen) hat eine Regel, die sagt, was zählt und was nicht, und jedes \
    erfasste Ereignis wird an ihr geprüft.",
    "Eine Krise wird in dem Jahrzehnt gezählt, in dem sie begann. Neben der Zahl gibt jedes \
    Jahrzehnt an, in wie vielen seiner Jahre irgendeine Krise andauerte und wie viele Bereiche \
    im selben Jahr höchstens in der Krise waren: Krisen, die sich überlagern, wiegen anders als \
    Krisen, die aufeinander folgen.",
    "Ein Ereignis kann in mehreren Bereichen eine Krise sein: ein Krieg, der Menschen in die \
    Flucht treibt, eine Pandemie, die eine Rezession bringt. Eine solche Krise wird mit der Krise \
    erfasst, aus der sie folgt, und die Zählung je Ereignis lässt sie weg. Eine Wirtschaftskrise \
    übernimmt die Verknüpfung der Ereignisse, nach denen sie benannt ist, also derer ihres \
    ersten Jahres oder des Jahres davor; ein Ereignis später in der Reihe kann ihre ersten Jahre \
    nicht verursacht haben.",
    "Ein Jahrzehnt, das noch nicht vorüber ist, hat weniger Jahre: Krisen je Jahr vergleichen \
    Jahrzehnte unterschiedlicher Länge. Ein Jahrzehnt, in dem ein Bereich erst ab einem späteren \
    Jahr gezählt werden kann, wird in allen Bereichen ab diesem Jahr gezählt."]
  assumptions := #[
    "Die Regeln zählen Ereignisse, nicht, wie bedrohlich sie sich anfühlten oder wie präsent sie \
    in den Nachrichten waren.",
    "Jede Krise wiegt gleich viel: Ein einzelner Anschlag zählt so viel wie ein jahrelanger Krieg \
    oder eine lange Inflation.",
    "Ein Ereignis kann in mehreren Bereichen zählen; die Zählung je Ereignis steht neben der \
    vollen Zählung.",
    "Eine Krise dauert vom ersten bis zum letzten Jahr, das ihre Regel erfüllt, die Jahre \
    dazwischen eingeschlossen, auch wenn sie sie nicht erfüllen.",
    "Die Regeln wurden in Kenntnis der Ereignisse geschrieben: Eine Klausel, die nur ein \
    Ereignis erfüllt, ist in den Ausschlüssen der Regel genannt."]

/-- The model of crises at random in German. -/
def crisesAtRandomDe : ModelText where
  name := "Zufällig verteilte Krisen"
  summary := "Wie stark die Zahl eines Jahrzehnts schwanken würde, wenn Krisen unabhängig \
    voneinander mit konstanter Rate kämen: die Spanne, in die eine Poisson-verteilte Zahl fällt."
  description := #[
    "Kämen Krisen unabhängig voneinander, in jedem Jahr mit derselben durchschnittlichen Rate, \
    so folgte ihre Zahl in einer Spanne von Jahren einer Poisson-Verteilung mit dem Mittelwert \
    Rate × Jahre. Die Spanne, in die sie in neun von zehn Fällen fällt, zeigt, wie weit sich \
    Jahrzehnte allein durch Zufall unterscheiden können.",
    "Eine Zahl außerhalb der Spanne ist für eine konstante Rate ungewöhnlich; eine Zahl innerhalb \
    zeigt nicht, dass die Rate konstant war.",
    "Ein Jahrzehnt, das ausgewählt wurde, weil es das krisenreichste war, ist nicht im Voraus \
    ausgewählt: Von mehreren Jahrzehnten fällt wahrscheinlich eines aus seiner Spanne. Die \
    fairere Prüfung ist die Wahrscheinlichkeit, dass das krisenreichste von allen die \
    beobachtete Rate erreicht."]
  formulas := #["P(k) = e^(−λ) λ^k ÷ k!, λ = Rate × Jahre",
    "P(krisenreichstes ≥ r) = 1 − Π_i P(X_i < r × Jahre_i)"]
  assumptions := #[
    "Krisen sind unabhängig: Krisen, die auseinander hervorgehen, lassen die Zahlen stärker schwanken.",
    "Die Rate ist der Durchschnitt über alle gezählten Jahrzehnte."]

/-- The model of economic crises found in the data in German. -/
def economicCrisisDe : ModelText where
  name := "Wirtschaftskrisen aus den Daten"
  summary := s!"Ein Jahr, in dem das reale BIP sank oder die Verbraucherpreise um \
    {Catalog.inflationThreshold.toUInt64} % oder mehr stiegen, ist ein Jahr der Wirtschaftskrise."
  description := #[
    "Wirtschaftskrisen werden nicht aus einer Liste ausgewählt, sondern in zwei Reihen gefunden: \
    dem Wachstum des realen BIP und dem Anstieg der Verbraucherpreise. Aufeinanderfolgende Jahre, \
    die die Regel erfüllen, bilden eine Krise.",
    "Eine Krise wird nach einem erfassten wirtschaftlichen Ereignis ihres ersten Jahres oder des \
    Jahres davor benannt; ein Ereignis, das später in der Reihe kommt, wird nur erwähnt, denn es \
    kann die Jahre vor ihm nicht erklären.",
    "Die Reihen gelten bis 1990 für Westdeutschland und ab 1991 für Deutschland. Vor 1960 \
    stammen sie aus den langen Reihen des Statistischen Bundesamts."]
  formulas := #[s!"Krisenjahr ⇔ BIP-Wachstum < 0 ∨ Inflation ≥ \
    {Catalog.inflationThreshold.toUInt64} %"]
  parameters := #["Inflationsschwelle"]
  parameterValues := #[s!"{Catalog.inflationThreshold.toUInt64} % im Jahr"]
  assumptions := #[
    "Ein Rückgang der Produktion jeder Größe zählt; eine Verlangsamung ohne Rückgang nicht.",
    "Wirtschaftskrisen werden erst ab dem ersten Jahr mit beiden Reihen gezählt.",
    "Die Inflationsschwelle ist eine Wahl: Die Analyse zeigt, wie viele Krisen andere Schwellen \
    finden würden."]

/-- The models in German. -/
def textsDe : Array (String × ModelText) := #[
  ("pension-calculator", pensionCalculatorDe),
  ("pension-calculator-baev", versorgungsanstaltDe),
  ("cost-per-old-person", costPerOldPersonDe),
  ("cost-frontier", costFrontierDe),
  ("health-regression", healthRegressionDe),
  ("high-performers", highPerformersDe),
  ("spending-in-wages", spendingInWagesDe),
  ("life-cycle", lifeCycleDe),
  ("wage-bill-return", wageBillReturnDe),
  ("median", medianDe),
  ("real-prices", realPricesDe),
  ("trend-evaluation", trendEvaluationDe),
  ("index", indexNumbersDe),
  ("synthetic-control", syntheticControlDe),
  ("ai-labour-market", aiLabourMarketDe),
  ("ai-labour-calibration", aiLabourCalibrationDe),
  ("ai-value-chain", aiValueChainDe),
  ("crisis-rules", crisisRulesDe),
  ("crises-at-random", crisesAtRandomDe),
  ("economic-crisis", economicCrisisDe)]

/-- The table of model texts of a language. -/
def texts : Locale → Array (String × ModelText)
  | .en => #[]
  | .de => textsDe

/-- A model in a language: its words there, or the English marked as not yet translated. -/
def localize (l : Locale) (m : Model) : Model :=
  if l == .en then m else
  match (texts l).find? (·.1 == m.id) with
  | none => { m with fallback := some true }
  | some (_, t) =>
    let pick (xs ys : Array String) := if ys.isEmpty then xs else ys
    { m with name := t.name, summary := t.summary, description := pick m.description t.description,
             formulas := pick m.formulas t.formulas, assumptions := pick m.assumptions t.assumptions,
             parameters := if t.parameters.size == m.parameters.size then
                 let values := if t.parameterValues.size == m.parameters.size then t.parameterValues
                   else m.parameters.map (·.2)
                 t.parameters.zip values
               else m.parameters,
             references := pick m.references t.references }

end Polity.Models
