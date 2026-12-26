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
    Solidaritätszuschlags und der Kirchensteuer, die die Rente der Steuer des Haushalts \
    hinzufügt: mit dem nach dem Jahr des Rentenbeginns festgelegten Besteuerungsanteil, dem in \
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

/-- The models in German. -/
def textsDe : Array (String × ModelText) := #[
  ("pension-calculator", pensionCalculatorDe),
  ("pension-calculator-baev", versorgungsanstaltDe)]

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
                 (t.parameters.zip m.parameters).map fun (n, (_, v)) => (n, v)
               else m.parameters,
             references := pick m.references t.references }

end Polity.Models
