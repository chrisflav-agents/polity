import Polity.Data.Crisis
import Polity.I18n

/-!
# What counts as a crisis

One rule per domain, with a threshold and a source, so that the crises of the 1960s and of the
2020s are counted the same way and the count does not depend on what is remembered. The rules
count events, not how threatening they felt: the fear of a nuclear war around the NATO
double-track decision of 1979–1983 was widespread, but no event of those years meets the rule
for war.
-/

namespace Polity.Catalog

open Polity

private def who : Link :=
  { label := "WHO, Pandemic influenza",
    url := "https://www.who.int/europe/news-room/fact-sheets/item/influenza-pandemic" }

private def ines : Link :=
  { label := "IAEA, International Nuclear and Radiological Event Scale",
    url := "https://www.iaea.org/resources/databases/\
      international-nuclear-and-radiological-event-scale" }

private def bamf : Link :=
  { label := "BAMF, Aktuelle Zahlen",
    url := "https://www.bamf.de/DE/Themen/Statistik/Asylzahlen/asylzahlen-node.html" }

/-- The first year crises are counted from. -/
def crisisFrom : Nat := 1950

/-- The inflation, in percent, from which a year counts as an economic crisis. -/
def inflationThreshold : Float := 5

def crisisCriteria : Array CrisisCriterion := #[
  { domain := .war, name := "War and military threat",
    rule := "A war as UCDP/PRIO counts it, an armed conflict with at least 1,000 battle deaths \
      in a year, that was fought in a country of UCDP's region of Europe (which includes Russia \
      and the Caucasus), or in which German troops fought; a direct confrontation of the armed \
      forces of NATO and the Warsaw Pact; or a crisis in which the United States raised the \
      readiness of its forces to DEFCON 3 or higher. A war counts from the first to the last \
      year it meets the rule.",
    excludes := "Wars outside Europe without German troops fighting (Korea, Vietnam, Iraq), and \
      fear without such an event, such as the nuclear arms race of the early 1980s. Of the \
      wars UCDP places in Europe or lists with Germany as a party, five are left out: Suez \
      (1956) and Bizerte (1961), fought in Egypt and Tunisia; France against the OAS (1961–62), \
      fought mainly in Algeria; the war of the United States against al-Qaida (2001), already \
      counted as the attacks of 11 September and, where German troops fought, as the war in \
      Afghanistan; and the war in Mali (2022), where German troops trained the army and served \
      the UN mission but did not fight. The confrontation of NATO and the Warsaw Pact is met \
      by one event only, the standoff of American and Soviet tanks at Checkpoint Charlie in \
      1961: the clause is there for it, because the Berlin crisis brought the armies of both \
      blocs face to face without a war.",
    sources := #[{ label := "UCDP/PRIO Armed Conflict Dataset 25.1",
                   url := "https://ucdp.uu.se/downloads/" }] },
  { domain := .economy, name := "Economic crisis",
    rule := s!"A year in which real GDP fell, or in which consumer prices rose by \
      {inflationThreshold.toUInt64}% or more. Consecutive such years are one crisis. Found in \
      the series, not catalogued.",
    excludes := "Crises that left output and prices in Germany unharmed, such as the euro crisis \
      of 2010–2012; unemployment, which lags behind and stayed high for decades.",
    sources := #[{ label := "World Bank, GDP growth (NY.GDP.MKTP.KD.ZG)",
                   url := "https://data.worldbank.org/indicator/NY.GDP.MKTP.KD.ZG" },
                 { label := "World Bank, inflation (FP.CPI.TOTL.ZG)",
                   url := "https://data.worldbank.org/indicator/FP.CPI.TOTL.ZG" }] },
  { domain := .pandemic, name := "Pandemic",
    rule := "A pandemic of a new virus as the WHO classes it: the influenza pandemics of 1957, \
      1968 and 2009, and COVID-19.",
    excludes := "Epidemics confined to a country or a group, such as polio in 1961 or HIV/AIDS, \
      which was a lasting fear but never a pandemic in the WHO's sense of a new virus.",
    sources := #[who] },
  { domain := .disaster, name := "Disaster",
    rule := "A natural or technological disaster in Germany that killed at least 100 people, or \
      a nuclear accident anywhere rated at level 7 on the International Nuclear Event Scale.",
    excludes := "Heat waves: their deaths are estimated from excess mortality only since the \
      2000s, so counting them would favour recent decades. Slow damage such as forest dieback.",
    sources := #[{ label := "EM-DAT, the international disaster database",
                   url := "https://www.emdat.be/" },
                 ines] },
  { domain := .terror, name := "Terrorism",
    rule := "An attack in Germany that killed at least 10 people, or a group's series of attacks \
      that did, dated where it came to a head (the RAF in the German Autumn of 1977, the NSU \
      when it was uncovered in 2011).",
    excludes := "Attacks with fewer deaths, however much they shook the country (Rostock-\
      Lichtenhagen and Solingen in 1992 and 1993, Munich in 2016, Magdeburg in 2024).",
    sources := #[{ label := "Global Terrorism Database",
                   url := "https://www.start.umd.edu/gtd/" }] },
  { domain := .refugees, name := "Refugee movement",
    rule := "At least 300,000 first applications for asylum in a year, or as many people \
      admitted under temporary protection without applying. Before 1995, when the BAMF did not \
      yet report first applications apart from follow-up ones, all applications.",
    excludes := "Germans from the East: the expellees after the war and the refugees from the \
      GDR, who did not apply for asylum and are not in its statistics. This also leaves out \
      1989 and 1990: 343,854 people came from the GDR in 1989 by the West German count, and \
      238,384 in the first half of 1990 by the East German count (which gives 203,116 for 1989), \
      and 377,055 and 397,073 ethnic Germans (Aussiedler) from Eastern Europe.",
    sources := #[bamf,
      { label := "GHDI, East-West German immigration statistics 1961–1990 (after Judt, DDR-Geschichte \
          in Dokumenten, pp. 545–46)",
        url := "https://germanhistorydocs.org/en/two-germanies-1961-1989/\
          east-west-german-immigration-statistics-1961-1990.pdf" },
      { label := "Niedersächsisches Innenministerium, Aussiedlerstatistik von 1950 bis 2005",
        url := "https://www.mi.niedersachsen.de/download/83330/\
          Aussiedlerstatistik_von_1950_-_2005.pdf" }] }
]

/-- The rules of `crisisCriteria` in German, domain by domain, with the same thresholds and
sources. -/
def crisisCriteriaDe : Array CrisisCriterion := #[
  { domain := .war, name := "Krieg und militärische Bedrohung",
    rule := "Ein Krieg, wie UCDP/PRIO ihn zählt, ein bewaffneter Konflikt mit mindestens 1.000 \
      Kampftoten in einem Jahr, der in einem Land der UCDP-Region Europa (zu der Russland und der \
      Kaukasus gehören) geführt wurde oder in dem deutsche Truppen kämpften; eine direkte \
      Konfrontation der Streitkräfte von NATO und Warschauer Pakt; oder eine Krise, in der die \
      Vereinigten Staaten die Bereitschaft ihrer Streitkräfte auf DEFCON 3 oder höher anhoben. \
      Ein Krieg zählt vom ersten bis zum letzten Jahr, das die Regel erfüllt.",
    excludes := "Kriege außerhalb Europas ohne kämpfende deutsche Truppen (Korea, Vietnam, Irak) \
      und Angst ohne ein solches Ereignis, etwa das nukleare Wettrüsten der frühen 1980er Jahre. \
      Von den Kriegen, die UCDP in Europa verortet oder mit Deutschland als Partei verzeichnet, bleiben \
      fünf außen vor: Suez (1956) und Bizerta (1961), in Ägypten und Tunesien geführt; Frankreich \
      gegen die OAS (1961–62), vor allem in Algerien geführt; der Krieg der Vereinigten Staaten \
      gegen al-Qaida (2001), schon als die Anschläge vom 11. September gezählt und, wo deutsche \
      Truppen kämpften, als der Krieg in Afghanistan; und der Krieg in Mali (2022), wo deutsche \
      Truppen die Armee ausbildeten und in der UN-Mission dienten, aber nicht kämpften. Die \
      Konfrontation von NATO und Warschauer Pakt erfüllt nur ein Ereignis, die Konfrontation \
      amerikanischer und sowjetischer Panzer am Checkpoint Charlie 1961: Die Klausel wurde für \
      sie geschrieben, weil die Berlin-Krise die Armeen beider Blöcke ohne Krieg Auge in Auge brachte.",
    sources := #[{ label := "UCDP/PRIO Armed Conflict Dataset 25.1",
                   url := "https://ucdp.uu.se/downloads/" }] },
  { domain := .economy, name := "Wirtschaftskrise",
    rule := s!"Ein Jahr, in dem das reale BIP sank oder die Verbraucherpreise um \
      {inflationThreshold.toUInt64} % oder mehr stiegen. Aufeinanderfolgende solche Jahre bilden \
      eine einzige Krise. In den Reihen gefunden, nicht im Katalog aufgeführt.",
    excludes := "Krisen, die Produktion und Preise in Deutschland unberührt ließen, etwa die \
      Eurokrise von 2010–2012; die Arbeitslosigkeit, die nachläuft und jahrzehntelang hoch blieb.",
    sources := #[{ label := "Weltbank, BIP-Wachstum (NY.GDP.MKTP.KD.ZG)",
                   url := "https://data.worldbank.org/indicator/NY.GDP.MKTP.KD.ZG" },
                 { label := "Weltbank, Inflation (FP.CPI.TOTL.ZG)",
                   url := "https://data.worldbank.org/indicator/FP.CPI.TOTL.ZG" }] },
  { domain := .pandemic, name := "Pandemie",
    rule := "Eine Pandemie eines neuen Virus, wie die WHO sie einstuft: die \
      Influenzapandemien von 1957, 1968 und 2009 und COVID-19.",
    excludes := "Epidemien, die auf ein Land oder eine Gruppe beschränkt blieben, etwa die \
      Kinderlähmung 1961 oder HIV/Aids, das eine anhaltende Angst war, aber nie eine Pandemie im \
      Sinne der WHO, also durch ein neues Virus.",
    sources := #[{ who with label := "WHO, Influenzapandemie" }] },
  { domain := .disaster, name := "Katastrophe",
    rule := "Eine Natur- oder technische Katastrophe in Deutschland, die mindestens 100 Menschen \
      tötete, oder ein Atomunfall irgendwo auf der Welt der Stufe 7 der Internationalen \
      Bewertungsskala für nukleare Ereignisse.",
    excludes := "Hitzewellen: Ihre Todesfälle werden erst seit den 2000er Jahren aus der \
      Übersterblichkeit geschätzt, ihre Zählung würde also die jüngeren Jahrzehnte begünstigen. \
      Schleichende Schäden wie das Waldsterben.",
    sources := #[{ label := "EM-DAT, die internationale Katastrophendatenbank",
                   url := "https://www.emdat.be/" },
                 { ines with label := "IAEA, Internationale Bewertungsskala für nukleare und \
                   radiologische Ereignisse (INES)" }] },
  { domain := .terror, name := "Terrorismus",
    rule := "Ein Anschlag in Deutschland, der mindestens 10 Menschen tötete, oder die Anschlagsserie \
      einer Gruppe, die so viele tötete, datiert auf ihren Höhepunkt (die RAF im Deutschen \
      Herbst 1977, der NSU bei seiner Aufdeckung 2011).",
    excludes := "Anschläge mit weniger Toten, so sehr sie das Land erschütterten \
      (Rostock-Lichtenhagen und Solingen 1992 und 1993, München 2016, Magdeburg 2024).",
    sources := #[{ label := "Global Terrorism Database",
                   url := "https://www.start.umd.edu/gtd/" }] },
  { domain := .refugees, name := "Fluchtbewegung",
    rule := "Mindestens 300.000 Asylerstanträge in einem Jahr oder ebenso viele Menschen, die \
      ohne Antrag vorübergehenden Schutz erhielten. Vor 1995, als das BAMF Erstanträge noch \
      nicht getrennt von Folgeanträgen auswies, alle Anträge.",
    excludes := "Deutsche aus dem Osten: die Vertriebenen nach dem Krieg und die Flüchtlinge aus \
      der DDR, die kein Asyl beantragten und nicht in dessen Statistik stehen. Damit bleiben auch \
      1989 und 1990 außen vor: 343.854 Menschen kamen 1989 nach westdeutscher Zählung aus der DDR \
      und 238.384 im ersten Halbjahr 1990 nach ostdeutscher Zählung (die für 1989 203.116 \
      angibt), dazu 377.055 und 397.073 Aussiedler aus Osteuropa.",
    sources := #[bamf,
      { label := "GHDI, Statistik der Übersiedler zwischen Ost- und Westdeutschland 1961–1990 \
          (nach Judt, DDR-Geschichte in Dokumenten, S. 545–46)",
        url := "https://germanhistorydocs.org/en/two-germanies-1961-1989/\
          east-west-german-immigration-statistics-1961-1990.pdf" },
      { label := "Niedersächsisches Innenministerium, Aussiedlerstatistik von 1950 bis 2005",
        url := "https://www.mi.niedersachsen.de/download/83330/\
          Aussiedlerstatistik_von_1950_-_2005.pdf" }] }
]

/-- The rules of crises in a language. -/
def crisisCriteriaIn : Locale → Array CrisisCriterion
  | .en => crisisCriteria
  | .de => crisisCriteriaDe

def crisisCriterion? (d : CrisisDomain) : Option CrisisCriterion :=
  crisisCriteria.find? (·.domain == d)

end Polity.Catalog
