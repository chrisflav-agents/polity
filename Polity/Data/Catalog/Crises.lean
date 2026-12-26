import Polity.Data.Crisis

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

def crisisCriterion? (d : CrisisDomain) : Option CrisisCriterion :=
  crisisCriteria.find? (·.domain == d)

end Polity.Catalog
