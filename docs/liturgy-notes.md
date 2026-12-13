# Liturgische Notizen – Bistum Chur / deutschsprachige Schweiz

> Recherche-Notizen zum Kirchenjahr im Kalender (13.12.2026). Umgesetzt in
> `src/dabsite-liturgy.sld` (Berechnung, Vorrang, Verlegungen, Psalterwoche) und
> `src/dabsite-liturgy-data.sld` (Heiligenkalender, aus `sanctorale-sources.tsv`
> erzeugt). Abweichungen der Umsetzung von der Tabelle: Namen mit ss statt ß; die
> Kirchweihe Obwalden (8.10.) und rein örtliche Hochfeste sind nicht enthalten;
> Erscheinung des Herrn am 6.1. oder am Sonntag zwischen 2. und 8.1. ist eine
> Einstellung im Kalender.

Gilt als Begleitdatei zu `sanctorale-sources.tsv` (Spalten: Schicht, Datum, Rang,
Name, Hinweis, Quelle). Die wichtigste Quelle ist das offizielle
**Direktorium für die Bistümer der deutschsprachigen Schweiz** (Liturgisches Institut,
liturgie.ch), Ausgaben 2026 und 2027 (Kirchenjahre 2025/26 und 2026/27). Diese Ausgaben
wurden vollständig ausgewertet. Was hier als "Direktorium" zitiert wird, steht dort
wörtlich oder ergibt sich aus den Tagesangaben.

## Quellen (Kürzel wie in der Spalte `source` der TSV)

| Kürzel | Quelle |
|---|---|
| DirCH-2026/27 | Direktorium 2026 und 2027 der deutschsprachigen Schweiz, Monats-PDFs unter https://www.liturgie.ch/praxis/direktorium/aktuelle-ausgabe (z. B. `.../pdf/2027_direktorium_09_27.pdf`, `.../pdf/2026_direktorium_10_26.pdf`), dazu "Allgemeine Hinweise" (`2027_direktorium_allgemeine_hinweise.pdf`) und "Zeittafel/Abkürzungen". Kennzeichnung dort: (RK) = Regionalkalender, (DK) = Diözesankalender der deutschsprachigen Schweiz, Bistumskürzel Bs/Ch/LGF/SG/Si. |
| WP-CRG | de.wikipedia "Calendarium Romanum Generale" (Generalkalender, Stand 2026) |
| WP-RK | de.wikipedia "Regionalkalender für das deutsche Sprachgebiet". Unvollständig: ca. 20 RK-Einträge des Direktoriums fehlen dort. |
| WP-Chur | de.wikipedia "Bistum Chur", Abschnitt Diözesankalender |
| VAT-2018 | Dekret über Maria, Mutter der Kirche (11.2.2018) und Notifikation vom 24.3.2018, vatican.va |
| VAT-2021 | Dekrete vom 25./26.1.2021 (publ. 2.2.2021): Gregor von Narek, Johannes von Ávila, Hildegard; Marta, Maria und Lazarus (press.vatican.va) |
| VAT-2025 | Dekret vom 11.2.2025: Teresa von Kalkutta, g am 5.9. (press.vatican.va, Vatican News) |
| VAT-2025N | Dekret vom 9.11.2025 (publ. 3.2.2026): John Henry Newman, "Priester und Kirchenlehrer", g am 9.10. (vatican.va, deutscher Text) |

## Hinweise zur TSV

- **Schreibweise:** Die Namen in der TSV folgen der Schreibweise des Messbuchs (mit ß). Das Schweizer
  Direktorium schreibt ss ("Gregor der Grosse", "Busse"). Für eine Schweizer Website genügt
  wahrscheinlich die Ersetzung ß → ss.
- **Schichten:** Die Schicht `de-region` gibt den Regionalkalender so wieder, wie das Schweizer
  Direktorium ihn führt. Die Schicht `ch` enthält die mit **(DK)** markierten Feiern ohne
  Bistumskürzel, die also für alle Bistümer der deutschsprachigen Schweiz gelten, sowie Bruder Klaus.
  Feiern, die nur einzelne Bistümer betreffen (z. B. Gallus, Mauritius, Felix und Regula), stehen
  nur dann in der Schicht `chur`, wenn das Direktorium sie für **Ch** ausweist.
- **Nicht aufgenommen:**
  - Hl. Johannes Nepomuk Neumann (5.1.): Laut WP-RK ist er "seit 2004 im Regionalkalender". Im
    Schweizer Direktorium steht er aber nicht, und in deutschen Diözesen (München, Passau, Augsburg)
    erscheint er nur als Diözesaneintrag. Er gehört also nicht zum RK der Schweiz.
  - Hl. Emerita (Chur): Sie kommt in keinem der beiden Direktorien vor, gehört also nicht zum
    aktuellen Churer Eigenkalender.
- **Bonifatius (5.6.):** Im Schweizer Direktorium ist er G (so auch im GK). WP sagt, er werde
  in Deutschland als F gefeiert. Das ist unsicher, für die Schweiz aber ohne Belang.
- **Mariä Heimsuchung:** In der deutschsprachigen Schweiz wird sie am 2.7. gefeiert (RK), in der
  französisch- und italienischsprachigen Schweiz am 31.5. (Direktorium 2027, 31.5.).
- **Hieronymus (30.9.):** In der deutschsprachigen Schweiz ist er g, weil am selben Tag Urs und Viktor
  stehen. Im Bistum Basel wird er als G auf den 1.10. verlegt.
- **Kirchweihe Obwalden:** Die Feier am 8.10. ist ein Hochfest nur für den Kanton Obwalden. Andere
  Kantone feiern ihre "Kirchen, die ihren Weihetag nicht kennen" an anderen Tagen (Basel-Kantone u. a.),
  im Bistum Chur aber nur Obwalden.
- **Weitere lokale Hochfeste im Bistum Chur:** Felix und Regula (Stadt Zürich) und die Kirchweihe der
  Kathedrale (in der Kathedrale) sind nur örtlich Hochfeste. Hinzu kommen die Titel- und Weihefeste
  jeder Kirche (Rang H, GOK Nr. 4). Diese sind nicht erfasst.
- **Marien-Samstag:** An freien Samstagen im Jahreskreis führt das Direktorium einen "g Marien-Samstag",
  also das Gedächtnis Mariens am Samstag. Er ist nicht in der TSV, weil er nicht an ein Datum gebunden ist.

## Offizielle Namen der Sonntage und beweglichen Feste

Die Namen sind dem Direktorium 2026/2027 entnommen (Messbuch-Schreibweise in Klammern, wo sie abweicht).

**Advent und Weihnachtszeit**
- 1. Adventssonntag … 4. Adventssonntag; der 3. heisst "Gaudete". Das Direktorium schreibt teils
  "Adventsonntag".
- Wochentage: "Montag der 1. Adventswoche" usw. Vom 17. bis 24.12. werden die Tage nach dem Datum
  benannt ("17. Dezember"), weil sie eigene Texte haben.
- 25.12. Hochfest der Geburt des Herrn – Weihnachten. Am 26.12. Hl. Stephanus (F), in der Schweiz
  "Zweiter Weihnachtstag" und gebotener Feiertag.
- **Fest der Heiligen Familie (F):** am Sonntag in der Weihnachtsoktav. Fällt kein Sonntag in die
  Oktav (wenn Weihnachten ein Sonntag ist), am 30.12. Die Oktavtage heissen "5./6./7. Tag der
  Weihnachtsoktav" usw.
- 1.1. Hochfest der Gottesmutter Maria – Neujahr, Oktavtag von Weihnachten (Weltfriedenstag).
- **2. Sonntag nach Weihnachten:** ein Sonntag zwischen dem 2. und 5.1.
- **Erscheinung des Herrn (H), 6.1.:** Im Direktorium (3.1.2027 und 6.1.2027) heisst es: "wenn 6.1.
  kein staatlicher Feiertag: H Erscheinung des Herrn" am Sonntag zwischen dem 2. und 8.1. Am 6.1. selbst
  wird dann "Off 6. Jan." gebetet, also die Messe vom 6. Januar ohne Hochfest. Die Zeittafel nennt
  ausdrücklich "Erscheinung des Herrn (wo nicht am 6.1.): 3. Januar 2027" und "2. Januar 2028".
  **Ihre Annahme trifft daher in der Schweiz nicht allgemein zu.** Wo der 6.1. ein kantonaler
  Feiertag ist, bleibt das Fest am 6.1. Sonst wird es auf den Sonntag verlegt. Welche Kantone des
  Bistums Chur den 6.1. als Feiertag haben, habe ich nicht geprüft (unsicher; nach meiner Kenntnis
  z. B. Schwyz, Uri, Graubünden nur teilweise). Für eine Website gibt es zwei Möglichkeiten:
  6.1. als Hochfest anzeigen, mit dem Hinweis "vielerorts am Sonntag gefeiert", oder beides anzeigen.
- **Taufe des Herrn (F):** Sonntag nach dem 6.1. (2027: 10.1., 2028: 9.1., so in der Zeittafel). Sie
  schliesst die Weihnachtszeit ab. Am Montag danach beginnt die "1. Woche im Jahreskreis". Einen
  "1. Sonntag im Jahreskreis" gibt es nicht.
  *Unsicher:* Was gilt, wenn der Ersatzsonntag für Erscheinung auf den 7. oder 8.1. fällt? Nach der
  Grundordnung (GOK 38) wird dann die Taufe des Herrn am Montag gefeiert, sofern Erscheinung auf
  diesen Sonntag verlegt ist. Wie das Schweizer Direktorium den Fall behandelt, in dem Erscheinung nur
  "wo nicht staatlicher Feiertag" verlegt wird, war in den ausgewerteten Jahrgängen nicht zu sehen.
  Der Fall tritt z. B. 2029 (7.1.) und 2034 (8.1.) ein.
- Wochentage nach Neujahr: "der Weihnachtszeit" (z. B. "4. Januar").

**Jahreskreis:** "2. Sonntag im Jahreskreis" … "33. Sonntag im Jahreskreis". Wochentage heissen
"Montag der 1. Woche im Jahreskreis". Der 3. Sonntag im Jahreskreis ist zusätzlich "Sonntag des
Wortes Gottes". Der 34. bzw. letzte Sonntag ist der **Christkönigssonntag**, im Direktorium:
"CHRISTKÖNIGSSONNTAG – Letzter Sonntag im Jahreskreis", Hochfest unseres Herrn Jesus Christus, des
Königs. Der Eidgenössische Dank-, Buss- und Bettag fällt auf den 3. Sonntag im September und ist ein
normaler Sonntag im Jahreskreis mit möglichen eigenen Messtexten.

**Österliche Busszeit:** Aschermittwoch (Fast- und Abstinenztag). Danach "Donnerstag/Freitag/Samstag
nach Aschermittwoch", dann 1. Fastensonntag … 5. Fastensonntag; der 4. heisst "Laetare". Wochentage
heissen "Montag der 1. Fastenwoche".

**Heilige Woche:** Palmsonntag (Messbuch: "Palmsonntag vom Leiden des Herrn"), dann "Montag/Dienstag/
Mittwoch der Karwoche", Gründonnerstag (Messe vom Letzten Abendmahl), Karfreitag (Fast- und
Abstinenztag), Karsamstag (keine Eucharistiefeier), Feier der Osternacht.

**Osterzeit:** Hochfest der Auferstehung des Herrn – Ostersonntag. Ostermontag, dann "Dienstag …
Samstag der Osteroktav". Der **2. Sonntag der Osterzeit** heisst auch "Weisser Sonntag" und "Sonntag
der göttlichen Barmherzigkeit". Es folgen der 3. bis 7. Sonntag der Osterzeit. Wochentage heissen
"Montag der 2. Osterwoche".
- **Christi Himmelfahrt (H):** am Donnerstag, 40. Tag nach Ostern (Ostern + 39), in der Schweiz
  "Auffahrt". Sie ist in allen Kantonen staatlicher Feiertag und wird in der Schweiz **nicht** auf
  den Sonntag verlegt (Direktorium 2027: 6.5.).
- **Pfingsten (H)**, Ostern + 49. **Pfingstmontag** (Ostern + 50) ist im Direktorium "PFINGSTMONTAG",
  zugleich "G Maria, Mutter der Kirche". Aus pastoralen Gründen ist die Messe vom Pfingstmontag
  möglich. Die Osterzeit endet mit dem Pfingstsonntag. Ab Pfingstmontag gilt die Woche im Jahreskreis,
  für 2027 die "7. Woche im Jahreskreis".

**Nach Pfingsten**
- Dreifaltigkeitssonntag (H), Sonntag nach Pfingsten.
- **Fronleichnam** – Hochfest des Leibes und Blutes Christi (H): Donnerstag nach dem
  Dreifaltigkeitssonntag (Ostern + 60). Das Direktorium (Allgemeine Hinweise 2.2) sagt dazu: "Wo
  Fronleichnam nicht staatlicher Feiertag ist, wird dieses Fest mit Prozession auf den Sonntag nach
  Dreifaltigkeit verschoben (gilt für die Bistümer Basel, St. Gallen, Lausanne/Genf/Freiburg) bzw.
  am Tag selbst ohne Verpflichtung zum Gottesdienstbesuch und zur Arbeitsruhe gefeiert (gilt für
  das Bistum Chur). Der Hauptgottesdienst mit Prozession kann jedoch auch im letztgenannten Fall am
  folgenden Sonntag begangen werden." **Für Chur bleibt Fronleichnam also am Donnerstag.**
- Heiligstes Herz Jesu (H): Freitag nach dem 2. Sonntag nach Pfingsten (Ostern + 68).
- Unbeflecktes Herz Mariä (G): der Samstag darauf (Ostern + 69).

**Gebotene Feiertage in der Schweiz:** Laut Direktorium (Beschluss der SBK vom 3.7.1985) sind
kirchliche Feiertage nur dort verpflichtend, wo sie kantonal staatlich geschützt sind. Das Direktorium
kennzeichnet sie mit "+".

## Psalterwoche (Vier-Wochen-Psalter des Stundenbuchs)

**Grundregel** (Allgemeine Einführung in das Stundengebet, AES/IGLH Nr. 133): Der Vier-Wochen-Psalter
läuft fortlaufend und beginnt jeweils am Sonntag mit einer neuen Woche. Er beginnt **immer neu mit
Woche I** an diesen Tagen:
1. am 1. Adventssonntag,
2. in der 1. Woche im Jahreskreis, also ab dem Montag nach Taufe des Herrn,
3. am 1. Fastensonntag,
4. am Ostersonntag.

Dabei werden Wochen ausgelassen, wenn nötig. Im Jahreskreis gilt deshalb immer:
**Psalterwoche = ((Nummer der Woche im Jahreskreis − 1) mod 4) + 1**. Das gilt auch nach Pfingsten.

Im Direktorium 2026/2027 sind die Angaben "Off vom So, n. Woche" so belegt:

| Zeit | Psalterwoche | Beleg im Direktorium |
|---|---|---|
| 1.–4. Adventswoche | I, II, III, IV; die Tage vom 17. bis 24.12. bleiben in der laufenden Woche (Antiphonen eigen) | 30.11.2025 und 29.11.2026: "1. Woche"; 21.12.2025: "Off vom Sonntag bzw. 21. Dez., 4. Woche" |
| 25.12. bis Samstag vor dem nächsten Sonntag | Weihnachten und die Feste der Oktav: Psalmen eigen. Die Woche IV läuft weiter | 26.12.2025 und 26.12.2026: "Off vom F, eig Ps und 4. Woche" |
| Weihnachtsoktav (29.–31.12.) | "Off von der Weihnachtsoktav" | 29.–31.12.2026 |
| Sonntag in der Oktav (Fest der Heiligen Familie) und seine Woche | **I** | 28.12.2025 und 27.12.2026: "Off vom F, 1. Woche" |
| 2. Sonntag nach Weihnachten und seine Woche | **II** | 4.1.2026 und 3.1.2027: "2. Woche" |
| Taufe des Herrn (wenn Sonntag) | die nächste Woche, z. B. III | 10.1.2027: "Terz–Sext–Non: Ps vom So der 3. Woche" |
| Montag nach Taufe des Herrn | **I** (Neubeginn, "1. Woche im Jahreskreis") | 12.1.2026 und 11.1.2027: "Off vom Tag, 1. Woche" |
| Aschermittwoch bis Samstag danach | **IV** | 18.2.2026 und 10.2.2027: "Off vom Tag, 4. Woche" |
| 1. bis 5. Fastensonntag | I, II, III, IV, I | 22.2.2026 "1. Woche" … 22.3.2026 "1. Woche" |
| Palmsonntag und Karwoche (Mo–Mi) | **II** | 29.3.2026 und 21.3.2027: "Off vom So, 2. Woche" |
| Gründonnerstag bis Ostersonntag (Triduum) | eigen | – |
| Osteroktav | eigen ("Off von der Osteroktav"). Grundsätzlich gilt Woche I, weil Ostern neu mit I beginnt. Laudes nehmen die Psalmen vom Sonntag der 1. Woche | – |
| 2. Sonntag der Osterzeit | **II** | 12.4.2026 und 4.4.2027: "Off von der Osteroktav, 2. Woche" |
| 3. bis 7. Sonntag der Osterzeit | III, IV, I, II, III | 2026 und 2027 belegt |
| Pfingstsonntag | **IV** (8. Sonntag ab Ostern) | 24.5.2026 und 16.5.2027: "Off vom H, 4. Woche" |
| Ab Pfingstmontag | nach der Formel oben, je nach Woche im Jahreskreis | 25.5.2026 (9. Woche): "Off vom Tag, 1. Woche"; Zeittafel 2027: "Woche nach Pfingsten: 7. Woche im Jahreskreis", also Woche III |
| 34. Woche im Jahreskreis (Christkönig) | II | Formel |

**Weihnachten an einem Sonntag** ist ein Sonderfall und war in den ausgewerteten Jahrgängen nicht zu
sehen. Er ist hier abgeleitet, also *unsicher*: Weihnachten ist dann selbst der Sonntag nach dem
4. Adventssonntag. Die mit ihm beginnende Woche ist Psalterwoche I, und das Fest der Heiligen Familie
fällt auf Freitag, den 30.12. Der 1.1. ist der Sonntag der Woche II, der folgende Sonntag (Taufe des
Herrn oder Erscheinung) der Woche III. Ab Montag nach Taufe des Herrn gilt wieder Woche I.

**Hoch- und Festtage** haben in der Lesehore, den Laudes und der Vesper eigene Psalmen oder Psalmen
aus dem Commune. Laudes an Hochfesten und Festen nehmen die Psalmen vom Sonntag der 1. Woche (Direktorium,
Allg. Hinweise 5.1/5.2). Die Psalterwoche, die man anzeigt, bleibt dennoch die laufende Woche.

Quellen: AES/IGLH Nr. 133 (Institutio generalis de Liturgia Horarum); Direktorium 2026/2027
(Tagesangaben und Allgemeine Hinweise Nr. 5).

## Vorrangregeln (welche Feier ein Tag hat)

Grundlage ist die **Tabelle der liturgischen Tage** der Grundordnung des Kirchenjahres (GOK 59–60).
Sie ist im Direktorium unter "Allgemeine Hinweise 2.1" abgedruckt; die höhere Nummer verdrängt die
niedrigere:

1. Österliches Triduum.
2. Weihnachten, Erscheinung, Himmelfahrt, Pfingsten. Die Sonntage des Advents, der Fastenzeit und
   der Osterzeit. Aschermittwoch. Montag bis Donnerstag der Karwoche. Die Tage der Osteroktav.
3. Hochfeste des Herrn, Mariens und der Heiligen des Generalkalenders. Allerseelen.
4. Eigen-Hochfeste: Hauptpatron des Ortes oder der Stadt, Kirchweihe und Titel der eigenen Kirche,
   Ordenspatrone. In Chur gehören dazu Luzius (Bistum), Niklaus von Flüe (Landespatron, in der Schweiz
   als H), Felix und Regula (Stadt Zürich), die Kathedralweihe (nur in der Kathedrale) und die
   Kirchweihe in Obwalden.
5. Feste des Herrn.
6. Sonntage der Weihnachtszeit und Sonntage im Jahreskreis.
7. Feste Mariens und der Heiligen des Generalkalenders.
8. Eigenfeste: Bistumspatron, Weihetag der Kathedrale (Chur: 2.6.), Patron der Region oder Nation
   und andere Eigenfeste. Die Feste des Regionalkalenders (Matthias 24.2., Patrone Europas usw.)
   ordnen sich hier bzw. bei 7 ein.
9. Wochentage des Advents vom 17. bis 24.12., Tage der Weihnachtsoktav, Wochentage der Fastenzeit.
10. Gebotene Gedenktage des Generalkalenders.
11. Gebotene Eigengedenktage (RK, DK, Bistum).
12. Nichtgebotene Gedenktage.
13. Übrige Wochentage: Advent bis 16.12., Weihnachtszeit ab 2.1., Osterzeit nach der Oktav, Jahreskreis.

**Sonntage** (Direktorium, Allg. Hinweise 2.2): "Die Feier des Sonntags wird nur durch ein Hochfest
oder ein Fest des Herrn verdrängt, ausser es handelt sich um einen Sonntag der Adventzeit, Fastenzeit
oder Osterzeit."
- **Im Jahreskreis und in der Weihnachtszeit** verdrängen Hochfeste und Allerseelen den Sonntag, ebenso
  die Herrenfeste Darstellung (2.2.), Verklärung (6.8.), Kreuzerhöhung (14.9.) und die Weihe der
  Lateranbasilika (9.11.). Feste von Heiligen fallen aus, z. B. "Das F des hl. Jakobus entfällt in
  diesem Jahr" (25.7.2027), ebenso alle Gedenktage. Ein Eigen-Hochfest (Rang 4), etwa Niklaus von
  Flüe am 25.9. oder Luzius am 2.12., verdrängt einen Sonntag im Jahreskreis. Dass Bruder Klaus in
  der Praxis tatsächlich am Sonntag gefeiert wird, ist aus der Tabelle abgeleitet und nicht in einem
  Direktorium geprüft (*unsicher*).
- **Advents-, Fasten- und Ostersonntage** verdrängen alles ausser den Tagen von Rang 1. Ein Hochfest an
  einem solchen Sonntag wird verlegt, Feste und Gedenktage entfallen.

**Verlegung von Hochfesten** (Direktorium 2.2, GOK 60): "Wenn ein Hochfest auf einen Sonntag der
Advents-, Fasten- oder Osterzeit, auf Aschermittwoch oder einen Tag der Karwoche (ausgenommen
Palmsonntag) trifft, wird es auf den nächstfolgenden Tag verlegt, der keiner der unter Nr. 1–8 im
Rangverzeichnis aufgeführten Tage ist; andere Feiern entfallen für das betreffende Jahr."

Daraus ergibt sich im Einzelnen:
- **Unbefleckte Empfängnis (8.12.) an einem Adventssonntag:** Sie wird auf Montag, den 9.12.,
  verlegt (GOK). *Unsicher*, ob die Schweiz davon abweicht; der Fall trat 2024 ein und ist in den
  ausgewerteten Jahrgängen nicht belegt.
- **Hl. Josef (19.3.):**
  - an einem Fastensonntag: Er wird auf Montag, den 20.3., verlegt.
  - in der Karwoche (19.3. = Palmsonntag bis Karsamstag): Er wird **vorverlegt** auf den
    Samstag vor dem Palmsonntag. Grundlage ist eine Regelung der Gottesdienstkongregation von 2008
    (Notitiae; angewandt 2008: 15.3.). Belegt ist das durch Sekundärquellen (CNA 22.2.2008); der
    Primärtext in Notitiae wurde nicht geprüft.
- **Verkündigung des Herrn (25.3.):**
  - an einem Fastensonntag: Sie wird auf Montag, den 26.3., verlegt.
  - in der Karwoche oder Osteroktav: Sie wird auf den Montag nach dem 2. Sonntag der Osterzeit
    verlegt. Belegt ist das durch das Direktorium 2027: 25.3. = Gründonnerstag, Feier am **Montag,
    5.4.2027**, "VERKÜNDIGUNG DES HERRN, H".
- **Luzius (2.12., in Chur H):** Er kann auf den 1. Adventssonntag fallen und wird dann auf Montag,
  den 3.12., verlegt. Der G des Franz Xaver entfällt dann. Das ist aus der Regel abgeleitet.
- **Zwei Hochfeste am selben Tag:** Das rangniedrigere wird auf den nächsten freien Tag verlegt.
  Beispiel: Herz Jesu und Johannes der Täufer 2022; Rom verlegte damals Johannes ausnahmsweise auf
  den 23.6.
- **Heilige Familie:** Ist Weihnachten ein Sonntag, wird sie am 30.12. gefeiert. Der Sonntag 1.1. ist
  dann das Hochfest der Gottesmutter.

**Gedenktage in geprägten Zeiten** (Direktorium, Allg. Hinweise 3.1 und 5.4; GOK):
- **17.–24.12., Weihnachtsoktav und Wochentage der Fastenzeit:** Hier gibt es keine gebotenen
  Gedenktage. Ein G, der in diese Zeit fällt, wird in diesem Jahr wie ein g behandelt. In der Messe
  kann man das Tagesgebet vom Heiligen nehmen, im Stundengebet ist eine Kommemoration möglich.
  Beispiele: Polykarp am 23.2.2027 (Fastenzeit) erscheint als G, wird aber nur kommemoriert. Thomas
  Becket am 29.12. erscheint als g mit "Kommemoration des g". Für eine Anzeige reicht: Der Wochentag
  ist die Feier, der Heilige wird als "Gedächtnis möglich" genannt.
- **Aschermittwoch, Karwoche und Osteroktav:** Gedenktage entfallen ganz (Direktorium: "Der g des hl.
  Turibio … entfällt", 23.3.2027).
- **Sonntage:** Gedenktage entfallen immer.
- **Mehrere g an einem Tag:** Man wählt einen davon oder feiert den Wochentag.
- **G und g am selben Tag:** Der G hat Vorrang.
- **Maria, Mutter der Kirche (Pfingstmontag):** Sie hat Vorrang vor jedem anderen Gedenktag
  (Notifikation 24.3.2018). Im Direktorium 2026 heisst es dazu: "Der g des hl. Beda …, der g des hl.
  Gregor VII. und der g der hl. Maria Magdalena von Pazzi entfallen".
- **Unbeflecktes Herz Mariä:** Laut Direktorium 2026/2027 verdrängt es einen gleichzeitigen G:
  2026 entfiel der G des Antonius von Padua, 2027 der G des Bonifatius. Ob dies der allgemeinen Regel
  entspricht oder eine Schweizer Handhabung ist, habe ich nicht geprüft. Es gibt eine ältere Regel,
  nach der beide Gedenktage nichtgeboten werden; *unsicher*.
- **Hochfest oder Fest am Samstag:** Der Samstagabend gehört bereits zum Sonntag (1. Vesper). Für die
  Anzeige des Tages ist das ohne Belang.

**Votiv- und Totenmessen** (zur Einordnung, nicht zur Anzeige): Sie sind an H, an Advents-,
Fasten- und Ostersonntagen, in der Karwoche, in der Osteroktav, am Aschermittwoch und an Allerseelen
verboten (Direktorium 3.2).
