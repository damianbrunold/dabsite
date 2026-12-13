(define-library (dabsite liturgy-data)
  (export lord-feasts
          sanctorale-data)
  (begin

    ;; The saints' calendar (sanctorale) for (dabsite liturgy), in four
    ;; layers that build on each other:
    ;;   general    Generalkalender der römischen Kirche (incl. the
    ;;              additions up to Newman, 9.10., decree of 9.11.2025)
    ;;   de-region  Regionalkalender für das deutsche Sprachgebiet, as
    ;;              the Swiss Direktorium keeps it (RK)
    ;;   ch         Eigenfeiern der deutschsprachigen Schweiz (DK)
    ;;   chur       Eigenkalender des Bistums Chur
    ;; Main source: Direktorium für die Bistümer der deutschsprachigen
    ;; Schweiz 2026 and 2027 (liturgie.ch, Liturgisches Institut), with
    ;; de.wikipedia (Calendarium Romanum Generale, Regionalkalender) and
    ;; the Vatican decrees for the newer entries. Compiled 13.12.2026;
    ;; the notes say where sources differ.
    ;;
    ;; Entries: (id layer month day rank name). rank: H Hochfest, F Fest,
    ;; G gebotener Gedenktag, g nichtgebotener Gedenktag. An entry with
    ;; the id of one in a lower layer replaces it (other day, rank or
    ;; name). month 0: day is the offset from Easter. Christmas, Neujahr
    ;; and Epiphany are computed by (dabsite liturgy) itself.
    ;;
    ;; Left out: the church-dedication Hochfest of canton Obwalden
    ;; (8.10.), local Hochfeste (Felix und Regula in the city of Zürich,
    ;; the cathedral dedication in the cathedral), Marien-Samstag.

    ;; feasts of the Lord: they replace a Sunday in Ordinary Time
    (define lord-feasts '(darstellung verklaerung kreuzerhoehung lateran))

    (define sanctorale-data
      '(
        ;; ---- general ----
        (basilius-der-groe-und general 1 2 G
         "Hl. Basilius der Grosse und hl. Gregor von Nazianz, Bischöfe, Kirchenlehrer")
        ;; seit 2002 im GK
        (heiligster-name-jesu general 1 3 g "Heiligster Name Jesu")
        (raimund-von-penafort general 1 7 g
         "Hl. Raimund von Peñafort, Ordensgründer")
        (hilarius general 1 13 g
         "Hl. Hilarius, Bischof von Poitiers, Kirchenlehrer")
        (antonius general 1 17 G "Hl. Antonius, Mönchsvater in Ägypten")
        (fabian general 1 20 g "Hl. Fabian, Papst, Märtyrer")
        (sebastian general 1 20 g "Hl. Sebastian, Märtyrer")
        (agnes general 1 21 G "Hl. Agnes, Jungfrau, Märtyrin in Rom")
        (vinzenz general 1 22 g "Hl. Vinzenz, Diakon, Märtyrer in Spanien")
        (franz-von-sales general 1 24 G
         "Hl. Franz von Sales, Bischof von Genf, Ordensgründer, Kirchenlehrer")
        (bekehrung-des-hl-apostels general 1 25 F
         "Bekehrung des hl. Apostels Paulus")
        (timotheus-und-hl-titus general 1 26 G
         "Hl. Timotheus und hl. Titus, Bischöfe, Apostelschüler")
        (angela-merici general 1 27 g
         "Hl. Angela Merici, Jungfrau, Ordensgründerin")
        (thomas-von-aquin general 1 28 G
         "Hl. Thomas von Aquin, Ordenspriester, Kirchenlehrer")
        (johannes-bosco general 1 31 G
         "Hl. Johannes Bosco, Priester, Ordensgründer")
        ;; Fest des Herrn: verdrängt einen Sonntag im Jahreskreis
        (darstellung general 2 2 F "Darstellung des Herrn (Lichtmess)")
        (ansgar general 2 3 g
         "Hl. Ansgar, Bischof von Hamburg-Bremen, Glaubensbote in Skandinavien")
        (blasius general 2 3 g
         "Hl. Blasius, Bischof von Sebaste in Armenien, Märtyrer")
        (agatha general 2 5 G "Hl. Agatha, Jungfrau, Märtyrin in Catania")
        (paul-miki-und-gefahrten general 2 6 G
         "Hl. Paul Miki und Gefährten, Märtyrer in Nagasaki")
        (hieronymus-amiliani general 2 8 g
         "Hl. Hieronymus Ämiliani, Ordensgründer")
        ;; seit 2002 im GK
        (josefine-bakhita general 2 8 g "Hl. Josefine Bakhita, Jungfrau")
        (scholastika general 2 10 G "Hl. Scholastika, Jungfrau")
        (unsere-liebe-frau-in general 2 11 g "Unsere Liebe Frau in Lourdes")
        (cyrill general 2 14 G
         "Hl. Cyrill, Mönch, und hl. Methodius, Bischof, Glaubensboten bei den Slawen")
        (die-sieben-heiligen-grunder general 2 17 g
         "Die sieben heiligen Gründer des Servitenordens")
        (petrus-damiani general 2 21 g
         "Hl. Petrus Damiani, Bischof, Kirchenlehrer")
        (kathedra-petri general 2 22 F "Kathedra Petri")
        (polykarp general 2 23 G "Hl. Polykarp, Bischof von Smyrna, Märtyrer")
        ;; seit 2021 im GK (Dekret 25.1.2021)
        (gregor-von-narek general 2 27 g
         "Hl. Gregor von Narek, Abt, Kirchenlehrer")
        (kasimir general 3 4 g "Hl. Kasimir, Königssohn")
        (perpetua-und-hl-felicitas general 3 7 G
         "Hl. Perpetua und hl. Felicitas, Märtyrinnen in Karthago")
        (johannes-von-gott general 3 8 g
         "Hl. Johannes von Gott, Ordensgründer")
        (franziska-von-rom general 3 9 g
         "Hl. Franziska von Rom, Witwe, Ordensgründerin")
        (patrick general 3 17 g
         "Hl. Patrick, Bischof, Glaubensbote in Irland")
        (cyrill-von-jerusalem general 3 18 g
         "Hl. Cyrill von Jerusalem, Bischof, Kirchenlehrer")
        ;; Verlegungsregeln s. liturgy-notes.md
        (josef general 3 19 H "Hl. Josef, Bräutigam der Gottesmutter Maria")
        (turibio-von-mongrovejo general 3 23 g
         "Hl. Turibio von Mongrovejo, Bischof von Lima")
        ;; Verlegungsregeln s. liturgy-notes.md
        (verkuendigung general 3 25 H "Verkündigung des Herrn")
        (franz-von-paola general 4 2 g
         "Hl. Franz von Paola, Einsiedler, Ordensgründer")
        (isidor general 4 4 g
         "Hl. Isidor, Bischof von Sevilla, Kirchenlehrer")
        (vinzenz-ferrer general 4 5 g
         "Hl. Vinzenz Ferrer, Ordenspriester, Bussprediger")
        (johannes-baptist-de-la general 4 7 G
         "Hl. Johannes Baptist de la Salle, Priester, Ordensgründer")
        (stanislaus general 4 11 G
         "Hl. Stanislaus, Bischof von Krakau, Märtyrer")
        (martin-i general 4 13 g "Hl. Martin I., Papst, Märtyrer")
        (anselm general 4 21 g
         "Hl. Anselm, Bischof von Canterbury, Kirchenlehrer")
        (georg general 4 23 g "Hl. Georg, Märtyrer")
        (adalbert general 4 23 g
         "Hl. Adalbert, Bischof von Prag, Glaubensbote bei den Preussen, Märtyrer")
        (fidelis-von-sigmaringen general 4 24 g
         "Hl. Fidelis von Sigmaringen, Ordenspriester, Märtyrer")
        (markus general 4 25 F "Hl. Markus, Evangelist")
        (peter-chanel general 4 28 g
         "Hl. Peter Chanel, Priester, erster Märtyrer in Ozeanien")
        (ludwig-maria-grignion-de general 4 28 g
         "Hl. Ludwig Maria Grignion de Montfort, Priester")
        (katharina-von-siena general 4 29 G
         "Hl. Katharina von Siena, Ordensfrau, Kirchenlehrerin")
        (pius-v general 4 30 g "Hl. Pius V., Papst")
        (josef-2 general 5 1 g "Hl. Josef, der Arbeiter")
        (athanasius general 5 2 G
         "Hl. Athanasius, Bischof von Alexandrien, Kirchenlehrer")
        (philippus-und-hl-jakobus general 5 3 F
         "Hl. Philippus und hl. Jakobus, Apostel")
        ;; seit 2021 im GK (Dekret 25.1.2021)
        (johannes-von-avila general 5 10 g
         "Hl. Johannes von Ávila, Priester, Kirchenlehrer")
        (nereus-und-hl-achilleus general 5 12 g
         "Hl. Nereus und hl. Achilleus, Märtyrer")
        (pankratius general 5 12 g "Hl. Pankratius, Märtyrer")
        ;; seit 2002 im GK
        (unsere-liebe-frau-von general 5 13 g "Unsere Liebe Frau von Fatima")
        ;; im deutschen Sprachgebiet am 24.2. (s. de-region)
        (matthias general 5 14 F "Hl. Matthias, Apostel")
        (johannes-i general 5 18 g "Hl. Johannes I., Papst, Märtyrer")
        (bernhardin-von-siena general 5 20 g
         "Hl. Bernhardin von Siena, Ordenspriester, Volksprediger")
        ;; seit 2002 im GK
        (christophorus-magallanes general 5 21 g
         "Hl. Christophorus Magallanes, Priester, und Gefährten, Märtyrer in Mexiko")
        ;; seit 2002 im GK
        (rita-von-cascia general 5 22 g "Hl. Rita von Cascia, Ordensfrau")
        (beda-der-ehrwurdige general 5 25 g
         "Hl. Beda der Ehrwürdige, Ordenspriester, Kirchenlehrer")
        (gregor-vii general 5 25 g "Hl. Gregor VII., Papst")
        (maria-magdalena-von-pazzi general 5 25 g
         "Hl. Maria Magdalena von Pazzi, Ordensfrau")
        (philipp-neri general 5 26 G
         "Hl. Philipp Neri, Priester, Gründer des Oratoriums")
        (augustinus general 5 27 g
         "Hl. Augustinus, Bischof von Canterbury, Glaubensbote in England")
        ;; seit 2019 im GK (Dekret 25.1.2019)
        (paul-vi general 5 29 g "Hl. Paul VI., Papst")
        ;; im deutschen Sprachgebiet am 2.7. (s. de-region); in der
        ;; franz./ital. Schweiz am 31.5.
        (maria-heimsuchung general 5 31 F "Mariä Heimsuchung")
        (justin general 6 1 G "Hl. Justin, Philosoph, Märtyrer")
        (marcellinus-und-hl-petrus general 6 2 g
         "Hl. Marcellinus und hl. Petrus, Märtyrer in Rom")
        (karl-lwanga-und-gefahrten general 6 3 G
         "Hl. Karl Lwanga und Gefährten, Märtyrer in Uganda")
        ;; CH-Direktorium: G; laut WP in Deutschland F (unsicher)
        (bonifatius general 6 5 G
         "Hl. Bonifatius, Bischof, Glaubensbote in Deutschland, Märtyrer")
        (norbert-von-xanten general 6 6 g
         "Hl. Norbert von Xanten, Ordensgründer, Bischof von Magdeburg")
        (ephram-der-syrer general 6 9 g
         "Hl. Ephräm der Syrer, Diakon, Kirchenlehrer")
        (barnabas general 6 11 G "Hl. Barnabas, Apostel")
        (antonius-von-padua general 6 13 G
         "Hl. Antonius von Padua, Ordenspriester, Kirchenlehrer")
        (romuald general 6 19 g "Hl. Romuald, Abt, Ordensgründer")
        (aloisius-gonzaga general 6 21 G "Hl. Aloisius Gonzaga, Ordensmann")
        (paulinus general 6 22 g "Hl. Paulinus, Bischof von Nola")
        (john-fisher general 6 22 g
         "Hl. John Fisher, Bischof von Rochester, und hl. Thomas Morus, Lordkanzler, Märtyrer")
        (geburt-des-hl-johannes general 6 24 H
         "Geburt des hl. Johannes des Täufers")
        (cyrill-von-alexandrien general 6 27 g
         "Hl. Cyrill von Alexandrien, Bischof, Kirchenlehrer")
        ;; Kirchenlehrer seit 21.1.2022 (Titel im CH-Direktorium 2027)
        (irenaus general 6 28 G
         "Hl. Irenäus, Bischof von Lyon, Märtyrer, Kirchenlehrer")
        (petrus-und-hl-paulus general 6 29 H
         "Hl. Petrus und hl. Paulus, Apostel")
        (die-ersten-heiligen-martyrer general 6 30 g
         "Die ersten heiligen Märtyrer der Stadt Rom")
        (thomas general 7 3 F "Hl. Thomas, Apostel")
        (elisabeth general 7 4 g "Hl. Elisabeth, Königin von Portugal")
        (antonius-maria-zaccaria general 7 5 g
         "Hl. Antonius Maria Zaccaria, Priester, Ordensgründer")
        (maria-goretti general 7 6 g "Hl. Maria Goretti, Jungfrau, Märtyrin")
        ;; seit 2002 im GK
        (augustinus-zhao-rong general 7 9 g
         "Hl. Augustinus Zhao Rong, Priester, und Gefährten, Märtyrer in China")
        (benedikt-von-nursia general 7 11 G
         "Hl. Benedikt von Nursia, Abt, Vater des abendländischen Mönchtums")
        (heinrich-ii general 7 13 g "Hl. Heinrich II., Kaiser")
        (kamillus-von-lellis general 7 14 g
         "Hl. Kamillus von Lellis, Priester, Ordensgründer")
        (bonaventura general 7 15 G
         "Hl. Bonaventura, Ordensmann, Bischof, Kirchenlehrer")
        (unsere-liebe-frau-auf general 7 16 g
         "Unsere Liebe Frau auf dem Berge Karmel")
        ;; seit 2002 im GK
        (apollinaris general 7 20 g
         "Hl. Apollinaris, Bischof von Ravenna, Märtyrer")
        (laurentius-von-brindisi general 7 21 g
         "Hl. Laurentius von Brindisi, Ordenspriester, Kirchenlehrer")
        ;; seit 2016 Fest
        (maria-magdalena general 7 22 F
         "Hl. Maria Magdalena, Apostolin der Apostel")
        (birgitta-von-schweden general 7 23 g
         "Hl. Birgitta von Schweden, Ordensgründerin, Patronin Europas")
        ;; seit 2002 im GK
        (scharbel-machluf general 7 24 g
         "Hl. Scharbel Machluf, Ordenspriester")
        (jakobus general 7 25 F "Hl. Jakobus, Apostel")
        (joachim-und-hl-anna general 7 26 G
         "Hl. Joachim und hl. Anna, Eltern der Gottesmutter Maria")
        ;; seit 2021 (vorher nur Marta; Dekret 26.1.2021)
        (marta general 7 29 G "Hl. Marta, hl. Maria und hl. Lazarus")
        (petrus-chrysologus general 7 30 g
         "Hl. Petrus Chrysologus, Bischof von Ravenna, Kirchenlehrer")
        (ignatius-von-loyola general 7 31 G
         "Hl. Ignatius von Loyola, Priester, Ordensgründer")
        (alfons-maria-von-liguori general 8 1 G
         "Hl. Alfons Maria von Liguori, Ordensgründer, Bischof, Kirchenlehrer")
        (eusebius general 8 2 g "Hl. Eusebius, Bischof von Vercelli")
        (petrus-julianus-eymard general 8 2 g
         "Hl. Petrus Julianus Eymard, Priester, Ordensgründer")
        (johannes-maria-vianney general 8 4 G
         "Hl. Johannes Maria Vianney, Pfarrer von Ars")
        (weihetag-der-basilika-santa general 8 5 g
         "Weihetag der Basilika Santa Maria Maggiore in Rom")
        ;; Fest des Herrn: verdrängt einen Sonntag im Jahreskreis
        (verklaerung general 8 6 F "Verklärung des Herrn")
        (xystus-ii general 8 7 g
         "Hl. Xystus II., Papst, und Gefährten, Märtyrer")
        (kajetan general 8 7 g "Hl. Kajetan, Priester, Ordensgründer")
        (dominikus general 8 8 G "Hl. Dominikus, Priester, Ordensgründer")
        (theresia-benedicta-vom-kreuz general 8 9 g
         "Hl. Theresia Benedicta vom Kreuz (Edith Stein), Ordensfrau, Märtyrin, Patronin Europas")
        (laurentius general 8 10 F "Hl. Laurentius, Diakon, Märtyrer in Rom")
        (klara-von-assisi general 8 11 G
         "Hl. Klara von Assisi, Jungfrau, Ordensgründerin")
        ;; bis 2002 am 12.12.
        (johanna-franziska-von-chantal general 8 12 g
         "Hl. Johanna Franziska von Chantal, Ordensfrau")
        (pontianus general 8 13 g
         "Hl. Pontianus, Papst, und hl. Hippolyt, Priester, Märtyrer")
        (maximilian-maria-kolbe general 8 14 G
         "Hl. Maximilian Maria Kolbe, Ordenspriester, Märtyrer")
        (maria-aufnahme-in-den general 8 15 H "Mariä Aufnahme in den Himmel")
        (stephan general 8 16 g "Hl. Stephan, König von Ungarn")
        (johannes-eudes general 8 19 g
         "Hl. Johannes Eudes, Priester, Ordensgründer")
        (bernhard-von-clairvaux general 8 20 G
         "Hl. Bernhard von Clairvaux, Abt, Kirchenlehrer")
        (pius-x general 8 21 G "Hl. Pius X., Papst")
        (maria-konigin general 8 22 G "Maria Königin")
        (rosa-von-lima general 8 23 g "Hl. Rosa von Lima, Jungfrau")
        (bartholomaus general 8 24 F "Hl. Bartholomäus, Apostel")
        (ludwig general 8 25 g "Hl. Ludwig, König von Frankreich")
        (josef-von-calasanz general 8 25 g
         "Hl. Josef von Calasanz, Priester, Ordensgründer")
        (monika general 8 27 G "Hl. Monika, Mutter des hl. Augustinus")
        (augustinus-2 general 8 28 G
         "Hl. Augustinus, Bischof von Hippo, Kirchenlehrer")
        (enthauptung-des-hl-johannes general 8 29 G
         "Enthauptung des hl. Johannes des Täufers")
        (gregor-der-groe general 9 3 G
         "Hl. Gregor der Grosse, Papst, Kirchenlehrer")
        ;; seit 2025 im GK (Dekret 11.2.2025)
        (teresa-von-kalkutta-mutter general 9 5 g
         "Hl. Teresa von Kalkutta (Mutter Teresa), Ordensgründerin")
        (maria-geburt general 9 8 F "Mariä Geburt")
        (petrus-claver general 9 9 g "Hl. Petrus Claver, Priester")
        ;; seit 2002 im GK
        (heiligster-name-mariens general 9 12 g "Heiligster Name Mariens")
        (johannes-chrysostomus general 9 13 G
         "Hl. Johannes Chrysostomus, Bischof von Konstantinopel, Kirchenlehrer")
        ;; Fest des Herrn: verdrängt einen Sonntag im Jahreskreis
        (kreuzerhoehung general 9 14 F "Kreuzerhöhung")
        (gedachtnis-der-schmerzen-mariens general 9 15 G
         "Gedächtnis der Schmerzen Mariens")
        (kornelius general 9 16 G
         "Hl. Kornelius, Papst, und hl. Cyprian, Bischof von Karthago, Märtyrer")
        (robert-bellarmin general 9 17 g
         "Hl. Robert Bellarmin, Ordenspriester, Bischof, Kirchenlehrer")
        ;; seit 2021 im GK (Dekret 25.1.2021; WP-CRG nennt fälschlich 2019);
        ;; im RK/CH-Direktorium: Äbtissin, Mystikerin, Kirchenlehrerin
        (hildegard-von-bingen general 9 17 g
         "Hl. Hildegard von Bingen, Jungfrau, Kirchenlehrerin")
        (januarius general 9 19 g
         "Hl. Januarius, Bischof von Neapel, Märtyrer")
        (andreas-kim-taegon general 9 20 G
         "Hl. Andreas Kim Taegon, Priester, und hl. Paul Chong Hasang und Gefährten, Märtyrer in Korea")
        (matthaus general 9 21 F "Hl. Matthäus, Apostel und Evangelist")
        ;; seit 2002 im GK
        (pius-von-pietrelcina-padre general 9 23 G
         "Hl. Pius von Pietrelcina (Padre Pio), Ordenspriester")
        (kosmas-und-hl-damian general 9 26 g
         "Hl. Kosmas und hl. Damian, Ärzte, Märtyrer")
        (vinzenz-von-paul general 9 27 G
         "Hl. Vinzenz von Paul, Priester, Ordensgründer")
        (wenzel general 9 28 g "Hl. Wenzel, Herzog von Böhmen, Märtyrer")
        (laurentius-lorenzo-ruiz-und general 9 28 g
         "Hl. Laurentius (Lorenzo) Ruiz und Gefährten, Märtyrer")
        (michael general 9 29 F
         "Hl. Michael, hl. Gabriel und hl. Rafael, Erzengel")
        (hieronymus general 9 30 G "Hl. Hieronymus, Priester, Kirchenlehrer")
        (theresia-vom-kinde-jesus general 10 1 G
         "Hl. Theresia vom Kinde Jesus (von Lisieux), Ordensfrau, Kirchenlehrerin")
        (heilige-schutzengel general 10 2 G "Heilige Schutzengel")
        (franz-von-assisi general 10 4 G
         "Hl. Franz von Assisi, Ordensgründer")
        ;; seit 2020 im GK (Dekret 18.5.2020)
        (faustina-kowalska general 10 5 g "Hl. Faustina Kowalska, Jungfrau")
        (bruno general 10 6 g "Hl. Bruno, Mönch, Einsiedler, Ordensgründer")
        (unsere-liebe-frau-vom general 10 7 G
         "Unsere Liebe Frau vom Rosenkranz")
        (dionysius general 10 9 g
         "Hl. Dionysius, Bischof von Paris, und Gefährten, Märtyrer")
        (johannes-leonardi general 10 9 g
         "Hl. Johannes Leonardi, Priester, Ordensgründer")
        ;; seit 2026 im GK (Dekret 9.11.2025, publ. 3.2.2026)
        (john-henry-newman general 10 9 g
         "Hl. John Henry Newman, Priester, Kirchenlehrer")
        ;; seit 2014 im GK
        (johannes-xxiii general 10 11 g "Hl. Johannes XXIII., Papst")
        (kallistus-i general 10 14 g "Hl. Kallistus I., Papst, Märtyrer")
        (theresia-von-jesus-von general 10 15 G
         "Hl. Theresia von Jesus (von Ávila), Ordensfrau, Kirchenlehrerin")
        (hedwig-von-andechs general 10 16 g
         "Hl. Hedwig von Andechs, Herzogin von Schlesien")
        (margareta-maria-alacoque general 10 16 g
         "Hl. Margareta Maria Alacoque, Ordensfrau")
        (ignatius general 10 17 G
         "Hl. Ignatius, Bischof von Antiochien, Märtyrer")
        (lukas general 10 18 F "Hl. Lukas, Evangelist")
        (johannes-de-brebeuf-und general 10 19 g
         "Hl. Johannes de Brébeuf und hl. Isaak Jogues, Priester, und Gefährten, Märtyrer in Nordamerika")
        (paul-vom-kreuz general 10 19 g
         "Hl. Paul vom Kreuz, Priester, Ordensgründer")
        ;; seit 2014 im GK
        (johannes-paul-ii general 10 22 g "Hl. Johannes Paul II., Papst")
        (johannes-von-capestrano general 10 23 g
         "Hl. Johannes von Capestrano, Ordenspriester, Wanderprediger")
        (antonius-maria-claret general 10 24 g
         "Hl. Antonius Maria Claret, Bischof von Santiago in Kuba, Ordensgründer")
        (simon-und-hl-judas general 10 28 F
         "Hl. Simon und hl. Judas, Apostel")
        (allerheiligen general 11 1 H "Allerheiligen")
        ;; formal kein Hochfest, steht aber im Rang der Hochfeste (GOK Nr.
        ;; 3); verdrängt auch einen Sonntag im Jahreskreis
        (allerseelen-gedachtnis-aller-verstorbenen general 11 2 H
         "Allerseelen (Gedächtnis aller verstorbenen Gläubigen)")
        (martin-von-porres general 11 3 g "Hl. Martin von Porres, Ordensmann")
        (karl-borromaus general 11 4 G
         "Hl. Karl Borromäus, Bischof von Mailand")
        ;; verdrängt einen Sonntag im Jahreskreis
        (lateran general 11 9 F "Weihetag der Lateranbasilika")
        (leo-der-groe general 11 10 G
         "Hl. Leo der Grosse, Papst, Kirchenlehrer")
        (martin general 11 11 G "Hl. Martin, Bischof von Tours")
        (josaphat general 11 12 G
         "Hl. Josaphat, Bischof von Polozk, Märtyrer")
        (albert-der-groe general 11 15 g
         "Hl. Albert der Grosse, Ordensmann, Bischof, Kirchenlehrer")
        (margareta general 11 16 g "Hl. Margareta, Königin von Schottland")
        ;; im deutschen Sprachgebiet am 17.11. (s. de-region)
        (gertrud-von-helfta general 11 16 g
         "Hl. Gertrud von Helfta, Ordensfrau, Mystikerin")
        ;; im deutschen Sprachgebiet am 19.11. (s. de-region)
        (elisabeth-von-thuringen general 11 17 G
         "Hl. Elisabeth von Thüringen, Landgräfin")
        (weihetag-der-basiliken-st general 11 18 g
         "Weihetag der Basiliken St. Peter und St. Paul zu Rom")
        (gedenktag-unserer-lieben-frau general 11 21 G
         "Gedenktag Unserer Lieben Frau in Jerusalem")
        (cacilia general 11 22 G "Hl. Cäcilia, Jungfrau, Märtyrin in Rom")
        (klemens-i general 11 23 g "Hl. Klemens I., Papst, Märtyrer")
        (kolumban general 11 23 g
         "Hl. Kolumban, Abt von Luxeuil und von Bobbio, Glaubensbote im Frankenreich")
        (andreas-dung-lac general 11 24 G
         "Hl. Andreas Dung-Lac, Priester, und Gefährten, Märtyrer in Vietnam")
        ;; seit 2002 im GK
        (katharina-von-alexandrien general 11 25 g
         "Hl. Katharina von Alexandrien, Jungfrau, Märtyrin")
        (andreas general 11 30 F "Hl. Andreas, Apostel")
        (franz-xaver general 12 3 G
         "Hl. Franz Xaver, Ordenspriester, Glaubensbote in Indien und Ostasien")
        (johannes-von-damaskus general 12 4 g
         "Hl. Johannes von Damaskus, Priester, Kirchenlehrer")
        (nikolaus general 12 6 g "Hl. Nikolaus, Bischof von Myra")
        (ambrosius general 12 7 G
         "Hl. Ambrosius, Bischof von Mailand, Kirchenlehrer")
        ;; Verlegungsregel bei Adventssonntag s. liturgy-notes.md
        (hochfest-der-ohne-erbsunde general 12 8 H
         "Hochfest der ohne Erbsünde empfangenen Jungfrau und Gottesmutter Maria")
        ;; seit 2002 im GK
        (johannes-didakus-juan-diego general 12 9 g
         "Hl. Johannes Didakus (Juan Diego) Cuauhtlatoatzin")
        ;; seit 2019 im GK (Dekret 7.10.2019)
        (unsere-liebe-frau-von-2 general 12 10 g
         "Unsere Liebe Frau von Loreto")
        (damasus-i general 12 11 g "Hl. Damasus I., Papst")
        ;; seit 2002 im GK
        (unsere-liebe-frau-von-3 general 12 12 g
         "Unsere Liebe Frau von Guadalupe")
        (luzia general 12 13 G "Hl. Luzia, Jungfrau, Märtyrin in Syrakus")
        (johannes-vom-kreuz general 12 14 G
         "Hl. Johannes vom Kreuz, Ordenspriester, Kirchenlehrer")
        ;; im deutschen Sprachgebiet am 27.4. (s. de-region)
        (petrus-kanisius general 12 21 g
         "Hl. Petrus Kanisius, Ordenspriester, Kirchenlehrer")
        (johannes-von-krakau-kanty general 12 23 g
         "Hl. Johannes von Krakau (Kanty), Priester")
        ;; CH: Zweiter Weihnachtstag
        (stephanus general 12 26 F "Hl. Stephanus, erster Märtyrer")
        (johannes general 12 27 F "Hl. Johannes, Apostel und Evangelist")
        (unschuldige-kinder general 12 28 F "Unschuldige Kinder")
        (thomas-becket general 12 29 g
         "Hl. Thomas Becket, Bischof von Canterbury, Märtyrer")
        (silvester-i general 12 31 g "Hl. Silvester I., Papst")
        ;; Montag nach Pfingsten (= Pfingstmontag im dt. Sprachgebiet; im
        ;; CH-Direktorium als G am Pfingstmontag, Messe vom Pfingstmontag aus
        ;; pastoralen Gründen möglich); seit 2018 (Dekret 11.2.2018); hat
        ;; Vorrang vor anderen Gedenktagen
        (maria-mutter-kirche general 0 50 G "Maria, Mutter der Kirche")
        ;; Samstag nach dem 2. Sonntag nach Pfingsten (Tag nach
        ;; Herz-Jesu-Fest = Pfingsten + 20 Tage); CH-Direktorium 2026/2027:
        ;; verdrängt einen gleichzeitig fallenden G (Antonius 2026,
        ;; Bonifatius 2027)
        (herz-mariae general 0 69 G "Unbeflecktes Herz Mariä")
        ;; ---- de-region ----
        ;; im CH-Direktorium als (RK) geführt; fehlt in WP-RK
        (valentin de-region 1 7 g "Hl. Valentin, Bischof von Rätien")
        (severin de-region 1 8 g "Hl. Severin, Mönch in Norikum")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (meinrad de-region 1 21 g
         "Hl. Meinrad, Mönch auf der Reichenau, Einsiedler, Märtyrer")
        ;; rank lowered from G (wegen Meinrad am selben Tag)
        (agnes de-region 1 21 g "Hl. Agnes, Jungfrau, Märtyrin in Rom")
        (heinrich-seuse de-region 1 23 g
         "Sel. Heinrich Seuse, Ordenspriester, Mystiker")
        (rabanus-maurus de-region 2 4 g
         "Hl. Rabanus Maurus, Bischof von Mainz")
        ;; rank raised from G
        (cyrill de-region 2 14 F
         "Hl. Cyrill (Konstantin), Mönch, und hl. Methodius, Bischof, Glaubensboten bei den Slawen, Schutzpatrone Europas")
        ;; moves general 05-14
        (matthias de-region 2 24 F "Hl. Matthias, Apostel")
        (walburga de-region 2 25 g
         "Hl. Walburga, Äbtissin von Heidenheim in Franken")
        (fridolin-von-sackingen de-region 3 6 g
         "Hl. Fridolin von Säckingen, Mönch, Glaubensbote")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (bruno-von-querfurt de-region 3 9 g
         "Hl. Bruno von Querfurt, Bischof, Glaubensbote bei den Preussen, Märtyrer")
        (mathilde de-region 3 14 g
         "Hl. Mathilde, Gemahlin König Heinrichs I.")
        (klemens-maria-hofbauer de-region 3 15 g
         "Hl. Klemens Maria Hofbauer, Ordenspriester")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (gertrud de-region 3 17 g "Hl. Gertrud, Äbtissin von Nivelles")
        (liudger de-region 3 26 g
         "Hl. Liudger, Bischof von Münster, Glaubensbote")
        (leo-ix de-region 4 19 g "Hl. Leo IX., Papst")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (konrad-von-parzham de-region 4 21 g
         "Hl. Konrad von Parzham, Ordensbruder in Altötting")
        ;; moves general 12-21
        (petrus-kanisius de-region 4 27 g
         "Hl. Petrus Kanisius, Ordenspriester, Kirchenlehrer")
        ;; rank raised from G
        (katharina-von-siena de-region 4 29 F
         "Hl. Katharina von Siena, Ordensfrau, Kirchenlehrerin, Schutzpatronin Europas")
        (florian de-region 5 4 g
         "Hl. Florian, Märtyrer, und hll. Märtyrer von Lorch")
        (godehard de-region 5 5 g "Hl. Godehard, Bischof von Hildesheim")
        (johannes-nepomuk de-region 5 16 g
         "Hl. Johannes Nepomuk, Priester, Märtyrer")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (hermann-josef de-region 5 21 g
         "Hl. Hermann Josef, Ordenspriester, Mystiker")
        (vitus-veit de-region 6 15 g "Hl. Vitus (Veit), Märtyrer in Sizilien")
        (benno de-region 6 16 g "Hl. Benno, Bischof von Meissen")
        ;; unsicher: im CH-Direktorium 2027 als (RK) markiert, fehlt aber in
        ;; WP-RK; ob auch in DE/AT im RK, nicht geprüft
        (josefmaria-escriva-de-balaguer de-region 6 26 g
         "Hl. Josefmaria Escrivá de Balaguer, Priester")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (hemma-von-gurk de-region 6 27 g
         "Hl. Hemma von Gurk, Stifterin von Gurk und Admont")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (otto de-region 6 30 g
         "Hl. Otto, Bischof von Bamberg, Glaubensbote in Pommern")
        ;; moves general 05-31 (franz./ital. Schweiz bleibt beim 31.5.)
        (maria-heimsuchung de-region 7 2 F "Mariä Heimsuchung")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (ulrich de-region 7 4 g "Hl. Ulrich, Bischof von Augsburg")
        (willibald de-region 7 7 g
         "Hl. Willibald, Bischof von Eichstätt, Glaubensbote")
        (kilian de-region 7 8 g
         "Hl. Kilian, Bischof von Würzburg, und Gefährten, Glaubensboten, Märtyrer")
        (knud de-region 7 10 g
         "Hl. Knud, König von Dänemark, hl. Erich, König von Schweden, und hl. Olaf, König von Norwegen, Märtyrer")
        ;; rank raised from G
        (benedikt-von-nursia de-region 7 11 F
         "Hl. Benedikt von Nursia, Abt, Vater des abendländischen Mönchtums, Schutzpatron Europas")
        ;; replaces general 07-13 (Hl. Heinrich II.)
        (heinrich-ii de-region 7 13 g
         "Hl. Heinrich II. und hl. Kunigunde, Kaiserpaar")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (margareta-2 de-region 7 20 g
         "Hl. Margareta, Jungfrau, Märtyrin in Antiochien")
        ;; rank raised from g
        (birgitta-von-schweden de-region 7 23 F
         "Hl. Birgitta von Schweden, Ordensgründerin, Schutzpatronin Europas")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (christophorus de-region 7 24 g
         "Hl. Christophorus, Märtyrer in Kleinasien")
        ;; rank raised from g
        (theresia-benedicta-vom-kreuz de-region 8 9 F
         "Hl. Theresia Benedicta vom Kreuz (Edith Stein), Ordensfrau, Märtyrin, Schutzpatronin Europas")
        (paulinus-2 de-region 8 31 g
         "Hl. Paulinus, Bischof von Trier, Märtyrer")
        (lambert de-region 9 18 g
         "Hl. Lambert, Bischof von Maastricht, Glaubensbote in Brabant, Märtyrer")
        (mauritius-und-gefahrten de-region 9 22 g
         "Hl. Mauritius und Gefährten, Märtyrer der Thebäischen Legion")
        (rupert-und-hl-virgil de-region 9 24 g
         "Hl. Rupert und hl. Virgil, Bischöfe von Salzburg, Glaubensboten")
        ;; in der Schweiz H (s. ch)
        (niklaus-von-flue de-region 9 25 g
         "Hl. Niklaus von Flüe, Einsiedler, Friedensstifter")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (lioba de-region 9 28 g "Hl. Lioba, Äbtissin von Tauberbischofsheim")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (gallus de-region 10 16 g
         "Hl. Gallus, Mönch, Einsiedler, Glaubensbote am Bodensee")
        (wendelin de-region 10 20 g "Hl. Wendelin, Einsiedler im Saarland")
        (ursula-und-gefahrtinnen de-region 10 21 g
         "Hl. Ursula und Gefährtinnen, Jungfrauen, Märtyrinnen in Köln")
        (wolfgang de-region 10 31 g "Hl. Wolfgang, Bischof von Regensburg")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (hubert de-region 11 3 g "Hl. Hubert, Bischof von Lüttich")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (pirmin de-region 11 3 g
         "Hl. Pirmin, Abtbischof, Glaubensbote am Oberrhein")
        (leonhard de-region 11 6 g "Hl. Leonhard, Einsiedler von Limoges")
        (willibrord de-region 11 7 g
         "Hl. Willibrord, Bischof von Utrecht, Glaubensbote bei den Friesen")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (leopold de-region 11 15 g "Hl. Leopold, Markgraf von Österreich")
        ;; moves general 11-16
        (gertrud-von-helfta de-region 11 17 g
         "Hl. Gertrud von Helfta, Ordensfrau, Mystikerin")
        ;; moves general 11-17
        (elisabeth-von-thuringen de-region 11 19 G
         "Hl. Elisabeth von Thüringen, Landgräfin")
        (konrad-und-hl-gebhard de-region 11 26 g
         "Hl. Konrad und hl. Gebhard, Bischöfe von Konstanz")
        (luzius de-region 12 2 g "Hl. Luzius, Bischof von Chur, Märtyrer")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (barbara de-region 12 4 g "Hl. Barbara, Märtyrin in Nikomedien")
        (anno de-region 12 5 g "Hl. Anno, Bischof von Köln")
        ;; im CH-Direktorium als (RK); fehlt in WP-RK
        (odilia de-region 12 13 g
         "Hl. Odilia, Äbtissin, Gründerin von Odilienberg und Niedermünster im Elsass")
        ;; rank lowered from G (CH-Direktorium und WP-RK übereinstimmend)
        (luzia de-region 12 13 g "Hl. Luzia, Jungfrau, Märtyrin in Syrakus")
        ;; ---- ch ----
        ;; im Direktorium als (DK) ohne Bistumskürzel = alle Bistümer der
        ;; deutschsprachigen Schweiz
        (muttergottes-von-einsiedeln ch 7 16 g "Muttergottes von Einsiedeln")
        ;; (DK); im Bistum Sitten H als Bistumspatron
        (theodor ch 8 16 g "Hl. Theodor, Bischof von Octodurus-Martinach")
        ;; rank raised from g (RK); Bruder Klaus
        (niklaus-von-flue ch 9 25 H
         "Hl. Niklaus von Flüe, Einsiedler, Friedensstifter, Landespatron")
        ;; (DK); im Bistum Basel H als Bistumspatrone
        (urs-und-hl-viktor ch 9 30 g "Hl. Urs und hl. Viktor, Märtyrer")
        ;; rank lowered from G (Direktorium: "GK und RK: G"); im Bistum Basel
        ;; G am 1.10.
        (hieronymus ch 9 30 g "Hl. Hieronymus, Priester, Kirchenlehrer")
        ;; ---- chur ----
        ;; in der Kathedrale H
        (jahrestag-der-weihe-der chur 6 2 F
         "Jahrestag der Weihe der Kathedrale Chur")
        ;; auch Bistümer Basel und LGF
        (maria-theresia-scherer chur 6 16 g
         "Sel. Maria Theresia Scherer, Ordensfrau")
        ;; Kloster Disentis
        (placidus chur 7 12 G
         "Hl. Placidus, Märtyrer, und hl. Sigisbert, Mönch")
        ;; rank raised from g (ch)
        (muttergottes-von-einsiedeln chur 7 16 G
         "Muttergottes von Einsiedeln")
        ;; auch Bistümer Basel, St. Gallen, LGF
        (apollinaris-morel chur 9 2 g
         "Sel. Apollinaris Morel, Ordenspriester, Märtyrer")
        ;; in der Stadt Zürich H
        (felix-und-hl-regula chur 9 11 g
         "Hl. Felix und hl. Regula, Märtyrer, Patrone der Stadt Zürich")
        ;; rank raised from g
        (mauritius-und-gefahrten chur 9 22 G
         "Hl. Mauritius und Gefährten, Märtyrer der Thebäischen Legion")
        (adalgott chur 10 3 g "Hl. Adalgott, Bischof von Chur")
        ;; rank raised from g
        (gallus chur 10 16 G
         "Hl. Gallus, Mönch, Einsiedler, Glaubensbote am Bodensee")
        ;; Rang unverändert G; nur Namenszusatz
        (karl-borromaus chur 11 4 G
         "Hl. Karl Borromäus, Bischof von Mailand, 2. Patron des Bistums Chur")
        (otmar chur 11 16 G "Hl. Otmar, Gründerabt von St. Gallen")
        ;; Florinus
        (florin-aus-dem-vintschgau chur 11 17 G
         "Hl. Florin aus dem Vintschgau, Pfarrer in Remüs")
        ;; rank raised from g (RK)
        (luzius chur 12 2 H
         "Hl. Luzius, Bischof von Chur, Märtyrer, Hauptpatron des Bistums")))))
