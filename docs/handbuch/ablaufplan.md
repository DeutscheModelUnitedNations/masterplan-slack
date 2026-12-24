# Ablaufplan

Im Ablaufplan pflegst du Tage und Programmpunkte einer Veranstaltung. Dafür brauchst du
„Ablaufplan bearbeiten“; mit „ansehen“ siehst du alles, änderst aber nichts.

![Der Ablaufplan als Liste](shot:ablaufplan)

## Tage

Tage stehen oben als Tabs und haben optional ein Datum. Ist ein Tag heute, ist er markiert und beim
Öffnen vorausgewählt. Ohne Datum gibt es für den Tag keine Prüfung der Anwesenheit und keine Nachrichten zu
Fahrten.

Löschst du einen Tag, sind auch seine Programmpunkte weg, **ohne Papierkorb**. Zur Sicherheit musst du
seinen Namen eingeben oder kopieren und einfügen.

### Planungsmodus {#planungsmodus}

Ein neuer Tag startet im **Planungsmodus**. Schalte ihn aus, wenn der Tag fertig ist; einschalten kannst du
ihn jederzeit wieder. Solange er an ist:

- sieht ihn nur das Orga-Team, in „Mein Plan“ fehlt er für alle,
- gibt es keinen echten Slack-Versand, keine Nachrichten zu Fahrten und keine Meldungen an den
  Orga-Channel. Der Test-Channel geht weiter.

Ein Import, der den Tag ersetzt, behält den Modus. Tage, die ein Import neu anlegt, sind gleich sichtbar.

## Liste und Kalender

Die **Liste** ist die Standardansicht, mit Suche nach Programmpunkt, Ort, Person oder Fahrzeug (Name
oder Kennzeichen). Aus den Vorschlägen kannst du mehrere Personen, Gruppen, Orte und Fahrzeuge wählen.
Dann bleiben die Programmpunkte,

- bei denen mindestens eine der Personen eingeteilt ist,
- die an einem der Orte (samt Unterorten) stattfinden
- und die mit einem der Fahrzeuge fahren.

Der [**Kalender**](#kalender) zeigt Überschneidungen.

Beide Ansichten zeigen heute eine Linie mit der aktuellen Uhrzeit, heben laufende Programmpunkte hervor und grauen vergangene aus.

Hat sich seit dem letzten [Slack-Versand](slack-versand) an einem Tag etwas geändert, steht darüber, wie
viele Personen einen veralteten Plan haben, mit Link zum Versand (nur mit „Slack: echt versenden“). Von
selbst wird nichts gesendet.

## Kalender {#kalender}

![Der Ablaufplan als Kalender](shot:ablaufplan-kalender)

- **Anlegen:** Ein Klick auf eine freie Stelle legt zu dieser Uhrzeit einen Programmpunkt an. Ziehst du dort mit
  gedrückter Maustaste auf, sind „Von“ und „Bis“ gleich gesetzt (**Esc** bricht ab). Auf großen
  Bildschirmen bleibt rechts neben den Programmpunkten immer ein Streifen dafür frei.
- **Verschieben:** Zieh einen Programmpunkt mit der Maus an eine andere Uhrzeit, im Raster von 15 Minuten. Die
  Länge bleibt gleich. Am oberen und unteren Rand änderst du „Von“ und „Bis“; ein
  Programmpunkt ohne Endzeit bekommt dabei eine. **Esc** bricht ab, nach dem
  Loslassen gibt es zehn Sekunden lang **„Rückgängig“**. Es ändert sich immer nur die Zeit.
- **Gesperrt** sind Fahrten, die schon losgefahren sind. Bei aufgeteilten Fahrten fragt die App, ob die
  anderen Teilfahrten angepasst werden. Auf Touch-Geräten änderst du die Zeit im Seitenpanel.
- **Mehr Angaben:** Bleibt die Maus kurz auf einem Programmpunkt (oder mit der Tabulatortaste), stehen
  Zeit, Ort, Personen, Verantwortliche und Warnungen in einer Karte.
- **Farbe nach** Art, Ort oder Gruppe. Je mehr Personen, desto kräftiger (1–3, 4–10, ab 11). Sind mehrere
  Gruppen dabei, hat jede einen schmalen Streifen. Die sieben Farben gehen an die
  häufigsten Orte oder Gruppen des Tages, der Rest ist grau. Rot heißt immer: läuft gerade.
- **Plus und Minus** (oder Strg + Mausrad) ändern die Höhe der Stunden. Dein Browser merkt sich beides.

### Nebeneinander {#nebeneinander}

**„Nebeneinander“** zeigt zwei Spalten. In jeder wählst du Personen, Gruppen, Orte oder Fahrzeuge. Sind auf beiden
Seiten Personen oder Gruppen gewählt, siehst du oben und grün im Kalender, wann **beide Seiten frei** sind:
Hinweise zählen nicht als belegt, alle anderen Programmpunkte schon. Abwesende sind nicht frei. Die Auswahl steht in
der Adresse der Seite und lässt sich als Link teilen. Auf dem Handy stehen die Spalten untereinander.

![Zwei Spalten mit gemeinsamer freier Zeit](shot:kalender-nebeneinander)

## Programmpunkte

Ein Klick auf einen Programmpunkt öffnet ihn rechts im Seitenpanel.

![Ein Programmpunkt im Seitenpanel](shot:programmpunkt)

- **Von, Bis, Zeit-Hinweis:** Uhrzeiten sind echte Zeiten. Text wie „danach“ oder „open end“
  gehört in den Zeit-Hinweis; er steht neben oder statt der Uhrzeit.
- **Termin oder Hinweis:** Ein **Termin** heißt „man muss da sein“. Ein **Hinweis** ist nur zur Info
  (z. B. „Ballkleidung einpacken“): Er löst keine Warnungen aus, „Jetzt / Als Nächstes“ überspringt
  ihn, und in Slack steht ℹ️ davor.
- **Aufgabe:** ein Termin wie Spülen oder Kochen, bei dem mitgezählt wird, wer wie oft dran war, siehe
  [Aufgaben verteilen](#aufgaben).
- **Shuttle:** eine Fahrt mit Start und Ziel, siehe [Lagebild](lagebild) und
  [Fahrzeuge](fahrzeuge).
- **Ort:** aus den [Orten](orte); mit Kartenposition zeigt der Programmpunkt eine Karte.
- **Weitere Angaben:** zugeklappt; die Zeile zeigt, was eingetragen ist. Darin stehen Team-Info, Zeit-Hinweis und
  bei neuen Programmpunkten „Auch an anderen Tagen anlegen“.
- **Team-Info:** Eingeschaltet sehen alle Eingeteilten, wer noch dabei ist, in Slack und in
  „Mein Plan“. Ausgeschaltet zeigt die App dort keine Namen.

### Duplizieren {#duplizieren}

**„Duplizieren“** unten im Seitenpanel legt denselben Programmpunkt noch einmal an, mit Zeit, Ort und
Personen. Wähle
oben einen oder mehrere Tage, auch denselben Tag für eine zweite Schicht, und ändere, was anders sein soll.
Die Kopien sind eigenständig: Änderungen am Original wirken nicht auf sie. Von einer aufgeteilten Fahrt wird
nur diese eine Teilfahrt kopiert.

![Einen Programmpunkt auf andere Tage duplizieren](shot:duplizieren)

### Personen einteilen {#personen-einteilen}

Wer schon eingeteilt ist, steht oben. Haken bei den Personen setzen, oder mit einem Klick **„Alle“** oder eine [Gruppe](gruppen). Einzelne
lassen sich danach wieder abwählen.

- Wer laut [Anwesenheit](personen#anwesenheit) nicht da ist, ist ausgegraut (lässt sich aber trotzdem
  anhaken); wer nur zeitweise da ist, hat ein Uhr-Symbol. „Alle“ und Gruppen haken nur an, wer nicht
  die ganze Zeit fehlt.
- **„Alle an diesem Ort“** hakt alle an, die laut Plan zu Beginn am Ort sind, bei einer Fahrt am Start.
- Bei jeder Person steht, wo sie laut Plan dann ist, und unter dem Namen, was sie zur selben Zeit
  schon hat. **„Nur freie“** blendet alle aus, die dann schon eingeteilt oder abwesend sind; einteilen
  kannst du sie trotzdem. Hinweise zählen nicht als belegt.
- Ein Programmpunkt braucht **mindestens eine** eingeteilte Person.
- **Verantwortlich:** Bei Terminen, Aufgaben und Hinweisen macht die Krone neben einer Person sie
  verantwortlich, auch mehrere. Mit der Maus erscheint die Krone beim Drüberfahren. Alle Eingeteilten sehen in Slack und in „Mein Plan“, wer verantwortlich ist („👑
  Verantwortlich: Alma Ahorn, Bruno Birke“), auch ohne Team-Info. Bei Fahrten steht an dieser Stelle
  das Lenkrad für „fährt“.

![Ein Termin mit zwei Verantwortlichen](shot:verantwortlich)

### Benötigte Personen {#benoetigt}

Bei Terminen und Aufgaben kannst du angeben, wie viele Personen es mindestens braucht. Solange weniger
eingeteilt sind, steht im Ablaufplan die Warnung „Es fehlen noch Personen“; **„Lösen“** schlägt vor, wer da
und frei ist. Ohne Angabe prüft die App nichts. Bei Fahrten zählen die Plätze des Fahrzeugs.

### Aufgaben verteilen {#aufgaben}

Bei der Art **„Aufgabe“** steht neben jedem Namen, wie oft die Person in dieser Veranstaltung schon für
andere Aufgaben eingeteilt ist. Jede Aufgabe zählt gleich, sobald jemand eingeteilt ist.

Trägst du unter **„Benötigte Personen“** ein, wie viele es braucht, nennt **„Personen vorschlagen“** so viele, wie
noch fehlen: Sie sind zu der Zeit da und frei und waren bisher am seltensten dran. Eingeteilt sind sie erst nach **„Einteilen“** und dem Speichern.

![Eine Aufgabe mit Vorschlag](shot:aufgabe)

Den Überblick, wer wie oft dran war, zeigt [Personen](personen#aufgaben).

## Warnungen

Über dem Tag stehen Warnungen, nach Art zusammengefasst. Alle, die den Ablaufplan ansehen dürfen, sehen sie. **Wichtig** ist, was so nicht geht, etwa zwei
Orte zur gleichen Zeit. **Bitte prüfen** kann gewollt sein oder an fehlenden Angaben liegen. Zum Beispiel:

- **Zur gleichen Zeit an zwei Orten:** Personen sind für zwei Programmpunkte an
  verschiedenen Orten eingeteilt, oder einer davon ist eine Fahrt (eine Meldung pro Paar). Am selben Ort heißt die Warnung **Zwei Programmpunkte zur gleichen Zeit**.
- **Programmpunkt an einem anderen Ort:** Ein Programmpunkt ist woanders, als die Fahrten die Person hinbringen.
- **Eingeteilt, aber nicht da:** Jemand ist eingeteilt, aber ganz oder teilweise nicht da.
- **Es fehlen noch Personen:** Weniger eingeteilt als [benötigt](#benoetigt).
- Fahrzeugprobleme, siehe [Fahrzeuge](fahrzeuge).

![Vorschläge unter „Lösen“ an einer Warnung](shot:warnung-loesen)

An jeder Warnung:

- **Lösen** klappt unter der Warnung auf, was hilft, je Programmpunkt eine
  Zeile. Bei zweien zeigt ein Zeitstrahl die Überschneidung. Vorgeschlagen wird etwa: austragen, eine freie
  Person als Ersatz, in einer früheren Fahrt mitfahren, ein anderes Fahrzeug, die Fahrt aufteilen oder die
  Leerfahrt anlegen.
  Ein Klick speichert sofort, danach kannst du es kurz **rückgängig** machen; nur Aufteilen und Leerfahrt
  öffnen erst das Seitenpanel. Ersatz ist nur, wer die ganze Zeit da und frei ist und laut Plan nicht
  woanders. Den Knopf siehst du mit „Ablaufplan bearbeiten“, und nur, wenn es einen Vorschlag gibt und
  die Fahrt noch nicht losgefahren ist.
- **Öffnen** zeigt den Kalender [nebeneinander](#nebeneinander): links die Betroffenen oder das Fahrzeug,
  rechts die Orte. Die Programmpunkte der Warnung leuchten kurz auf.
- Ein Klick auf einen Programmpunkt, im Text oder unter „Lösen“, öffnet ihn zum Bearbeiten.

Was gewollt ist, schaltest du mit der durchgestrichenen Glocke für alle **stumm**, hier oder im
[Lagebild](lagebild); unter „Stummgeschaltet“ holst du es zurück. Dafür brauchst du „Startorte setzen, alle Shuttles abhaken, Warnungen stummschalten“.
Ändern sich die beteiligten Daten, kommt die Warnung von selbst wieder.

## Gleichzeitig bearbeiten

Hat jemand einen Programmpunkt gespeichert, während er bei dir offen war, wird deine Version nicht einfach
darübergeschrieben. Das Seitenpanel zeigt, wer wann was geändert hat:

- **„Meine Änderungen trotzdem speichern“** übernimmt nur, was du geändert hast,
- **„Deren Stand laden“** verwirft deine Eingaben.

## Verlauf

Unten in jedem Programmpunkt steht, wer wann was geändert hat (z. B. „Uhrzeit: 09:00 → 09:30“,
„Personen: + Alma Ahorn“). Unter einer Änderung setzt **„Zurücksetzen“** den Programmpunkt nach einer
Rückfrage auf den Stand davor, samt späterer Änderungen. Siehe [Papierkorb und Verlauf](papierkorb).
