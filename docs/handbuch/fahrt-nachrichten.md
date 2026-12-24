# Nachrichten zu Fahrten

Zu jeder Fahrt kann TMK-Bot selbst Slack-Nachrichten schicken: an alle Eingeteilten, zum Abhaken
direkt in Slack. Sie kommen von **Ping (TMK-Bot)**, der Taube: kurz und dringend.

## Einschalten

Im [Lagebild](lagebild) unter „Einstellungen“, je Veranstaltung (Standard: aus). Dafür brauchst du
„Startorte setzen, alle Shuttles abhaken …“ **und** „Slack: echt versenden“.

- **Nur an den Test-Channel:** je Fahrt eine Nachricht in den Test-Channel. Die Knöpfe darin ändern trotzdem
  den echten Masterplan. An jeder Fahrt kannst du die Nachrichten auch **von Hand auslösen**, etwa mit „Nachricht zur Fahrt“,
  unabhängig von der Uhrzeit. Erneutes Senden ersetzt die vorige Testnachricht.
- **An alle Eingeteilten:** als Direktnachricht an die Personen selbst.

## Was verschickt wird

- **Vor der Abfahrt** (Standard 10 Minuten, einstellbar) bekommen alle Eingeteilten eine
  Direktnachricht mit **Losgefahren**; danach wird daraus **Angekommen**. Beides lässt sich auch
  zurücknehmen. Es bleibt eine Nachricht pro Fahrt, die dem Stand im Masterplan folgt, egal wo
  abgehakt wird.
- Die Nachricht nennt die **Zieladresse**, mit Links für die Navigation in Google Maps oder Apple Karten.
- **Mitfahrende ändern** meldet, wer fehlt oder zusätzlich dabei ist (zuerst die, die gerade am Start sind; Abwesende unter „Abwesend“).
- **Verspätung melden** (auch im Lagebild und in „Mein Plan“). Die Minuten gelten gegenüber dem Plan;
  Warnungen und Erinnerungen verschieben sich mit. Ändert sich die geplante Uhrzeit, verfällt die
  Meldung.
- **Erinnerungen** an alle, wenn Abfahrt oder Ankunft nach der Zeit unter „Verspätet nach“ noch nicht
  abgehakt ist.
- Wird eine angekündigte Fahrt **gelöscht** (auch mit ihrem Tag oder durch einen Import) oder in einen
  normalen Programmpunkt geändert, steht in ihrer Nachricht danach „Diese Fahrt entfällt“, ohne Knöpfe.
- Je Fahrt legt **„Namen in der Slack-Nachricht“** fest, ob die Nachricht Fahrer\*innen und
  Mitfahrende nennt.

## Orga-Channel

Im Lagebild trägst du die Channel-ID ein (der Bot muss dort Mitglied sein). Dorthin meldet Ping je
einmal:

- überfällige und verspätete Fahrten,
- Fehlende,
- Personen, die zu einem Programmpunkt am falschen Ort sind (von 30 Minuten vor bis 30 Minuten nach dem Beginn).

Stummgeschaltete Warnungen meldet Ping nicht. Im Testmodus geht alles in den Test-Channel;
**„Meldungen testen“** schickt alle offenen Meldungen des gewählten Tages.

## Grenzen

- Zugeordnet wird über das **gespeicherte Slack-Konto** der Person, sonst über ihre **E-Mail**. Über den
  Namen wird nicht gesucht. Wer so nicht gefunden wird, bekommt nichts und steht im Lagebild unter
  **„Nicht per Slack erreichbar“**.
- Fahrten ohne Uhrzeit, Tage ohne Datum und Tage im Planungsmodus lösen nichts aus.
