# Zahlungsziele in CII und UBL

## Writer-Vertrag

`TZUGFeRDInvoiceDescriptor23CIIWriter` schreibt für das Profil `XRechnung` genau
einen Zahlungsbedingungsblock. Für dessen `DueDateDateTime`, BT-9 (Fälligkeitsdatum), gilt:

- Das erste datierte Zahlungsziel ohne `PaymentTermsType` hat Vorrang. Ein leerer
  Typ bezeichnet im vorhandenen Modell eine normale Zahlungsbedingung, während
  `Skonto` und `Verzug` ausdrücklich typisiert sind.
- Die Position dieses Nettoziels in `PaymentTermsList` ist gegenüber Skonto- und
  Verzugsbedingungen unerheblich. Bei mehreren datierten Nettozielen bleibt ihre
  Listenreihenfolge maßgeblich; der Writer sortiert keine Zahlungspläne.
- Ohne datiertes Nettoziel bleibt das erste ausdrücklich gesetzte `DueDate`
  maßgeblich. Das erhält auch den Vertrag mit dem bestehenden Reader, der das
  gemeinsame BT-9 (Fälligkeitsdatum) bei XRechnung an einem Skonto-Eintrag ablegt. Ein typisierter Eintrag allein
  beweist deshalb nicht, dass sein `DueDate` ein Skontodatum ist.
- Fehlt jedes `DueDate`, wird BT-9 (Fälligkeitsdatum) ausgelassen. Weder Rechnungsdatum plus
  `DueDays` noch `MaturityDate` dienen als Ersatzdatum.
- `Percentage = 0` macht einen typisierten Skonto-Eintrag nicht zum Nettoziel.
- EXTENDED behält die einzelnen Zahlungsbedingungsblöcke einschließlich ihrer
  jeweiligen `DueDate`- und strukturierten `MaturityDate`-Angaben. Ältere
  Writer-Versionen werden durch diese Auswahl nicht geändert.
- Der UBL-Writer wählt `cbc:DueDate`, BT-9 (Fälligkeitsdatum), nach derselben Regel: erst das
  datierte Nettoziel, sonst das erste explizite `DueDate`.

Fachliche Grundlage: Die [Spezifikation XRechnung 3.0.2, Abschnitt 11.1,
BT-9 (Fälligkeitsdatum) und BT-20 (Zahlungsbedingungen)](https://xeinkauf.de/app/uploads/2024/07/302-XRechnung-2024-06-20.pdf)
definiert BT-9 (Fälligkeitsdatum) als Nettofälligkeit, bei Teilzahlungen als ersten Zahlungstermin.
Skontostaffeln werden separat in BT-20 (Zahlungsbedingungen) beschrieben. BR-CO-25 verlangt bei positivem
Zahlbetrag BT-9 (Fälligkeitsdatum) oder BT-20 (Zahlungsbedingungen), nicht grundsätzlich beide Angaben.

## CII-Comfort / EN16931

Der CII-Writer schreibt für `Comfort` höchstens einen `SpecifiedTradePaymentTerms`-
Block mit höchstens einer `Description`. Grundlage sind CII-SR-452 und CII-SR-453
der [offiziellen EN16931-Prüfregeln](https://github.com/ConnectingEurope/eInvoicing-EN16931/blob/master/cii/schematron/CII/EN16931-CII-syntax.sch).
Das Factur-X-1.09.2-Schema begrenzt den Block ebenfalls auf `0..1`, während
EXTENDED mehrere Blöcke zulässt.

- Nicht leere Beschreibungen werden in Listenreihenfolge mit Zeilenumbrüchen
  verbunden. Ihre Inhalte einschließlich `#` bleiben erhalten; reine
  Leerraumtexte werden ausgelassen.
- BT-9 (Fälligkeitsdatum) folgt derselben Datumsauswahl wie CII-XRechnung und UBL: erstes datiertes
  Nettoziel, andernfalls erstes explizites `DueDate`. Weder `DueDays` noch
  `MaturityDate` erzeugen ein Ersatzdatum. Bei mehreren Nettozielen gilt die
  Listenreihenfolge, keine automatische Sortierung.
- Die Mandatsreferenz wird einmal ausgegeben, auch ohne Zahlungsbedingungsliste.
  Ohne Beschreibung, Datum und Mandatsreferenz entsteht kein leerer Block.
- Die Liste und ihre Objekte werden beim Schreiben nicht verändert.
- Strukturierte Skonto-/Verzugsfelder bleiben im Modell erhalten, werden im
  Comfort-XML aber nicht ausgegeben und nicht automatisch in Text übersetzt.
  Der Aufrufer muss solche Bedingungen in `Description` beschreiben. Insbesondere
  erzeugt Comfort keine zusätzlichen `#SKONTO#`- oder `#VERZUG#`-Zeilen.
- EXTENDED, die XRechnungs-Codierung, der UBL-Writer und die Reader bleiben
  unabhängig von dieser Zusammenführung.

`TestPaymentTermsWriterNetDueDate`, `TestPaymentTermsWriterWithoutNetDueDate`
und `TestComfortPaymentTermsContent` prüfen das Writer-XML direkt: Reihenfolge,
Nullprozent-Skonto, fehlendes Nettoziel, Textzusammenführung, XML-Sonderzeichen,
Mandatsreferenz, leere Angaben und unveränderte Eingabeobjekte.

## Reader-Vertrag COMFORT

Bei ausdrücklich codierten `#SKONTO#TAGE=...#PROZENT=...#`-Zeilen erzeugt der
CII-Reader je Staffel einen typisierten Skonto-Eintrag mit `DueDays`, `Percentage`
und dem gegebenenfalls angegebenen `BaseAmount`. `DueDate` und `Description`
dieser Einträge bleiben leer. Ein Prozentsatz von null bleibt eine Skontostaffel.

Nach den Staffeln folgt ein separater, untypisierter Eintrag mit BT-9 (Fälligkeitsdatum)
und dem Originaltext aus BT-20 (Zahlungsbedingungen), einschließlich aller Skontozeilen,
Zeilenumbrüche und Leerzeichen. Fehlt BT-9 (Fälligkeitsdatum), bleibt `DueDate` leer;
der Eintrag bleibt als Träger von BT-20 (Zahlungsbedingungen) erhalten. Der Reader
berechnet weder eine Nettofälligkeit noch ein Skontodatum. Die XML-eigene
Normalisierung von Zeilenumbrüchen ist keine bytegenaue Erhaltung des XML-Quelltexts.

Nur ausdrücklich codierte Staffelzeilen werden ausgewertet; beliebige Freitexte
und andere mit `#` beginnende Zeilen bleiben Text. Der gemeinsame Parser erkennt
auch ausdrücklich codierte `#VERZUG#TAGE=...#PROZENT=...#`-Zeilen. Strukturierte
EXTENDED-Unterelemente werden in diesem COMFORT-Pfad nicht mit den Staffeln vermischt.

Bei dieser Reader-Belegung übernimmt der COMFORT-Writer den Originaltext aus dem
untypisierten Eintrag. Deshalb erscheinen BT-9 (Fälligkeitsdatum) und BT-20 (Zahlungsbedingungen)
beim erneuten Schreiben jeweils höchstens einmal. Erneutes Lesen erzeugt dieselben
Staffeln und denselben untypisierten Eintrag, keine zusätzlichen Kopien.
Aufrufer finden die Nettofälligkeit am untypisierten Eintrag, nicht an der ersten Staffel.

## Reader-Vertrag XRechnung und EXTENDED

`TestPaymentTermsReaderSharedDueDateContract` verwendet fest vorgegebenes XML,
das nicht vom Writer erzeugt wird. Die wesentlichen Eingabewerte sind:

```xml
<ram:IssueDateTime>
  <udt:DateTimeString format="102">20261110</udt:DateTimeString>
</ram:IssueDateTime>
<!-- Im ApplicableHeaderTradeSettlement: -->
<ram:SpecifiedTradePaymentTerms>
  <ram:Description>#SKONTO#TAGE=34#PROZENT=2.00#BASISBETRAG=70.54#
</ram:Description>
  <ram:DueDateDateTime>
    <udt:DateTimeString format="102">20261230</udt:DateTimeString>
  </ram:DueDateDateTime>
</ram:SpecifiedTradePaymentTerms>
```

Der aktuelle Reader liefert einen Eintrag mit `PaymentTermsType = Skonto`,
`DueDays = 34`, `Percentage = 2`, `BaseAmount = 70.54` und
`DueDate = 30.12.2026`. `MaturityDate` bleibt leer. Er erzeugt keinen Netto-Eintrag
und berechnet nicht den 14.12.2026 aus BT-2 (Rechnungsdatum) plus 34 Tagen.

Die Varianten im selben Test belegen:

- Bei zwei Skontostaffeln erhält ausschließlich die erste das gemeinsame BT-9 (Fälligkeitsdatum).
  Die zweite behält ihre eigene Tageszahl und ihren Prozentsatz, ohne `DueDate`.
- `PROZENT=0.00` bleibt eine ausdrücklich typisierte Skontostaffel mit vorhandenem
  Prozentwert null. Das ist keine gesicherte Kennzeichnung eines Nettoziels.
- Bei EXTENDED mit passendem strukturiertem Skontoblock bleiben
  `BasisDateTime = 14.12.2026` als `MaturityDate` und `ActualDiscountAmount = 1.41`
  erhalten, unabhängig vom übergeordneten `DueDate = 30.12.2026`.

`TryReadXRechnungPaymentTerms` wird nicht nach Profil begrenzt aufgerufen: Sobald
ein Zahlungsblock `#SKONTO#` oder `#VERZUG#` enthält, verarbeitet die Funktion alle
Zahlungsblöcke. Blöcke ohne solche Zeilen werden über `ReadStructuredPaymentTerm`
eingelesen. Strukturierte Zusatzangaben werden durch `MergeStructuredPaymentTerm`
anhand von Typ sowie gegebenenfalls Prozentsatz und Tageszahl zugeordnet. Diese
blockbezogene Zuordnung gilt unverändert für XRechnung und EXTENDED; COMFORT
verwendet die oben beschriebene Trennung.
Die bestehenden Tests für separate Netto-Blöcke und gleichprozentige Staffeln mit
verschiedenen Tageszahlen prüfen diese EXTENDED-Fälle zusätzlich.

## Korrekturempfehlung für einen separaten Reader-Auftrag

Für CII-XRechnung ist ein eigener, untypisierter Netto-Eintrag mit dem ausdrücklich
gelesenen BT-9 (Fälligkeitsdatum) fachlich eindeutiger als dessen Zuordnung zur ersten Skontostaffel.
Die Skontoeinträge sollten ihre typisierten Konditionen behalten, ohne das gemeinsame
Netto-Datum als eigenes Fälligkeitsdatum zu tragen. Ohne BT-9 (Fälligkeitsdatum) darf kein Netto-Datum
erfunden werden. Die automatische Berechnung einer Skontofälligkeit aus BT-2 (Rechnungsdatum) und
`TAGE` ist eine separate fachliche Entscheidung, nicht Teil dieser Trennung.

Das wäre jedoch eine beobachtbare Vertragsänderung, keine transparente Korrektur:
Listenanzahl und gegebenenfalls Indizes ändern sich; Aufrufer, die BT-9 (Fälligkeitsdatum) bisher vom
ersten Skonto-Eintrag lesen, müssten den untypisierten Netto-Eintrag auswählen.
Vor einer Freigabe müssen Eintragsreihenfolge, Zuordnung des Freitextes und die
Umstellung der bisherigen Vertrags-Tests ausdrücklich festgelegt werden.
Das gemeinsame Datum sollte nicht zusätzlich an jeder Skontostaffel dupliziert werden.

Die Umstellung muss profilbezogen erfolgen. Eine pauschale Aufteilung sämtlicher
Blöcke mit `#SKONTO#` würde auch EXTENDED betreffen und könnte dort blockbezogene
Fälligkeiten, Teilzahlungen sowie BG-X-44/BG-X-45 falsch zuordnen. Die strukturierte
EXTENDED-Semantik und das Matching nach Typ, Prozentsatz und Tageszahl müssen
erhalten bleiben. Insbesondere darf eine Nullprozent-Staffel nicht stillschweigend
in ein Nettoziel umgedeutet werden.

Diese Empfehlung für XRechnung ist nicht im Reader umgesetzt. Die Charakterisierungstests
dokumentieren dessen aktuellen Vertrag, nicht den gewünschten Folgevertrag.

## Prüfumfang

- `TestPaymentTermsWriterNetDueDate`: direkte XML-Assertions für Skonto vor Netto,
  Netto vor Skonto, Nullprozent-Skonto sowie beide Reihenfolgen in EXTENDED.
- `TestPaymentTermsWriterWithoutNetDueDate`: erstes explizites Datum ohne datiertes
  Nettoziel und Auslassung bei fehlenden Datumsangaben trotz `DueDays`/`MaturityDate`.
- `TestPaymentTermsReaderSharedDueDateContract`: vier unabhängig definierte
  Reader-Eingaben. Die reduzierte XML-Hülle ist eine Parser-Fixture, kein Nachweis
  einer fachlich und schematisch gültigen Gesamtrechnung.
- `TestPaymentTermsNetDueDateIsBT9` (UBL): Skonto vor Netto, Netto vor Skonto und
  nur typisierte Einträge; genau ein `cbc:DueDate`.
- `TestComfortPaymentTermsReaderRoundtrip`: unabhängige XML-Eingaben mit einer
  oder mehreren Staffeln, optionalem Basisbetrag, fehlender Nettofälligkeit,
  Nullprozent-Skonto sowie nicht interpretierten Freitexten. Zwei Lese-Schreib-Zyklen
  prüfen Modellwerte, die unveränderte Textausgabe und die XML-Kardinalitäten direkt.
  Die reduzierte XML-Hülle ist eine Parser-Fixture, keine schematisch und fachlich
  validierte Gesamtrechnung.

Win64/Debug, Delphi 11 und Delphi 13: jeweils 553 von 553 Tests erfolgreich,
keine Fehler und keine übersprungenen Tests.
Quellkodierungs- und Count-Assertion-Prüfung: jeweils 101 Dateien ohne Befund.
Die Gegenprobe mit unverändertem Reader scheitert unter Delphi 13 in allen acht
neuen COMFORT-Fällen; die übrigen 207 Tests der Fixture bestehen. Mit der Korrektur
bestehen alle 215 Tests dieser Fixture sowie beide Gesamtläufe. Text und Datum
werden direkt im XML geprüft, nicht allein durch Roundtrips.
