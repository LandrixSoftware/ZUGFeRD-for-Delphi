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
  maßgeblich, etwa bei vom Aufrufer typisiert angelegten Einträgen oder nach
  EXTENDED-Import. Ein typisierter Eintrag allein beweist nicht, dass sein
  `DueDate` ein Skontodatum ist.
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
- Sind `PaymentTermsType`, `DueDays` und `Percentage` gesetzt, erzeugt der Writer
  pro Staffel eine `#SKONTO#`- oder `#VERZUG#`-Zeile. Ein gesetzter `BaseAmount`
  ergänzt `BASISBETRAG`; der Wert null wird wie bei `Percentage` nicht ausgelassen.
  Die gemeinsame Formatierung mit XRechnung verwendet einen Dezimalpunkt und
  zwei Nachkommastellen. Fehlende Pflichtfelder einer Codierung werden nicht erfunden.
- Der Aufrufer legt eine Staffel ausschließlich in den typisierten Feldern ab;
  `Description` enthält ergänzenden Freitext, keine zweite Kopie dieser Staffel.
  Ein reiner Beschreibungseintrag bleibt erlaubt und wird nicht vom Writer interpretiert.
- XRechnung verwendet denselben Staffelformatierer, ersetzt aber weiterhin `#`
  im Freitext durch Leerzeichen und beendet die ausgegebenen Zeilen mit CRLF.
- EXTENDED verwendet seine strukturierten Skonto-/Verzugsunterelemente statt
  codierter Textzeilen. Der UBL-Writer wird durch diese CII-Änderung nicht angepasst.

`TestPaymentTermsWriterNetDueDate`, `TestPaymentTermsWriterWithoutNetDueDate`
und `TestComfortPaymentTermsContent` prüfen das Writer-XML direkt: Reihenfolge,
Nullprozent-Skonto, fehlendes Nettoziel, Textzusammenführung, XML-Sonderzeichen,
Mandatsreferenz, leere Angaben und unveränderte Eingabeobjekte.

## Reader-Vertrag COMFORT und XRechnung

Bei ausdrücklich codierten `#SKONTO#TAGE=...#PROZENT=...#`-Zeilen erzeugt der
CII-Reader je Staffel einen typisierten Skonto-Eintrag mit `DueDays`, `Percentage`
und dem gegebenenfalls angegebenen `BaseAmount`. `DueDate` und `Description`
dieser Einträge bleiben leer. Ein Prozentsatz von null bleibt eine Skontostaffel.

Nach den Staffeln folgt ein separater, untypisierter Eintrag mit BT-9 (Fälligkeitsdatum)
und ausschließlich dem nicht ausgewerteten Freitext aus BT-20 (Zahlungsbedingungen).
Die als Staffeln eingelesenen Zeilen stehen nicht nochmals in `Description`.
Die verbleibenden Textzeilen werden wie im vorhandenen Staffelparser getrimmt
und mit CRLF verbunden. Weder die ursprüngliche Reihenfolge von Freitext und
Staffeln noch deren ursprüngliche Zahlenformatierung wird als Rohtext gespeichert.
Bei fehlendem BT-9 (Fälligkeitsdatum) bleibt `DueDate` leer. Der untypisierte Eintrag
wird auch dann angelegt, wenn er weder Datum noch Freitext enthält. Der Reader
berechnet weder eine Nettofälligkeit noch ein Skontodatum.

Nur ausdrücklich codierte Staffelzeilen werden ausgewertet; beliebige Freitexte
und andere mit `#` beginnende Zeilen bleiben Text. Der gemeinsame Parser erkennt
auch ausdrücklich codierte `#VERZUG#TAGE=...#PROZENT=...#`-Zeilen. Strukturierte
EXTENDED-Unterelemente werden in diesen beiden Profilen nicht mit den Staffeln vermischt.
Blöcke ohne ausgewertete Staffelzeilen werden wie gewöhnliche Zahlungsbedingungen
eingelesen; ihr Text wird nicht automatisch in Konditionen umgedeutet.

COMFORT und XRechnung erzeugen die codierten Staffelzeilen beim Schreiben aus
dem Modell neu. Änderungen an `DueDays`, `Percentage` oder `BaseAmount` erscheinen
deshalb unmittelbar in der Ausgabe. Bei Konvertierung nach EXTENDED werden die
Staffeln ausschließlich als strukturierte XML-Unterelemente geschrieben.
Der Freitext bleibt separat, ohne verstümmelte oder veraltete Staffelkopien.

Die öffentlichen Typen und Signaturen bleiben gleich; der Listenvertrag ist
beobachtbar: Für beide Profile stehen zuerst die typisierten Staffeln in ihrer
Reihenfolge und danach der untypisierte Eintrag. Aufrufer lesen die Nettofälligkeit
an diesem Eintrag, nicht an der ersten Staffel. Sie dürfen `Description` nicht als
Rohkopie der gesamten XML-Zahlungsbedingungen behandeln.

## Beispiel und EXTENDED-Abgrenzung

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

COMFORT und XRechnung liefern für diesen Block eine Staffel mit
`PaymentTermsType = Skonto`, `DueDays = 34`, `Percentage = 2`, `BaseAmount = 70.54`
und leerem `DueDate`. Der nachfolgende untypisierte Eintrag trägt
`DueDate = 30.12.2026`. Beide Beschreibungen bleiben hier leer. `MaturityDate`
wird nicht aus BT-2 (Rechnungsdatum) plus 34 Tagen berechnet.

Die Varianten im selben Test belegen:

- Bei zwei Skontostaffeln trägt ein dritter, untypisierter Eintrag das gemeinsame
  BT-9 (Fälligkeitsdatum). Beide Staffeln bleiben ohne `DueDate`.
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
blockbezogene Zuordnung bleibt für EXTENDED erhalten; COMFORT und XRechnung
verwenden die oben beschriebene Trennung.
Die bestehenden Tests für separate Netto-Blöcke und gleichprozentige Staffeln mit
verschiedenen Tageszahlen prüfen diese EXTENDED-Fälle zusätzlich.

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
  prüfen Modellwerte, getrennten Freitext, neu erzeugte Staffelzeilen und XML-Kardinalitäten direkt.
  Die reduzierte XML-Hülle ist eine Parser-Fixture, keine schematisch und fachlich
  validierte Gesamtrechnung.
- `TestPaymentTermsProfileConversion`: COMFORT und XRechnung jeweils nach COMFORT,
  XRechnung und EXTENDED, mit und ohne BT-9 (Fälligkeitsdatum). Zwei Skontostaffeln
  einschließlich Nullprozent-Skonto sowie eine Verzugsstaffel werden geprüft.
  Geänderte Tageszahl, Prozentsatz und Basisbetrag müssen ausschließlich aus dem
  Modell geschrieben werden, ohne Resttext oder doppelte Zeilen. Die Ausgabe wird
  direkt geprüft, erneut eingelesen und auf stabile erneute Serialisierung geprüft.

Win64/Debug, Delphi 11 und Delphi 13: jeweils 559 von 559 Tests erfolgreich,
keine Fehler und keine übersprungenen Tests.
Quellkodierungs- und Count-Assertion-Prüfung: jeweils 101 Dateien ohne Befund.
Die Gegenprobe ohne die Korrektur zur strukturierten Ausgabe und vereinheitlichten
Reader-Belegung scheitert unter Delphi 13 in allen sechs Konvertierungsfällen;
die übrigen 215 Tests der Fixture bestehen. Die korrigierten Gesamtläufe enthalten
auch alle 221 Tests dieser Fixture. Text und Datum werden direkt im XML geprüft,
nicht allein durch Roundtrips.
