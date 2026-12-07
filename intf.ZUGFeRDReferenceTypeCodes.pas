{* Licensed to the Apache Software Foundation (ASF) under one
 * or more contributor license agreements.  See the NOTICE file
 * distributed with this work for additional information
 * regarding copyright ownership.  The ASF licenses this file
 * to you under the Apache License, Version 2.0 (the
 * "License"); you may not use this file except in compliance
 * with the License.  You may obtain a copy of the License at
 *
 *   http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing,
 * software distributed under the License is distributed on an
 * "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
 * KIND, either express or implied.  See the License for the
 * specific language governing permissions and limitations
 * under the License.}

unit intf.ZUGFeRDReferenceTypeCodes;

interface

uses
  System.SysUtils,
  intf.ZUGFeRDHelper;

type
  /// <summary>
  /// Sources:
  /// https://service.unece.org/trade/untdid/d21a/tred/tred1153.htm
  /// and
  /// https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:untdid.1153_3#version
  /// </summary>
  TZUGFeRDReferenceTypeCodes = (
    {.DefinitionStart}
    // automatically converted by PSC#ToDelphiDefinition

    /// <summary>
    /// Auftragsbestätigungsnummer
    /// </summary>
    AAA,

    /// <summary>
    /// Proforma-Rechnung
    /// </summary>
    AAB,

    /// <summary>
    /// Angebotsnummer
    /// </summary>
    AAG,

    /// <summary>
    /// Lieferauftragsnummer
    /// </summary>
    AAJ,

    /// <summary>
    /// Zeichnungsnummer
    /// </summary>
    AAL,

    /// <summary>
    /// Frachtbriefnummer
    /// </summary>
    AAM,

    /// <summary>
    /// Transportdokumenten-Nummer
    ///
    /// Referenz zu einem Transportdokument, vergeben vom Frachtführer oder seinem Agenten. (z.B.
    /// Paketdienst-Zustell-Nr.)
    /// </summary>
    AAS,

    /// <summary>
    /// Declarant's Customs identity number
    ///
    /// Reference to the party whose posted bond or security is
    /// being declared in order to accept responsibility for a
    /// goods declaration and the applicable duties and taxes.
    /// </summary>
    ABP,

    /// <summary>
    /// Zollerklärungsnummer
    /// </summary>
    ABT,

    /// <summary>
    /// Vehicle licence number
    ///
    /// Number of the licence issued for a vehicle by an agency of government.
    /// </summary>
    ABZ,

    /// <summary>
    /// Projektspezifikationsnummer
    /// </summary>
    AER,

    /// <summary>
    /// Reklamationsummer
    /// </summary>
    AGG,

    /// <summary>
    /// Vereinbarungs-Nummer
    /// </summary>
    AJS,

    /// <summary>
    /// Vehicle Identification Number (VIN)
    ///
    /// The identification number which uniquely distinguishes one vehicle from another through the lifespan of the vehicle.
    /// </summary>
    AKG,

    /// <summary>
    /// Nummer einer Rücksendungsanzeige
    ///
    /// Referenznummer für eine Rücksendungsanzeige. (z.B. Retourennummer)
    /// </summary>
    ALQ,

    /// <summary>
    /// Wareneingangsmeldung-Nummer
    /// </summary>
    ALO,

    /// <summary>
    /// Bestandsberichtnr. Bei Inventurdifferenzen in Berechnung
    /// </summary>
    API,

    /// <summary>
    /// Referenznummer zum Abliefernachweis
    /// </summary>
    ASI,

    /// <summary>
    /// Inkasso-Referenz
    /// </summary>
    AUD,

    /// <summary>
    /// Net area supplier reference
    /// A reference identifying a supplier within a net area.
    /// </summary>
    AUT,

    /// <summary>
    /// Ursprungsbelegnummer
    /// </summary>
    AWR,

    /// <summary>
    /// Aktueller Anfangszählerstand
    /// (z.B. Kilometerstand eines Fahrzeugs)
    /// </summary>
    BA,

    /// <summary>
    /// Rahmenauftragsnummer
    /// </summary>
    BO,

    /// <summary>
    /// Chargennummer / Losnummer
    /// </summary>
    BT,

    /// <summary>
    /// Vertragsnummer (Käufer)
    ///
    /// Referenznummer vergeben vom Käufer für einen Vertrag (z.B. Abkommennummer)
    /// </summary>
    BC,

    /// <summary>
    /// Gutschrift
    /// </summary>
    CD,

    /// <summary>
    /// Belastunganzeige
    /// </summary>
    DL,

    /// <summary>
    /// Lieferscheinnummer
    ///
    ///  Delivery note number
    /// </summary>
    DQ,

    /// <summary>
    /// Invoice document identifier
    /// [1334]
    /// Reference number to identify an invoice.
    /// </summary>
    IV,

    /// <summary>
    /// Zählernummer
    ///
    /// z.B. Zählpunktbezeichnung
    /// </summary>
    MG,

    /// <summary>
    /// Vorherige Rechnungsnummer
    /// </summary>
    OI,

    /// <summary>
    /// Order document identifier, buyer assigned
    /// [1022] 
    /// Identifier assigned by the buyer to an order.
    /// </summary>
    ON,

    /// <summary>
    /// Preisliste
    /// </summary>
    PL,

    /// <summary>
    /// Packlistennummer
    /// </summary>
    PK,

    /// <summary>
    /// Bestellantwort
    /// </summary>
    POR,

    /// <summary>
    /// Bestelländerung
    /// </summary>
    PP,

    /// <summary>
    /// Seriennummer
    /// </summary>
    SE,

    /// <summary>
    /// Transportauftragsnummer
    /// </summary>
    TIN,

    /// <summary>
    /// Auftragsnummer (Lieferant)
    /// </summary>
    VN,


    /// <summary>
    /// Unknown value
    /// </summary>
    Unknown
    {.DefinitionEnd}
  );

implementation

procedure Map (EnumValue: TZUGFeRDReferenceTypeCodes; StringValue: string); inline;
begin
  TEnumExtensions<TZUGFeRDReferenceTypeCodes>.RegisterMapping(EnumValue, StringValue)
end;

procedure InitMapping;
begin
  {.MapStart}
  // Mapping generated by PSDelphiDefinitionMapper
  Map(AAA,     'AAA');
  Map(AAB,     'AAB');
  Map(AAG,     'AAG');
  Map(AAJ,     'AAJ');
  Map(AAL,     'AAL');
  Map(AAM,     'AAM');
  Map(AAS,     'AAS');
  Map(ABP,     'ABP');
  Map(ABT,     'ABT');
  Map(ABZ,     'ABZ');
  Map(AER,     'AER');
  Map(AGG,     'AGG');
  Map(AJS,     'AJS');
  Map(AKG,     'AKG');
  Map(ALQ,     'ALQ');
  Map(ALO,     'ALO');
  Map(API,     'API');
  Map(ASI,     'ASI');
  Map(AUD,     'AUD');
  Map(AUT,     'AUT');
  Map(AWR,     'AWR');
  Map(BA,      'BA');
  Map(BO,      'BO');
  Map(BT,      'BT');
  Map(BC,      'BC');
  Map(CD,      'CD');
  Map(DL,      'DL');
  Map(DQ,      'DQ');
  Map(IV,      'IV');
  Map(MG,      'MG');
  Map(OI,      'OI');
  Map(ON,      'ON');
  Map(PL,      'PL');
  Map(PK,      'PK');
  Map(POR,     'POR');
  Map(PP,      'PP');
  Map(SE,      'SE');
  Map(TIN,     'TIN');
  Map(VN,      'VN');
  Map(Unknown, 'Unknown');
{.MapEnd}
end;

Initialization
  InitMapping;
end.
