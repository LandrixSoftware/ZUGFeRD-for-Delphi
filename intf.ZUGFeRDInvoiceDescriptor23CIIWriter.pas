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

unit intf.ZUGFeRDInvoiceDescriptor23CIIWriter;

interface

uses
  System.SysUtils,System.Classes,System.StrUtils,System.Generics.Collections,
  System.Math
  ,intf.ZUGFeRDInvoiceDescriptor
  ,intf.ZUGFeRDInvoiceTypes
  ,intf.ZUGFeRDProfileAwareXmlTextWriter
  ,intf.ZUGFeRDIInvoiceDescriptorwriter
  ,intf.ZUGFeRDProfile
  ,intf.ZUGFeRDExceptions
  ,intf.ZUGFeRDHelper
  ,intf.ZUGFeRDCurrencyCodes
  ,intf.ZUGFeRDVersion
  ,intf.ZUGFeRDNote
  ,intf.ZUGFeRDContentCodes
  ,intf.ZUGFeRDSubjectCodes
  ,intf.ZUGFeRDContact
  ,intf.ZUGFeRDParty
  ,intf.ZUGFeRDTaxRegistration
  ,intf.ZUGFeRDGlobalIDSchemeIdentifiers
  ,intf.ZUGFeRDCountryCodes
  ,intf.ZUGFeRDTaxRegistrationSchemeID
  ,intf.ZUGFeRDTax
  ,intf.ZUGFeRDAdvancePayment
  ,intf.ZUGFeRDTaxTypes
  ,intf.ZUGFeRDTaxCategoryCodes
  ,intf.ZUGFeRDDateTypeCodes
  ,intf.ZUGFeRDTradeLineItem
  ,intf.ZUGFeRDAdditionalReferencedDocument
  ,intf.ZUGFeRDAdditionalReferencedDocumentTypeCodes
  ,intf.ZUGFeRDReferenceTypeCodes
  ,intf.ZUGFeRDPaymentMeansTypeCodes
  ,intf.ZUGFeRDBankAccount
  ,intf.ZUGFeRDTradeAllowanceCharge
  ,intf.ZUGFeRDPaymentTerms
  ,intf.ZUGFeRDServiceCharge
  ,intf.ZUGFeRDQuantityCodes
  ,intf.ZUGFeRDLegalOrganization
  ,intf.ZUGFeRDPartyTypes
  ,intf.ZUGFeRDElectronicAddress
  ,intf.ZUGFeRDElectronicAddressSchemeIdentifiers
  ,intf.ZUGFeRDTaxExemptionReasonCodes
  ,intf.ZUGFeRDApplicableProductCharacteristic
  ,intf.ZUGFeRDReceivableSpecifiedTradeAccountingAccount
  ,intf.ZUGFeRDAccountingAccountTypeCodes
  ,intf.ZUGFeRDMimeTypeMapper
  ,intf.ZUGFeRDFormats
  ,intf.ZUGFeRDDesignatedProductClassification
  ,intf.ZUGFeRDDesignatedProductClassificationClassCodes
  ,intf.ZUGFeRDIncludedReferencedProduct
  ,intf.ZUGFeRDInvoiceReferencedDocument
  ,intf.ZUGFeRDTransportmodeCodes
  ,intf.ZUGFeRDChargeReasonCodes
  ,intf.ZUGFeRDAllowanceReasonCodes
  ,intf.ZUGFeRDInvoiceFormatOptions
  ,intf.ZUGFeRDInvoiceCommentConstants
  ,intf.ZUGFeRDLineStatusCodes
  ,intf.ZUGFeRDLineStatusReasonCodes
  ,intf.ZUGFeRDTradeDeliveryTermCodes
  ;

type
  TZUGFeRDInvoiceDescriptor23CIIWriter = class(TZUGFeRDIInvoiceDescriptorWriter)
  private
    Writer: TZUGFeRDProfileAwareXmlTextWriter;
    Descriptor: TZUGFeRDInvoiceDescriptor;
    procedure _writeDocumentLevelSpecifiedTradeAllowanceCharge(_writer: TZUGFeRDProfileAwareXmlTextWriter; tradeAllowanceCharge: TZUGFeRDAbstractTradeAllowanceCharge);
    procedure _writeOptionalAdaptiveValue (writer: TZUGFeRDProfileAwareXmlTextWriter; value: ZUGFeRDNullable<Currency>; numDecimals: Integer = 2;  maxnumDecimals: Integer = 4; profile : TZUGFeRDProfiles = TZUGFERDPROFILES_DEFAULT);
    procedure _writeOptionalAmount(_writer : TZUGFeRDProfileAwareXmlTextWriter; tagName : string; value : ZUGFeRDNullable<Currency>; numDecimals : Integer = 2; forceCurrency : Boolean = false; profile : TZUGFeRDProfiles = TZUGFERDPROFILES_DEFAULT);
    procedure _writeAmount(  _writer: TZUGFeRDProfileAwareXmlTextWriter; tagName: string; value: ZUGFeRDNullable<Currency>; defaultValue: Currency = 0; numDecimals: Integer = 2; forceCurrency: Boolean = false; profile : TZUGFeRDProfiles = TZUGFERDPROFILES_DEFAULT);
    procedure _writeOptionalAdaptiveAmount(_writer: TZUGFeRDProfileAwareXmlTextWriter; _tagName: string; _value: ZUGFeRDNullable<Currency>; _numDecimals: Integer = 2;_maxnumDecimals: Integer = 4; _forceCurrency: boolean = false; profile : TZUGFeRDProfiles = TZUGFERDPROFILES_DEFAULT);
    procedure _writeNotes(_writer : TZUGFeRDProfileAwareXmlTextWriter;notes : TObjectList<TZUGFeRDNote>; profile: TZUGFeRDProfiles);
    procedure _writeOptionalLegalOrganization(_writer : TZUGFeRDProfileAwareXmlTextWriter; legalOrganizationTag : String;legalOrganization : TZUGFeRDLegalOrganization; partyType : TZUGFeRDPartyTypes = TZUGFeRDPartyTypes.Unknown);
    procedure _writeOptionalParty(_writer: TZUGFeRDProfileAwareXmlTextWriter; partyType : TZUGFeRDPartyTypes; party : TZUGFeRDParty; profile: TZUGFeRDProfiles = TZUGFERDPROFILES_DEFAULT; contact : TZUGFeRDContact = nil; electronicAddress : TZUGFeRDElectronicAddress = nil; taxRegistrations : TObjectList<TZUGFeRDTaxRegistration> = nil);
    procedure _writeOptionalContact(_writer: TZUGFeRDProfileAwareXmlTextWriter; contactTag: String; contact: TZUGFeRDContact; profile: TZUGFeRDProfiles; partyType: TZUGFeRDPartyTypes);
    procedure _writeOptionalTaxes(_writer : TZUGFeRDProfileAwareXmlTextWriter; options: TZUGFeRDInvoiceFormatOptions);
    procedure _writeElementWithAttribute(_writer: TZUGFeRDProfileAwareXmlTextWriter; tagName, attributeName,attributeValue, nodeValue: String; profile: TZUGFeRDProfiles = TZUGFERDPROFILES_DEFAULT);
    procedure _writeElementWithAttributeWithPrefix(_writer: TZUGFeRDProfileAwareXmlTextWriter; tagName, attributeName,attributeValue, nodeValue: String; profile: TZUGFeRDProfiles = TZUGFERDPROFILES_DEFAULT);
    procedure _writeAdditionalReferencedDocument(_writer: TZUGFeRDProfileAwareXmlTextWriter; document :TZUGFeRDAdditionalReferencedDocument; profile: TZUGFeRDProfiles = TZUGFERDPROFILES_DEFAULT; parentElement: string = '');
    procedure _WriteItemLevelAppliedTradeAllowanceCharge(_writer: TZUGFeRDProfileAwareXmlTextWriter; tradeAllowanceCharge: TZUGFeRDAbstractTradeAllowanceCharge);
    procedure _WriteItemLevelSpecifiedTradeAllowanceCharge(_writer: TZUGFeRDProfileAwareXmlTextWriter; specifiedTradeAllowanceCharge: TZUGFeRDAbstractTradeAllowanceCharge);
    function GetNameSpaces: TDictionary<string, string>;
    procedure _validateAdvancePayments;
    procedure _validatePaymentTerms;
  public
    /// <summary>
    /// This function is implemented in class InvoiceDescriptor22Writer.
    /// </summary>
    function Validate(_descriptor: TZUGFeRDInvoiceDescriptor; _throwExceptions: Boolean = True): Boolean; override;
    /// <summary>
    /// Saves the given invoice to the given stream.
    /// Make sure that the stream is open and writeable. Otherwise, an IllegalStreamException will be thron.
    /// </summary>
    /// <param name="descriptor">The invoice object that should be saved</param>
    /// <param name="stream">The target stream for saving the invoice</param>
    /// <param name="format">Format of the target file</param>
    /// <param name="options">Optional `InvoiceFormatOptions` for custom formatting of invoice file</param>
    procedure Save (_descriptor: TZUGFeRDInvoiceDescriptor; _stream: TStream; _format : TZUGFeRDFormats = TZUGFeRDFormats.CII; options: TZUGFeRDInvoiceFormatOptions = Nil); override;
  end;

implementation

// COMFORT und XRechnung codieren BT-20 (Zahlungsbedingungen) aus derselben strukturierten Quelle.
// Ohne Typ, Tageszahl oder Prozentsatz wird keine unvollständige Staffelzeile erzeugt.
function FormatEncodedPaymentTerm(paymentTerm: TZUGFeRDPaymentTerms; allowPenalty: Boolean): string;
begin
  Result := '';
  if not allowPenalty and paymentTerm.PaymentTermsType.HasValue and (paymentTerm.PaymentTermsType.Value = TZUGFeRDPaymentTermsType.Verzug) then
    raise TZUGFeRDArgumentException.Create('BR-DE-18: XRechnung 3.0 does not support encoded penalty terms (#VERZUG#).');
  if not paymentTerm.PaymentTermsType.HasValue or not paymentTerm.DueDays.HasValue or not paymentTerm.Percentage.HasValue then
    Exit;
  var termName := 'SKONTO';
  if paymentTerm.PaymentTermsType.Value = TZUGFeRDPaymentTermsType.Verzug then
    termName := 'VERZUG';
  Result := Format('#%s#TAGE=%d#PROZENT=%.2f#',
    [termName, paymentTerm.DueDays.Value, paymentTerm.Percentage.Value], TFormatSettings.Invariant);
  if paymentTerm.BaseAmount.HasValue then
    Result := Result + Format('BASISBETRAG=%.2f#', [paymentTerm.BaseAmount.Value], TFormatSettings.Invariant);
  var parsedTerm: TZUGFeRDPaymentTerms;
  if not TryParseEncodedPaymentTerm(Result + #10, allowPenalty, parsedTerm) then
    raise TZUGFeRDArgumentException.Create('BR-DE-18: Invalid encoded payment term values.');
  try
    // Eine Formatierung auf zwei Stellen darf keine fachlichen Werte stillschweigend runden.
    if (parsedTerm.Percentage.Value <> paymentTerm.Percentage.Value) or
      (paymentTerm.BaseAmount.HasValue and (parsedTerm.BaseAmount.Value <> paymentTerm.BaseAmount.Value)) then
      raise TZUGFeRDArgumentException.Create('BR-DE-18: Percentage and base amount require at most two decimal places.');
  finally
    parsedTerm.Free;
  end;
end;

// Explizite #-Zeilen müssen BR-DE-18 erfüllen; ungültige Angaben nicht als scheinbaren Freitext kaschieren.
function FormatXRechnungPaymentText(const description: string): string;
begin
  Result := '';
  var lines := description.Split([#10]);
  for var lineIndex := 0 to High(lines) do
  begin
    var line := lines[lineIndex];
    if lineIndex < High(lines) then
      line := line + #10;
    if line.TrimLeft.StartsWith('#') then
    begin
      var parsedTerm: TZUGFeRDPaymentTerms;
      if not TryParseEncodedPaymentTerm(line, False, parsedTerm) then
        raise TZUGFeRDArgumentException.Create('BR-DE-18: Invalid or unsupported encoded payment terms in Description.');
      parsedTerm.Free;
      Result := Result + line;
    end
    else
      Result := Result + System.StrUtils.ReplaceText(line, '#', ' '); // make sure no # is present in free text
  end;
  Result := Trim(Result);
end;

{ TZUGFeRDInvoiceDescriptor23CIIWriter }

// Vor dem ersten Stream-Schreibzugriff prüfen; EXTENDED verwendet seine strukturierten XML-Felder.
procedure TZUGFeRDInvoiceDescriptor23CIIWriter._validatePaymentTerms;
begin
  if not (Descriptor.Profile in [TZUGFeRDProfile.Comfort, TZUGFeRDProfile.XRechnung]) then
    Exit;
  for var term in Descriptor.PaymentTermsList do
  begin
    FormatEncodedPaymentTerm(term, Descriptor.Profile <> TZUGFeRDProfile.XRechnung);
    if Descriptor.Profile = TZUGFeRDProfile.XRechnung then
      FormatXRechnungPaymentText(term.Description);
  end;
end;

function TZUGFeRDInvoiceDescriptor23CIIWriter.GetNameSpaces: TDictionary<string, string>;
begin
  Result := TDictionary<string, string>.Create;
  Result.Add('rsm', 'urn:un:unece:uncefact:data:standard:CrossIndustryInvoice:100');
  Result.Add('ram', 'urn:un:unece:uncefact:data:standard:ReusableAggregateBusinessInformationEntity:100');
  Result.Add('udt', 'urn:un:unece:uncefact:data:standard:UnqualifiedDataType:100');
  Result.Add('qdt', 'urn:un:unece:uncefact:data:standard:QualifiedDataType:100');
  Result.Add('a', 'urn:un:unece:uncefact:data:standard:QualifiedDataType:100');
  Result.Add('xs', 'http://www.w3.org/2001/XMLSchema');
end;

/// <summary>
/// Prüft die Pflichtangaben der nur im EXTENDED-Profil ausgegebenen Vorauszahlungen.
/// BT-X-293 ist nach FX-SCH-A-000952 Pflicht, auch wenn TradeTaxType im XSD 0..1 erlaubt.
/// </summary>
procedure TZUGFeRDInvoiceDescriptor23CIIWriter._validateAdvancePayments;
begin
  if Descriptor.Profile <> TZUGFeRDProfile.Extended then
    Exit;

  for var advancePayment: TZUGFeRDAdvancePayment in Descriptor.AdvancePayments do
  begin
    if not Assigned(advancePayment) then
      raise TZUGFeRDMissingDataException.Create('Advance payment entry must not be nil (BG-X-45).');
    if not advancePayment.PaidAmount.HasValue then
      raise TZUGFeRDMissingDataException.Create('Advance payment paid amount is required (BG-X-45).');

    if not Assigned(advancePayment.IncludedTradeTaxes) then
      raise TZUGFeRDMissingDataException.Create('At least one included trade tax is required for an advance payment (BG-X-45).');
    if advancePayment.IncludedTradeTaxes.Count = 0 then
      raise TZUGFeRDMissingDataException.Create('At least one included trade tax is required for an advance payment (BG-X-45).');

    for var includedTax: TZUGFeRDTax in advancePayment.IncludedTradeTaxes do
    begin
      if not Assigned(includedTax) then
        raise TZUGFeRDMissingDataException.Create('Advance payment tax type and category are required (BG-X-45).');
      if not includedTax.TaxAmount.HasValue then
        raise TZUGFeRDMissingDataException.Create('Advance payment tax amount is required (BT-X-293, BG-X-45).');
      if not includedTax.TypeCode.HasValue or not includedTax.CategoryCode.HasValue then
        raise TZUGFeRDMissingDataException.Create('Advance payment tax type and category are required (BG-X-45).');
    end;

    if Assigned(advancePayment.InvoiceSpecifiedReferencedDocument) and
      (Trim(advancePayment.InvoiceSpecifiedReferencedDocument.ID) = '') then
      raise TZUGFeRDMissingDataException.Create('Advance payment invoice reference ID is required when a reference is specified (BG-X-45).');
  end;
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter.Save (_descriptor: TZUGFeRDInvoiceDescriptor; _stream: TStream; _format : TZUGFeRDFormats = TZUGFeRDFormats.CII; options: TZUGFeRDInvoiceFormatOptions = Nil);
var
  streamPosition : Int64;
begin
  if (_stream = nil) then
    raise TZUGFeRDIllegalStreamException.Create('Cannot write to stream');

  // write data
  ValidateTaxAmounts(_descriptor, True);
  streamPosition := _stream.Position;

  Descriptor := _descriptor;
  _validateAdvancePayments;
  _validatePaymentTerms;
  var automaticallyCleanInvalidXmlCharacters: boolean := false;
  if options<>Nil then
    automaticallyCleanInvalidXmlCharacters:= TZUGFeRDInvoiceFormatOptions(options).AutomaticallyCleanInvalidCharacters;
  Writer := TZUGFeRDProfileAwareXmlTextWriter.Create(_stream,TEncoding.UTF8,Descriptor.Profile, automaticallyCleanInvalidXmlCharacters);
  Writer.SetNamespaces(GetNameSpaces); // Writer takes ownership of NameSpaces

  Writer.WriteStartDocument;
  WriteHeaderComments(Writer, options);

  //#region Kopfbereich
  Writer.WriteStartElement('rsm:CrossIndustryInvoice');
  Writer.WriteAttributeString('xmlns', 'a', '', 'urn:un:unece:uncefact:data:standard:QualifiedDataType:100');
  Writer.WriteAttributeString('xmlns', 'rsm', '', 'urn:un:unece:uncefact:data:standard:CrossIndustryInvoice:100');
  Writer.WriteAttributeString('xmlns', 'qdt', '', 'urn:un:unece:uncefact:data:standard:QualifiedDataType:100');
  Writer.WriteAttributeString('xmlns', 'ram', '', 'urn:un:unece:uncefact:data:standard:ReusableAggregateBusinessInformationEntity:100');
  Writer.WriteAttributeString('xmlns', 'xs', '', 'http://www.w3.org/2001/XMLSchema');
  Writer.WriteAttributeString('xmlns', 'udt', '', 'urn:un:unece:uncefact:data:standard:UnqualifiedDataType:100');
  //#endregion

  //#region ExchangedDocumentContext
  //Prozesssteuerung
  Writer.WriteStartElement('rsm:ExchangedDocumentContext');
  if (Descriptor.IsTest) then
  begin
    Writer.WriteStartElement('ram:TestIndicator', [TZUGFeRDProfile.Extended]);
    Writer.WriteElementString('udt:Indicator', ifthen(Descriptor.IsTest,'true','false'));
    Writer.WriteEndElement(); // !ram:TestIndicator
  end;

  if (Descriptor.BusinessProcess <> '') then
  begin
    Writer.WriteStartElement('ram:BusinessProcessSpecifiedDocumentContextParameter');
    Writer.WriteElementString('ram:ID', Descriptor.BusinessProcess);
    Writer.WriteEndElement(); // !ram:BusinessProcessSpecifiedDocumentContextParameter
  end;

  Writer.WriteStartElement('ram:GuidelineSpecifiedDocumentContextParameter');
  //Gruppierung der Anwendungsempfehlungsinformationen
  Writer.WriteElementString('ram:ID', TZUGFeRDProfileExtensions.EnumToString(Descriptor.Profile,TZUGFeRDVersion.Version23));
  Writer.WriteEndElement(); // !ram:GuidelineSpecifiedDocumentContextParameter
  Writer.WriteEndElement(); // !rsm:ExchangedDocumentContext
  //#endregion

  //#region ExchangedDocument
  //Gruppierung der Eigenschaften, die das gesamte Dokument betreffen.
  Writer.WriteStartElement('rsm:ExchangedDocument');
  Writer.WriteElementString('ram:ID', Descriptor.InvoiceNo); //Rechnungsnummer
  Writer.WriteOptionalElementString('ram:Name', Descriptor.Name, [TZUGFeRDProfile.Extended]); //Dokumentenart (Freitext), ISO 15000-5:2014, Anhang B
  Writer.WriteElementString('ram:TypeCode', TEnumExtensions<TZUGFeRDInvoiceType>.EnumToString(Descriptor.Type_));

  if Descriptor.InvoiceDate.HasValue then
  begin
      Writer.WriteStartElement('ram:IssueDateTime');
      Writer.WriteStartElement('udt:DateTimeString');
      Writer.WriteAttributeString('format', '102');
      Writer.WriteValue(_formatDate(Descriptor.InvoiceDate));
      Writer.WriteEndElement(); // !udt:DateTimeString
      Writer.WriteEndElement(); // !IssueDateTime
  end;

  // TODO: CopyIndicator                // BT-X-3, Kopiekennzeichen, Extended
  // TODO: LanguageID                  // BT-X-4, Sprachkennzeichen, Extended
  _writeNotes(Writer, Descriptor.Notes, ALL_PROFILES - [TZUGFeRDProfile.Minimum]); // BG-1, BT-X-5, BT-22, BT-21

  // TODO: EffectiveSpecifiedPeriod    // BT-X-6, Vertragliches Fälligkeitsdatum der Rechnung, Extended

  Writer.WriteEndElement(); // !rsm:ExchangedDocument
  //#endregion

  //#region SpecifiedSupplyChainTradeTransaction
  //Gruppierung der Informationen zum Geschäftsvorfall
  Writer.WriteStartElement('rsm:SupplyChainTradeTransaction');

  //#region  IncludedSupplyChainTradeLineItem
  for var tradeLineItem : TZUGFeRDTradeLineItem in Descriptor.TradeLineItems do
  begin
    WriteComment(Writer, options, TZUGFeRDInvoiceCommentConstants.IncludedSupplyChainTradeLineItemComment);
    Writer.WriteStartElement('ram:IncludedSupplyChainTradeLineItem');

    //#region AssociatedDocumentLineDocument
    //Gruppierung von allgemeinen Positionsangaben
    if (tradeLineItem.AssociatedDocument <> nil) then
    begin
      Writer.WriteStartElement('ram:AssociatedDocumentLineDocument', [TZUGFeRDProfile.Basic,TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung1,TZUGFeRDProfile.XRechnung]);
      // Kennung der Rechnungsposition, BT-126
      if tradeLineItem.AssociatedDocument.LineID<>'' then
        Writer.WriteElementString('ram:LineID', tradeLineItem.AssociatedDocument.LineID);
      // ID der übergeordneten Zeile, BT-X-304, Extended
      // It is necessary that Parent Line Id be written directly under LineId
      if tradeLineItem.AssociatedDocument.ParentLineID<>'' then
        Writer.WriteElementString('ram:ParentLineID', tradeLineItem.AssociatedDocument.ParentLineID);
      // Typ der Rechnungsposition (Code), BT-X-7, Extended
      if tradeLineItem.AssociatedDocument.LineStatusCode.HasValue then
        Writer.WriteOptionalElementString('ram:LineStatusCode', TEnumExtensions<TZUGFeRDLineStatusCodes>.EnumToString(tradeLineItem.AssociatedDocument.LineStatusCode));
      if tradeLineItem.AssociatedDocument.LineStatusReasonCode.HasValue then
        Writer.WriteOptionalElementString('ram:LineStatusReasonCode', TEnumExtensions<TZUGFeRDLineStatusReasonCodes>.EnumToString(tradeLineItem.AssociatedDocument.LineStatusReasonCode));
      _writeNotes(Writer, tradeLineItem.AssociatedDocument.Notes, ALL_PROFILES - [TZUGFeRDProfile.Minimum, TZUGFeRDProfile.BasicWL]);
      Writer.WriteEndElement(); // ram:AssociatedDocumentLineDocument(Basic|Comfort|Extended|XRechnung)
    end;
    //#endregion

    // TODO: IncludedNote            // BT-127, Detailinformationen zum Freitext zur Position, Basic+Comfort+Extended+XRechnung

    // handelt es sich um einen Kommentar?
    var isCommentItem : Boolean := false;
    if (tradeLineItem.AssociatedDocument <> nil)
    and (tradeLineItem.AssociatedDocument.Notes.Count > 0) and (tradeLineItem.BilledQuantity = 0) and (tradeLineItem.Description='') then
      isCommentItem := true;

    //#region SpecifiedTradeProduct
    //Eine Gruppe von betriebswirtschaftlichen Begriffen, die Informationen über die in Rechnung gestellten Waren und Dienstleistungen enthält
    Writer.WriteStartElement('ram:SpecifiedTradeProduct', [TZUGFeRDProfile.Basic,TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung1,TZUGFeRDProfile.XRechnung]);
    if (tradeLineItem.GlobalID <> nil) and tradeLineItem.GlobalID.SchemeID.HasValue and (tradeLineItem.GlobalID.ID<> '') then
      _writeElementWithAttribute(Writer, 'ram:GlobalID', 'schemeID', TEnumExtensions<TZUGFeRDGlobalIDSchemeIdentifiers>.EnumToString(tradeLineItem.GlobalID.SchemeID), tradeLineItem.GlobalID.ID, [TZUGFeRDProfile.Basic,TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung1,TZUGFeRDProfile.XRechnung]);

    Writer.WriteOptionalElementString('ram:SellerAssignedID', tradeLineItem.SellerAssignedID, PROFILE_COMFORT_EXTENDED_XRECHNUNG);
    Writer.WriteOptionalElementString('ram:BuyerAssignedID', tradeLineItem.BuyerAssignedID, PROFILE_COMFORT_EXTENDED_XRECHNUNG);
    Writer.WriteOptionalElementString('ram:IndustryAssignedID', tradeLineItem.IndustryAssignedID, [TZUGFeRDProfile.Extended]); // BT-X-532, Von der Industrie zugewiesene Produktkennung
    Writer.WriteOptionalElementString('ram:ModelID', tradeLineItem.ModelID, [TZUGFeRDProfile.Extended]); // BT-X-533, Modelkennung des Artikels

    // BT-153
    Writer.WriteOptionalElementString('ram:Name', tradeLineItem.Name, [TZUGFeRDProfile.Basic,TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended]);
    Writer.WriteOptionalElementString('ram:Name', ifthen(isCommentItem,'TEXT',tradeLineItem.Name), [TZUGFeRDProfile.XRechnung1,TZUGFeRDProfile.XRechnung]); // XRechnung erfordert einen Item-Namen (BR-25)

    Writer.WriteOptionalElementString('ram:Description', tradeLineItem.Description, PROFILE_COMFORT_EXTENDED_XRECHNUNG);

    // TODO: BatchID cardinality 0..n
    Writer.WriteOptionalElementString('ram:BatchID', tradeLineItem.BatchID, [TZUGFeRDProfile.Extended]); // BT-X-534, Kennung der Charge (des Loses) des Artikels
    Writer.WriteOptionalElementString('ram:BrandName', tradeLineItem.BrandName, [TZUGFeRDProfile.Extended]); // BT-X-535, Markenname des Artikels
    Writer.WriteOptionalElementString('ram:ModelName', tradeLineItem.ModelName, [TZUGFeRDProfile.Extended]); // BT-X-536, Modellbezeichnung des Artikels

    // BG-32, Artikelattribute
    for var productCharacteristic : TZUGFeRDApplicableProductCharacteristic in tradeLineItem.ApplicableProductCharacteristics do
    begin
      Writer.WriteStartElement('ram:ApplicableProductCharacteristic');
      // TODO: TypeCode        // BT-X-11, Art der Produkteigenschaft (Code), Extended
      Writer.WriteOptionalElementString('ram:Description', productCharacteristic.Description);
      // TODO: ValueMeasure    // BT-X-12, Wert der Produkteigenschaft (numerische Messgröße), mit unitCode, Extended
      Writer.WriteOptionalElementString('ram:Value', productCharacteristic.Value);  // BT-161
      Writer.WriteEndElement(); // !ram:ApplicableProductCharacteristic
    end;

    for var designatedProductClassification : TZUGFeRDDesignatedProductClassification in tradeLineItem.DesignedProductClassifications do
    begin
      if designatedProductClassification.ListId = Default(TZUGFeRDDesignatedProductClassificationClassCodes) then
        continue;
      Writer.WriteStartElement('ram:DesignatedProductClassification', PROFILE_COMFORT_EXTENDED_XRECHNUNG);
      Writer.WriteStartElement('ram:ClassCode');
      Writer.WriteAttributeString('listID', TEnumExtensions<TZUGFeRDDesignatedProductClassificationClassCodes>.EnumToString(designatedProductClassification.ListId));
      if designatedProductClassification.ListVersionID<>'' then
        Writer.WriteAttributeString('listVersionID', designatedProductClassification.ListVersionID);
      Writer.WriteValue(designatedProductClassification.ClassCode);
      Writer.WriteEndElement(); // !ram::ClassCode
      Writer.WriteOptionalElementString('ram:ClassName', designatedProductClassification.ClassName_);
      Writer.WriteEndElement(); // !ram:DesignatedProductClassification
    end;

    // TODO: IndividualTradeProductInstance, BG-X-84, Artikel (Handelsprodukt) Instanzen

    // BT-159, Detailinformationen zur Produktherkunft
    if tradeLineItem.OriginTradeCountry <> nil then
    begin
      Writer.WriteStartElement('ram:OriginTradeCountry', PROFILE_COMFORT_EXTENDED_XRECHNUNG);
      Writer.WriteElementString('ram:ID', TEnumExtensions<TZUGFeRDCountryCodes>.EnumToString(tradeLineItem.OriginTradeCountry));
      Writer.WriteEndElement(); // !ram:OriginTradeCountry
    end;

    if (Descriptor.Profile=TZUGFeRDProfile.Extended) then // BG-X-1
      for var includedItem : TZUGFeRDIncludedReferencedProduct in tradeLineItem.IncludedReferencedProducts do
      begin
        Writer.WriteStartElement('ram:IncludedReferencedProduct');
        if (includedItem.GlobalID <> nil) and includedItem.GlobalID.SchemeID.HasValue and (includedItem.GlobalID.ID <> '') then
          _writeElementWithAttribute(Writer, 'ram:GlobalID', 'schemeID', TEnumExtensions<TZUGFeRDGlobalIDSchemeIdentifiers>.EnumToString(includedItem.GlobalID.SchemeID), includedItem.GlobalID.ID);
        Writer.WriteOptionalElementString('ram:SellerAssignedID', includedItem.SellerAssignedID);
        Writer.WriteOptionalElementString('ram:BuyerAssignedID', includedItem.BuyerAssignedID);
        Writer.WriteOptionalElementString('ram:IndustryAssignedID', includedItem.IndustryAssignedID);
        Writer.WriteOptionalElementString('ram:Name', includedItem.Name); // BT-X-18
        Writer.WriteOptionalElementString('ram:Description', includedItem.Description);
        if includedItem.UnitQuantity.HasValue then
          _writeElementWithAttributeWithPrefix (Writer, 'ram:UnitQuantity', 'unitCode', TEnumExtensions<TZUGFeRDQuantityCodes>.EnumToString(includedItem.UnitCode), _formatDecimal(includedItem.UnitQuantity.Value, 4));
        Writer.WriteEndElement(); // !ram:IncludedReferencedProduct
      end;

    Writer.WriteEndElement(); // !ram:SpecifiedTradeProduct(Basic|Comfort|Extended|XRechnung)
    //#endregion
    //#region SpecifiedLineTradeAgreement (Basic, Comfort, Extended, XRechnung)
    //Eine Gruppe von betriebswirtschaftlichen Begriffen, die Informationen über den Preis für die in der betreffenden Rechnungsposition in Rechnung gestellten Waren und Dienstleistungen enthält

    if (descriptor.Profile in [TZUGFeRDProfile.Basic,TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung,TZUGFeRDProfile.XRechnung1]) then
    begin
      Writer.WriteStartElement('ram:SpecifiedLineTradeAgreement', [TZUGFeRDProfile.Basic,TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung,TZUGFeRDProfile.XRechnung1]);

      //#region BuyerOrderReferencedDocument (Comfort, Extended, XRechnung)
      //Detailangaben zur zugehörigen Bestellung
      if tradeLineItem.BuyerOrderReferencedDocument<>Nil then
      begin
        var hasLineID: Boolean := tradeLineItem.BuyerOrderReferencedDocument.LineId<>'';
        var hasIssuerAssignedID: Boolean := tradeLineItem.BuyerOrderReferencedDocument.ID<>'';
        var hasIssueDateTime: Boolean := tradeLineItem.BuyerOrderReferencedDocument.IssueDateTime<>Nil;
        if ((Descriptor.Profile<>TZUGFeRDProfile.Extended) and hasLineId)
        or ((Descriptor.Profile=TZUGFeRDProfile.Extended) and (hasLineId or hasIssuerAssignedId or hasIssueDateTime)) then
        begin
          Writer.WriteStartElement('ram:BuyerOrderReferencedDocument', PROFILE_COMFORT_EXTENDED_XRECHNUNG);

          //Bestellnummer
          Writer.WriteOptionalElementString('ram:IssuerAssignedID', tradeLineItem.BuyerOrderReferencedDocument.ID,[TZUGFeRDProfile.Extended]);

          //Referenz zur Bestellposition
          Writer.WriteOptionalElementString('ram:LineID', tradeLineItem.BuyerOrderReferencedDocument.LineID);

          if (tradeLineItem.BuyerOrderReferencedDocument.IssueDateTime.HasValue) then
          begin
            Writer.WriteStartElement('ram:FormattedIssueDateTime',[TZUGFeRDProfile.Extended]);
            Writer.WriteStartElement('qdt:DateTimeString');
            Writer.WriteAttributeString('format', '102');
            Writer.WriteValue(_formatDate(tradeLineItem.BuyerOrderReferencedDocument.IssueDateTime.Value));
            Writer.WriteEndElement(); // !qdt:DateTimeString
            Writer.WriteEndElement(); // !ram:FormattedIssueDateTime
          end;
          Writer.WriteEndElement(); // !ram:BuyerOrderReferencedDocument
        end;
      end;
      //#endregion

      //#region ContractReferencedDocument
      //Detailangaben zum zugehörigen Vertrag
      if (tradeLineItem.ContractReferencedDocument <> nil) then
      begin
        Writer.WriteStartElement('ram:ContractReferencedDocument', [TZUGFeRDProfile.Extended]);

        Writer.WriteOptionalElementString('ram:IssuerAssignedID', tradeLineItem.ContractReferencedDocument.ID);

        // reference to the contract position
        Writer.WriteOptionalElementString('ram:LineID', tradeLineItem.ContractReferencedDocument.LineID);

        if tradeLineItem.ContractReferencedDocument.IssueDateTime.HasValue then
        begin
          Writer.WriteStartElement('ram:FormattedIssueDateTime');
          Writer.WriteStartElement('qdt:DateTimeString');
          Writer.WriteAttributeString('format', '102');
          Writer.WriteValue(_formatDate(tradeLineItem.ContractReferencedDocument.IssueDateTime.Value));
          Writer.WriteEndElement(); // !udt:DateTimeString
          Writer.WriteEndElement(); // !ram:IssueDateTime
        end;
        Writer.WriteEndElement(); // !ram:ContractReferencedDocument(Extended)
      end;
      //#endregion

      //#region SellerOrderReferencedDocument (Extended)
      if (tradeLineItem.SellerOrderReferencedDocument <> nil) and
         (tradeLineItem.SellerOrderReferencedDocument.ID <> '') then
      begin
        Writer.WriteStartElement('ram:SellerOrderReferencedDocument', [TZUGFeRDProfile.Extended]);
        Writer.WriteOptionalElementString('ram:IssuerAssignedID', tradeLineItem.SellerOrderReferencedDocument.ID);

        if (tradeLineItem.SellerOrderReferencedDocument.IssueDateTime.HasValue) then
        begin
          Writer.WriteStartElement('ram:FormattedIssueDateTime',[TZUGFeRDProfile.Extended]);
          Writer.WriteStartElement('qdt:DateTimeString');
          Writer.WriteAttributeString('format', '102');
          Writer.WriteValue(_formatDate(tradeLineItem.SellerOrderReferencedDocument.IssueDateTime.Value));
          Writer.WriteEndElement(); // !qdt:DateTimeString
          Writer.WriteEndElement(); // !ram:FormattedIssueDateTime
        end;

        Writer.WriteEndElement(); // !ram:SellerOrderReferencedDocument
      end;
      //#endregion

      //#region AdditionalReferencedDocument (Extended)

      //Detailangaben zu einer zusätzlichen Dokumentenreferenz
      //InvoiceDataSheet belongs only into BT-128-00 (settlement), not here
      for var document : TZUGFeRDAdditionalReferencedDocument in tradeLineItem.AdditionalReferencedDocuments do
        if document.TypeCode <> TZUGFeRDAdditionalReferencedDocumentTypeCode.InvoiceDataSheet then
          _writeAdditionalReferencedDocument(Writer, document, [TZUGFeRDProfile.Extended], 'BG-X-3');
      //#endregion

      //#region GrossPriceProductTradePrice (Comfort, Extended, XRechnung)
      var needToWriteGrossUnitPrice: boolean := false;
      var hasGrossUnitPrice: boolean := tradeLineItem.GrossUnitPrice.HasValue;
      var hasAllowanceCharges: boolean := tradeLineItem.TradeAllowanceCharges.Count > 0;

      // the PEPPOL business rule for XRechnung is very specific
      // PEPPOL-EN16931-R046
      if descriptor.Profile in [TZUGFeRDProfile.XRechnung, TZUGFeRDProfile.XRechnung1, TZUGFeRDProfile.Comfort] then
        needToWriteGrossUnitPrice := hasGrossUnitPrice and hasAllowanceCharges // PEPPOL-EN16931-R046: For XRechnung, both must be present
      else
        needToWriteGrossUnitPrice := hasGrossUnitPrice or hasAllowanceCharges; // For other profiles, either is sufficient

      if needToWriteGrossUnitPrice then
      begin
        Writer.WriteStartElement('ram:GrossPriceProductTradePrice', PROFILE_COMFORT_EXTENDED_XRECHNUNG);
        _writeOptionalAdaptiveAmount(Writer, 'ram:ChargeAmount', tradeLineItem.GrossUnitPrice, 2, 4); //BT-148
        if tradeLineItem.GrossQuantity.HasValue then
          _writeElementWithAttributeWithPrefix(Writer, 'BasisQuantity', 'unitCode',  TEnumExtensions<TZUGFeRDQuantityCodes>.EnumToString(tradeLineItem.GrossUnitCode), _formatDecimal(tradeLineItem.GrossQuantity.Value, 4));

        for var tradeAllowanceCharge : TZUGFeRDAbstractTradeAllowanceCharge in tradeLineItem.TradeAllowanceCharges do
          _WriteItemLevelAppliedTradeAllowanceCharge(Writer, tradeAllowanceCharge);

        Writer.WriteEndElement(); // ram:GrossPriceProductTradePrice(Comfort|Extended|XRechnung)
      end;
      //#endregion // !GrossPriceProductTradePrice(Comfort|Extended|XRechnung)

      //#region NetPriceProductTradePrice
      //Im Nettopreis sind alle Zu- und Abschläge enthalten, jedoch nicht die Umsatzsteuer.
      WriteComment(Writer, options, TZUGFeRDInvoiceCommentConstants.NetPriceProductTradePriceComment);
      Writer.WriteStartElement('ram:NetPriceProductTradePrice', [TZUGFeRDProfile.Basic,TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung,TZUGFeRDProfile.XRechnung1]);
      _writeOptionalAdaptiveAmount(Writer, 'ram:ChargeAmount', tradeLineItem.NetUnitPrice, 2, 4); //BT-146

      if tradeLineItem.NetQuantity.HasValue then
        _writeElementWithAttributeWithPrefix(Writer, 'BasisQuantity', 'unitCode',  TEnumExtensions<TZUGFeRDQuantityCodes>.EnumToString(tradeLineItem.NetUnitCode), _formatDecimal(tradeLineItem.NetQuantity.Value, 4));

      Writer.WriteEndElement(); // ram:NetPriceProductTradePrice(Basic|Comfort|Extended|XRechnung)
      //#endregion // !NetPriceProductTradePrice(Basic|Comfort|Extended|XRechnung)

      //#region UltimateCustomerOrderReferencedDocument
      //ToDo: UltimateCustomerOrderReferencedDocument
      //#endregion
      Writer.WriteEndElement(); // ram:SpecifiedLineTradeAgreement
    end;
    //#endregion

    //#region SpecifiedLineTradeDelivery (Basic, Comfort, Extended)
    Writer.WriteStartElement('ram:SpecifiedLineTradeDelivery', [TZUGFeRDProfile.Basic,TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung,TZUGFeRDProfile.XRechnung1]);
    _writeElementWithAttributeWithPrefix(Writer, 'ram:BilledQuantity', 'unitCode', TEnumExtensions<TZUGFeRDQuantityCodes>.EnumToString(tradeLineItem.UnitCode), _formatDecimal(tradeLineItem.BilledQuantity, 4));
    if tradeLineItem.ChargeFreeQuantity.HasValue then
      _writeElementWithAttributeWithPrefix(Writer, 'ram:ChargeFreeQuantity', 'unitCode', TEnumExtensions<TZUGFeRDQuantityCodes>.EnumToString(tradeLineItem.ChargeFreeUnitCode), _formatDecimal(tradeLineItem.ChargeFreeQuantity, 4));
    if tradeLineItem.PackageQuantity.HasValue then
      _writeElementWithAttributeWithPrefix(Writer, 'ram:PackageQuantity', 'unitCode', TEnumExtensions<TZUGFeRDQuantityCodes>.EnumToString(tradeLineItem.PackageUnitCode), _formatDecimal(tradeLineItem.PackageQuantity, 4));

    if Assigned(tradeLineItem.ShipTo) and (Descriptor.Profile=TZUGFeRDProfile.Extended) then
      _writeOptionalParty(Writer, TZUGFeRDPartyTypes.ShipToTradeParty, tradeLineItem.ShipTo, [TZUGFeRDProfile.Extended], tradeLineItem.ShipToContact, tradeLineItem.ShipToElectronicAddress, tradeLineItem.ShipToTaxRegistration);

    if Assigned(tradeLineItem.UltimateShipTo) and (Descriptor.Profile=TZUGFeRDProfile.Extended) then
      _writeOptionalParty(Writer, TZUGFeRDPartyTypes.UltimateShipToTradeParty, tradeLineItem.UltimateShipTo, [TZUGFeRDProfile.Extended], tradeLineItem.UltimateShipToContact, tradeLineItem.UltimateShipToElectronicAddress, tradeLineItem.UltimateShipToTaxRegistration);

    if tradeLineItem.ActualDeliveryDate.HasValue then
    begin
      Writer.WriteStartElement('ram:ActualDeliverySupplyChainEvent', [TZUGFeRDProfile.Extended]); // Delivery date in line item level should only be added in the extended profile.
      Writer.WriteStartElement('ram:OccurrenceDateTime');
      Writer.WriteStartElement('udt:DateTimeString');
      Writer.WriteAttributeString('format', '102');
      Writer.WriteValue(_formatDate(tradeLineItem.ActualDeliveryDate.Value));
      Writer.WriteEndElement(); // !udt:DateTimeString
      Writer.WriteEndElement(); // !OccurrenceDateTime
      Writer.WriteEndElement(); // !ActualDeliverySupplyChainEvent
    end;

    if (tradeLineItem.DeliveryNoteReferencedDocument <> nil) then
    begin
        Writer.WriteStartElement('ram:DeliveryNoteReferencedDocument', [TZUGFeRDProfile.Extended]); // this violates CII-SR-175 for XRechnung 3
        Writer.WriteOptionalElementString('ram:IssuerAssignedID', tradeLineItem.DeliveryNoteReferencedDocument.ID);

        // reference to the delivery note item
        Writer.WriteOptionalElementString('ram:LineID', tradeLineItem.DeliveryNoteReferencedDocument.LineID);

        if (tradeLineItem.DeliveryNoteReferencedDocument.IssueDateTime.HasValue) then
        begin
          Writer.WriteStartElement('ram:FormattedIssueDateTime');
          Writer.WriteStartElement('qdt:DateTimeString');
          Writer.WriteAttributeString('format', '102');
          Writer.WriteValue(_formatDate(tradeLineItem.DeliveryNoteReferencedDocument.IssueDateTime.Value));
          Writer.WriteEndElement(); // !qdt:DateTimeString
          Writer.WriteEndElement(); // !ram:FormattedIssueDateTime
        end;

        Writer.WriteEndElement(); // !ram:DeliveryNoteReferencedDocument
    end;

    Writer.WriteEndElement(); // !ram:SpecifiedLineTradeDelivery
    //#endregion

    //#region SpecifiedLineTradeSettlement
    Writer.WriteStartElement('ram:SpecifiedLineTradeSettlement', [TZUGFeRDProfile.Basic,TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung,TZUGFeRDProfile.XRechnung1]);
    //#region ApplicableTradeTax
    Writer.WriteStartElement('ram:ApplicableTradeTax', [TZUGFeRDProfile.Basic,TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung,TZUGFeRDProfile.XRechnung1]);
    if tradeLineItem.TaxType.HasValue then
      Writer.WriteElementString('ram:TypeCode', TEnumExtensions<TZUGFeRDTaxTypes>.EnumToString(tradeLineItem.TaxType));
    Writer.WriteOptionalElementString('ram:ExemptionReason', tradeLineItem.TaxExemptionReason, [TZUGFeRDProfile.Extended]);  // BT-X-96
    if tradeLineItem.TaxCategoryCode.HasValue then
      Writer.WriteElementString('ram:CategoryCode', TEnumExtensions<TZUGFeRDTaxCategoryCodes>.EnumToString(tradeLineItem.TaxCategoryCode)); // BT-151
    if tradeLineItem.TaxExemptionReasonCode.HasValue then
      Writer.WriteOptionalElementString('ram:ExemptionReasonCode', TEnumExtensions<TZUGFeRDTaxExemptionReasonCodes>.EnumToString(tradeLineItem.TaxExemptionReasonCode), [TZUGFeRDProfile.Extended]); // BT-X-97

    if tradeLineItem.TaxCategoryCode.HasValue and (tradeLineItem.TaxCategoryCode.Value <> TZUGFeRDTaxCategoryCodes.O) then // notwendig, damit die Validierung klappt
      Writer.WriteElementString('ram:RateApplicablePercent', _formatDecimal(tradeLineItem.TaxPercent));

    Writer.WriteEndElement(); // !ram:ApplicableTradeTax(Basic|Comfort|Extended|XRechnung)
    //#endregion // !ApplicableTradeTax(Basic|Comfort|Extended|XRechnung)

    //#region BillingSpecifiedPeriod
    if tradeLineItem.BillingPeriodStart.HasValue or tradeLineItem.BillingPeriodEnd.HasValue then
    begin
      Writer.WriteStartElement('ram:BillingSpecifiedPeriod', ALL_PROFILES-[TZUGFeRDProfile.Minimum]);
      if (tradeLineItem.BillingPeriodStart.HasValue) then
      begin
        Writer.WriteStartElement('ram:StartDateTime');
        _writeElementWithAttributeWithPrefix(Writer, 'udt:DateTimeString', 'format', '102', _formatDate(tradeLineItem.BillingPeriodStart.Value));
        Writer.WriteEndElement(); // !StartDateTime
      end;

      if (tradeLineItem.BillingPeriodEnd.HasValue) then
      begin
        Writer.WriteStartElement('ram:EndDateTime');
        _writeElementWithAttributeWithPrefix(Writer, 'udt:DateTimeString', 'format', '102', _formatDate(tradeLineItem.BillingPeriodEnd.Value));
        Writer.WriteEndElement(); // !EndDateTime
      end;
      Writer.WriteEndElement(); // !BillingSpecifiedPeriod
    end;
    //#endregion

    //#region SpecifiedTradeAllowanceCharge (Basic, Comfort, Extended, XRechnung)
    //Abschläge auf Ebene der Rechnungsposition (Basic, Comfort, Extended, XRechnung)
    if (descriptor.Profile in [TZUGFeRDProfile.Basic,TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung1,TZUGFeRDProfile.XRechnung]) then
    begin
      // separate writing would change the order, so we do this different than the C# version
      for var specifiedTradeAllowanceCharge in tradeLineItem.SpecifiedTradeAllowanceCharges do
        _WriteItemLevelSpecifiedTradeAllowanceCharge(Writer, specifiedTradeAllowanceCharge);
      {for var specifiedTradeAllowance : TZUGFeRDTradeAllowance in tradeLineItem.GetSpecifiedTradeAllowances do // BG-28
        _WriteItemLevelSpecifiedTradeAllowanceCharge(Writer, specifiedTradeAllowance);
      for var specifiedTradeCharge : TZUGFeRDTradeCharge in tradeLineItem.GetSpecifiedTradeCharges do // BG-28
        _WriteItemLevelSpecifiedTradeAllowanceCharge(Writer, specifiedTradeCharge);}
    end;
    //#endregion

    //#region SpecifiedTradeSettlementLineMonetarySummation (Basic, Comfort, Extended)
    //Detailinformationen zu Positionssummen
    WriteComment(Writer, options, TZUGFeRDInvoiceCommentConstants.SpecifiedTradeSettlementLineMonetarySummationComment);
    Writer.WriteStartElement('ram:SpecifiedTradeSettlementLineMonetarySummation');

    // Gemeinsam mit dem UBL-Writer, damit derselbe Descriptor in beiden Formaten
    // denselben Positionsbetrag ergibt.
    var _total : Currency := CalculateLineTotalAmount(tradeLineItem);

    Writer.WriteStartElement('ram:LineTotalAmount', [TZUGFeRDProfile.Basic,TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung,TZUGFeRDProfile.XRechnung1]);
    Writer.WriteValue(_formatDecimal(_total));
    Writer.WriteEndElement(); // !ram:LineTotalAmount

    //Gesamtbetrag der Positionszu- und Abschläge
    //Nur EXTENDED, in EN16931 und darunter als "not used" markiert
    _writeOptionalAmount(Writer, 'ram:TotalAllowanceChargeAmount',
      tradeLineItem.TotalAllowanceChargeAmount, 2, false, [TZUGFeRDProfile.Extended]);

    Writer.WriteEndElement(); // ram:SpecifiedTradeSettlementMonetarySummation
    //#endregion

    //#region AdditionalReferencedDocument
    //Objektkennung auf Ebene der Rechnungsposition, BT-128-00
    for var document: TZUGFeRDAdditionalReferencedDocument in tradeLineItem.AdditionalReferencedDocuments do
    if document.TypeCode=TZUGFeRDAdditionalReferencedDocumentTypeCode.InvoiceDataSheet then // PEPPOL-EN16931-R101: Element Document reference can only be used for Invoice line object
      if document.ID<>'' then
      begin
        _writeAdditionalReferencedDocument(Writer, document, PROFILE_COMFORT_EXTENDED_XRECHNUNG, 'BT-128-00');
        if Descriptor.Profile<>TZUGFeRDProfile.Extended then
          break; // only Extended allows multiple entries
      end;
    //#endregion

    //#region ReceivableSpecifiedTradeAccountingAccount
    //Detailinformationen zur Buchungsreferenz

    for var tradeAccountingAccount : TZUGFeRDReceivableSpecifiedTradeAccountingAccount in tradeLineItem.ReceivableSpecifiedTradeAccountingAccounts do
    begin
      if tradeAccountingAccount.TradeAccountId='' then
        continue;

      Writer.WriteStartElement('ram:ReceivableSpecifiedTradeAccountingAccount', PROFILE_COMFORT_EXTENDED_XRECHNUNG);
      Writer.WriteStartElement('ram:ID');
      Writer.WriteValue(tradeAccountingAccount.TradeAccountID);
      Writer.WriteEndElement(); // !ram:ID

      if tradeAccountingAccount.TradeAccountTypeCode.HasValue then
      begin
        Writer.WriteStartElement('ram:TypeCode', [TZUGFeRDProfile.Extended]);
        Writer.WriteValue((Integer(tradeAccountingAccount.TradeAccountTypeCode.Value)).ToString);
        Writer.WriteEndElement(); // !ram:TypeCode
      end;

      Writer.WriteEndElement(); // !ram:ReceivableSpecifiedTradeAccountingAccount
      if Descriptor.Profile<>TZUGFeRDProfile.Extended then
        break;   // Only Extended allows multiple accounts per line item, otherwise break
    end;
    //#endregion

    Writer.WriteEndElement(); // !ram:SpecifiedLineTradeSettlement
    //#endregion

    Writer.WriteEndElement(); // !ram:IncludedSupplyChainTradeLineItem
  end; // !foreach(tradeLineItem)
  // #endregion

  //#region ApplicableHeaderTradeAgreement
   WriteComment(Writer, options, TZUGFeRDInvoiceCommentConstants.ApplicableHeaderTradeAgreementComment);
   Writer.WriteStartElement('ram:ApplicableHeaderTradeAgreement');

  // BT-10
  WriteComment(Writer, options, TZUGFeRDInvoiceCommentConstants.BuyerReferenceComment);
  Writer.WriteOptionalElementString('ram:BuyerReference', Descriptor.ReferenceOrderNo);

  //#region SellerTradeParty
  // BT-31: Descriptor.SellerTaxRegistration
  WriteComment(Writer, options, TZUGFeRDInvoiceCommentConstants.SellerTradePartyComment);
  _writeOptionalParty(Writer, TZUGFeRDPartyTypes.SellerTradeParty, Descriptor.Seller, ALL_PROFILES, Descriptor.SellerContact, Descriptor.SellerElectronicAddress, Descriptor.SellerTaxRegistration);
  //#endregion

  //#region BuyerTradeParty
  // BT-48: Descriptor.BuyerTaxRegistration
   WriteComment(Writer, options, TZUGFeRDInvoiceCommentConstants.BuyerTradePartyComment);
  _writeOptionalParty(Writer, TZUGFeRDPartyTypes.BuyerTradeParty, Descriptor.Buyer, ALL_PROFILES, Descriptor.BuyerContact, Descriptor.BuyerElectronicAddress, Descriptor.BuyerTaxRegistration);
  //#endregion

  //#region ApplicableTradeDeliveryTerms
  if Descriptor.ApplicableTradeDeliveryTermsCode.HasValue then
  begin
    // BG-X-22, BT-X-145
    Writer.WriteStartElement('ram:ApplicableTradeDeliveryTerms', [TZUGFeRDProfile.Extended]);
    Writer.WriteElementString('ram:DeliveryTypeCode', TEnumExtensions<TZUGFeRDTradeDeliveryTermCodes>.EnumToString(Descriptor.ApplicableTradeDeliveryTermsCode));
    Writer.WriteEndElement(); // !ApplicableTradeDeliveryTerms
  end;
  //#endregion

  //#region SellerTaxRepresentativeTradeParty
  // BT-63: the tax taxRegistration of the SellerTaxRepresentativeTradeParty
  // BG-11 (SellerTaxRepresentativeTradeParty)
  _writeOptionalParty(Writer, TZUGFeRDPartyTypes.SellerTaxRepresentativeTradeParty, Descriptor.SellerTaxRepresentative, ALL_PROFILES, Nil, Nil, Descriptor.SellerTaxRepresentativeTaxRegistration);
  //#endregion

  //#region 1. SellerOrderReferencedDocument (BT-14-00: Comfort+)
  if (Descriptor.SellerOrderReferencedDocument <> nil) and (Descriptor.SellerOrderReferencedDocument.ID <> '') then
  begin
    Writer.WriteStartElement('ram:SellerOrderReferencedDocument', PROFILE_COMFORT_EXTENDED_XRECHNUNG);
    Writer.WriteElementString('ram:IssuerAssignedID', Descriptor.SellerOrderReferencedDocument.ID); // BT-14
    if (Descriptor.SellerOrderReferencedDocument.IssueDateTime.HasValue) then
    begin
      Writer.WriteStartElement('ram:FormattedIssueDateTime', [TZUGFeRDProfile.Extended]);
      Writer.WriteStartElement('qdt:DateTimeString');
      Writer.WriteAttributeString('format', '102');
      Writer.WriteValue(_formatDate(Descriptor.SellerOrderReferencedDocument.IssueDateTime.Value));
      Writer.WriteEndElement(); // !qdt:DateTimeString
      Writer.WriteEndElement(); // !IssueDateTime()
    end;

    Writer.WriteEndElement(); // !SellerOrderReferencedDocument
  end;
  //#endregion

  //#region 2. BuyerOrderReferencedDocument
  if (Descriptor.OrderNo <> '') then
  begin
    WriteComment(Writer, options, TZUGFeRDInvoiceCommentConstants.BuyerOrderReferencedDocumentComment);
    Writer.WriteStartElement('ram:BuyerOrderReferencedDocument');
    Writer.WriteElementString('ram:IssuerAssignedID', Descriptor.OrderNo);
    if (Descriptor.OrderDate.HasValue) then
    begin
      Writer.WriteStartElement('ram:FormattedIssueDateTime', [TZUGFeRDProfile.Extended]);
      Writer.WriteStartElement('qdt:DateTimeString');
      Writer.WriteAttributeString('format', '102');
      Writer.WriteValue(_formatDate(Descriptor.OrderDate.Value));
      Writer.WriteEndElement(); // !qdt:DateTimeString
      Writer.WriteEndElement(); // !IssueDateTime()
    end;

    Writer.WriteEndElement(); // !BuyerOrderReferencedDocument
  end;
  //#endregion

  //#region 3. ContractReferencedDocument
  // BT-12
  if (Descriptor.ContractReferencedDocument <> nil) then
  begin
    Writer.WriteStartElement('ram:ContractReferencedDocument');
    Writer.WriteElementString('ram:IssuerAssignedID', Descriptor.ContractReferencedDocument.ID);
    if (Descriptor.ContractReferencedDocument.IssueDateTime.HasValue) then
    begin
      Writer.WriteStartElement('ram:FormattedIssueDateTime', ALL_PROFILES  - [TZUGFeRDProfile.XRechnung1,TZUGFeRDProfile.XRechnung]);
      Writer.WriteStartElement('qdt:DateTimeString');
      Writer.WriteAttributeString('format', '102');
      Writer.WriteValue(_formatDate(Descriptor.ContractReferencedDocument.IssueDateTime.Value));
      Writer.WriteEndElement(); // !qdt:DateTimeString
      Writer.WriteEndElement(); // !IssueDateTime()
    end;

    Writer.WriteEndElement(); // !ram:ContractReferencedDocument
  end;
  //#endregion

  //#region 4. AdditionalReferencedDocument
  if (Descriptor.AdditionalReferencedDocuments <> nil) then  // BG-24 | BT-18-00
    for var document : TZUGFeRDAdditionalReferencedDocument in Descriptor.AdditionalReferencedDocuments do
      _writeAdditionalReferencedDocument(Writer, document, PROFILE_COMFORT_EXTENDED_XRECHNUNG, IfThen(document.ReferenceTypeCode.HasValue, 'BT-18-00', 'BG-24'));

  //#endregion

  //#region SpecifiedProcuringProject
  // Ohne ID (BT-11) gibt es keine Projektreferenz; der Knoten entfällt, statt ein leeres ram:ID zu schreiben.
  if (Descriptor.SpecifiedProcuringProject <> nil) and (Trim(Descriptor.SpecifiedProcuringProject.ID) <> '') then
  begin
    Writer.WriteStartElement('ram:SpecifiedProcuringProject', PROFILE_COMFORT_EXTENDED_XRECHNUNG);
    Writer.WriteElementString('ram:ID', Descriptor.SpecifiedProcuringProject.ID, PROFILE_COMFORT_EXTENDED_XRECHNUNG);
    // CII verlangt für den ausgegebenen Projektknoten ID und Name; der Standardwert verhindert ein leeres Element nach PEPPOL-EN16931-R008.
    Writer.WriteElementString('ram:Name', IfThen(Trim(Descriptor.SpecifiedProcuringProject.Name) <> '',
      Descriptor.SpecifiedProcuringProject.Name, 'Project reference'), PROFILE_COMFORT_EXTENDED_XRECHNUNG);
    Writer.WriteEndElement(); // !ram:SpecifiedProcuringProject
  end;
  //#endregion

  Writer.WriteEndElement(); // !ApplicableHeaderTradeAgreement
  //#endregion

  //#region ApplicableHeaderTradeDelivery
  WriteComment(Writer, options, TZUGFeRDInvoiceCommentConstants.ApplicableHeaderTradeDeliveryComment);
  // CII-XSD: Der Container ist auch ohne Lieferdatum oder Lieferadresse obligatorisch.
  Writer.WriteStartRequiredElement('ram:ApplicableHeaderTradeDelivery');

  //RelatedSupplyChainConsignment --> SpecifiedLogisticsTransportMovement --> ModeCode // Only in extended profile
  if Descriptor.TransportMode <> nil then
  begin
    Writer.WriteStartElement('ram:RelatedSupplyChainConsignment', [TZUGFeRDProfile.Extended]); // BG-X-24
    Writer.WriteStartElement('ram:SpecifiedLogisticsTransportMovement', [TZUGFeRDProfile.Extended]); // BT-X-152-00
    Writer.WriteElementString('ram:ModeCode', TEnumExtensions<TZUGFeRDTransportmodeCodes>.EnumToString(Descriptor.TransportMode)); // BT-X-152
    Writer.WriteEndElement(); // !ram:SpecifiedLogisticsTransportMovement
    Writer.WriteEndElement(); // !ram:RelatedSupplyChainConsignment
  end;

  _writeOptionalParty(Writer, TZUGFeRDPartyTypes.ShipToTradeParty, Descriptor.ShipTo, ALL_PROFILES - [TZUGFeRDProfile.Minimum], Descriptor.ShipToContact, Nil, Descriptor.ShipToTaxRegistration);
  // Den abweichenden Endempfänger gibt es nur in EXTENDED. EN16931 und XRechnung kennen ihn nicht;
  // der KoSIT-Validator meldet ihn dort als Warnung (CII-SR-317).
  _writeOptionalParty(Writer, TZUGFeRDPartyTypes.UltimateShipToTradeParty, Descriptor.UltimateShipTo, [TZUGFeRDProfile.Extended], Descriptor.UltimateShipToContact);
  _writeOptionalParty(Writer, TZUGFeRDPartyTypes.ShipFromTradeParty, Descriptor.ShipFrom, [TZUGFeRDProfile.Extended]);

  //#region ActualDeliverySupplyChainEvent
  if Descriptor.ActualDeliveryDate.HasValue then
  begin
    Writer.WriteStartElement('ram:ActualDeliverySupplyChainEvent');
    Writer.WriteStartElement('ram:OccurrenceDateTime');
    Writer.WriteStartElement('udt:DateTimeString');
    Writer.WriteAttributeString('format', '102');
    Writer.WriteValue(_formatDate(Descriptor.ActualDeliveryDate.Value));
    Writer.WriteEndElement(); // 'udt:DateTimeString
    Writer.WriteEndElement(); // !OccurrenceDateTime()
    Writer.WriteEndElement(); // !ActualDeliverySupplyChainEvent
  end;
  //#endregion

  //#region DespatchAdviceReferencedDocument
  if (Descriptor.DespatchAdviceReferencedDocument <> nil) then
  begin
    WriteComment(Writer, options, TZUGFeRDInvoiceCommentConstants.DespatchAdviceReferencedDocumentComment);
    Writer.WriteStartElement('ram:DespatchAdviceReferencedDocument',  ALL_PROFILES - [TZUGFeRDProfile.Minimum]);
    Writer.WriteElementString('ram:IssuerAssignedID', Descriptor.DespatchAdviceReferencedDocument.ID);

    if Descriptor.DespatchAdviceReferencedDocument.IssueDateTime.HasValue then
    begin
      Writer.WriteStartElement('ram:FormattedIssueDateTime', [TZUGFeRDProfile.Extended]);
      Writer.WriteStartElement('qdt:DateTimeString');
      Writer.WriteAttributeString('format', '102');
      Writer.WriteValue(_formatDate(Descriptor.DespatchAdviceReferencedDocument.IssueDateTime.Value));
      Writer.WriteEndElement(); // "qdt:DateTimeString
      Writer.WriteEndElement(); // !ram:FormattedIssueDateTime
    end;

    Writer.WriteEndElement(); // !DespatchAdviceReferencedDocument
  end;
  //#endregion

  //#region ReceivingAdviceReferencedDocument
  if Descriptor.ReceivingAdviceReferencedDocument <> nil then
  begin
    Writer.WriteStartElement('ram:ReceivingAdviceReferencedDocument', PROFILE_COMFORT_EXTENDED_XRECHNUNG);
    Writer.WriteElementString('ram:IssuerAssignedID', Descriptor.ReceivingAdviceReferencedDocument.ID);

    if Descriptor.ReceivingAdviceReferencedDocument.IssueDateTime.HasValue then
    begin
      Writer.WriteStartElement('ram:FormattedIssueDateTime', [TZUGFeRDProfile.Extended]);
      Writer.WriteStartElement('qdt:DateTimeString');
      Writer.WriteAttributeString('format', '102');
      Writer.WriteValue(_formatDate(Descriptor.ReceivingAdviceReferencedDocument.IssueDateTime.Value));
      Writer.WriteEndElement(); // !qdt:DateTimeString
      Writer.WriteEndElement(); // !ram:FormattedIssueDateTime
    end;

    Writer.WriteEndElement(); // !ReceivingAdviceReferencedDocument
  end;
  //#endregion

  //#region DeliveryNoteReferencedDocument
  if Descriptor.DeliveryNoteReferencedDocument <> nil then
  begin
    Writer.WriteStartElement('ram:DeliveryNoteReferencedDocument', [TZUGFeRDProfile.Extended]);
    Writer.WriteElementString('ram:IssuerAssignedID', Descriptor.DeliveryNoteReferencedDocument.ID);

    if (Descriptor.DeliveryNoteReferencedDocument.IssueDateTime.HasValue) then
    begin
      Writer.WriteStartElement('ram:FormattedIssueDateTime', ALL_PROFILES  - [TZUGFeRDProfile.XRechnung1,TZUGFeRDProfile.XRechnung]);
      Writer.WriteStartElement('qdt:DateTimeString');
      Writer.WriteAttributeString('format', '102');
      Writer.WriteValue(_formatDate(Descriptor.DeliveryNoteReferencedDocument.IssueDateTime.Value));
      Writer.WriteEndElement(); // 'qdt:DateTimeString
      Writer.WriteEndElement(); // !ram:FormattedIssueDateTime
    end;

    Writer.WriteEndElement(); // !DeliveryNoteReferencedDocument
  end;
  //#endregion

  Writer.WriteEndElement(); // !ApplicableHeaderTradeDelivery
  //#endregion

  //#region ApplicableHeaderTradeSettlement
  WriteComment(Writer, options, TZUGFeRDInvoiceCommentConstants.ApplicableHeaderTradeSettlementComment);
  Writer.WriteStartElement('ram:ApplicableHeaderTradeSettlement');
  // order of sub-elements of ApplicableHeaderTradeSettlement:
  //   1. CreditorReferenceID (BT-90) is only required/allowed on DirectDebit (BR-DE-30)
  //   2. PaymentReference (optional)
  //   3. TaxCurrencyCode (optional)
  //   4. InvoiceCurrencyCode (optional)
  //   5. InvoiceIssuerReference (optional)
  //   6. InvoicerTradeParty (optional)
  //   7. InvoiceeTradeParty (optional)
  //   8. PayeeTradeParty (optional)
  //   9. TaxApplicableTradeCurrencyExchange (optional)
  //  10. SpecifiedTradeSettlementPaymentMeans (optional)
  //  11. ApplicableTradeTax (optional)
  //  12. BillingSpecifiedPeriod (optional)
  //  13. SpecifiedTradeAllowanceCharge (optional)
  //  14. SpecifiedLogisticsServiceCharge (optional)
  //  15. SpecifiedTradePaymentTerms (optional)
  //  16. SpecifiedTradeSettlementHeaderMonetarySummation
  //  17. InvoiceReferencedDocument (optional)
  //  18. ReceivableSpecifiedTradeAccountingAccount (optional)
  //  19. SpecifiedAdvancePayment (optional)

  //   1. CreditorReferenceID (BT-90) is only required/allowed on DirectDebit (BR-DE-30)
  if (Descriptor.PaymentMeans <> nil)
  and Descriptor.PaymentMeans.TypeCode.HasValue and (Descriptor.PaymentMeans.TypeCode in [TZUGFeRDPaymentMeansTypeCodes.DirectDebit, TZUGFeRDPaymentMeansTypeCodes.SEPADirectDebit])
  and (Descriptor.PaymentMeans.SEPACreditorIdentifier<>'') then
    Writer.WriteOptionalElementString('ram:CreditorReferenceID', Descriptor.PaymentMeans.SEPACreditorIdentifier, ALL_PROFILES  - [TZUGFeRDProfile.Minimum]);

  //   2. PaymentReference (optional), Verwendungszweck, BT-83
  Writer.WriteOptionalElementString('ram:PaymentReference', Descriptor.PaymentReference, ALL_PROFILES  - [TZUGFeRDProfile.Minimum]);

  //   3. TaxCurrencyCode (optional)
  //   BT-6
  // BT-6 und BT-111 gehören zusammen: BR-53 verlangt zu einem vorhandenen
  // Steuerwährungscode einen Steuerbetrag in eben dieser Währung. Die Bedingung
  // wird deshalb einmal gebildet und an beiden Stellen verwendet - sonst entsteht
  // ein BT-6 ohne BT-111, sobald der Betrag in Abrechnungswährung fehlt.
  var writeAccountingCurrency: Boolean :=
    Descriptor.TaxCurrency.HasValue and
    (Descriptor.TaxCurrency.Value <> Descriptor.Currency) and
    Descriptor.TaxTotalAmountInAccountingCurrency.HasValue;

	if writeAccountingCurrency then
  	Writer.WriteElementString('ram:TaxCurrencyCode', TEnumExtensions<TZUGFeRDCurrencyCodes>.EnumToString(Descriptor.TaxCurrency), [TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung,TZUGFeRDProfile.XRechnung1]);

  //   4. InvoiceCurrencyCode (optional), BT-5
  Writer.WriteElementString('ram:InvoiceCurrencyCode', TEnumExtensions<TZUGFeRDCurrencyCodes>.EnumToString(Descriptor.Currency));

  //   5. InvoiceIssuerReference (optional), BT-X-204
	Writer.WriteOptionalElementString('ram:InvoiceIssuerReference', Descriptor.SellerReferenceNo, [TZUGFeRDProfile.Extended]);

	//   6. InvoicerTradeParty (optional), BT-X-33
  _writeOptionalParty(Writer, TZUGFeRDPartyTypes.InvoicerTradeParty, Descriptor.Invoicer, [TZUGFeRDProfile.Extended], Descriptor.InvoicerContact);

  //   7. InvoiceeTradeParty (optional), BG-X-36
  _writeOptionalParty(Writer, TZUGFeRDPartyTypes.InvoiceeTradeParty, Descriptor.Invoicee, [TZUGFeRDProfile.Extended], Nil, Nil, Descriptor.InvoiceeTaxRegistration);

  //   8. PayeeTradeParty (optional)
  _writeOptionalParty(Writer, TZUGFeRDPartyTypes.PayeeTradeParty, Descriptor.Payee, ALL_PROFILES  - [TZUGFeRDProfile.Minimum]);

  //#region SpecifiedTradeSettlementPaymentMeans
  //  10. SpecifiedTradeSettlementPaymentMeans (optional), BG-16

  if (Descriptor.CreditorBankAccounts.Count = 0) and (Descriptor.DebitorBankAccounts.Count = 0) then
  begin
    if (Descriptor.PaymentMeans <> nil) and Descriptor.PaymentMeans.TypeCode.HasValue then
    begin
      WriteComment(Writer, options, TZUGFeRDInvoiceCommentConstants.SpecifiedTradeSettlementPaymentMeansComment);
      Writer.WriteStartElement('ram:SpecifiedTradeSettlementPaymentMeans', ALL_PROFILES  - [TZUGFeRDProfile.Minimum]);
      Writer.WriteElementString('ram:TypeCode', TEnumExtensions<TZUGFeRDPaymentMeansTypeCodes>.EnumToString(Descriptor.PaymentMeans.TypeCode), ALL_PROFILES  - [TZUGFeRDProfile.Minimum]);
      Writer.WriteOptionalElementString('ram:Information', Descriptor.PaymentMeans.Information, PROFILE_COMFORT_EXTENDED_XRECHNUNG);

      if (Descriptor.PaymentMeans.FinancialCard <> nil) and (Descriptor.PaymentMeans.FinancialCard.Id<>'') then
      begin
        Writer.WriteStartElement('ram:ApplicableTradeSettlementFinancialCard', PROFILE_COMFORT_EXTENDED_XRECHNUNG);
        Writer.WriteOptionalElementString('ram:ID', Descriptor.PaymentMeans.FinancialCard.Id);
        Writer.WriteOptionalElementString('ram:CardholderName', Descriptor.PaymentMeans.FinancialCard.CardholderName);
        Writer.WriteEndElement(); // !ram:ApplicableTradeSettlementFinancialCard
      end;
      Writer.WriteEndElement(); // !SpecifiedTradeSettlementPaymentMeans
    end;
  end
  else
  begin
    for var creditorAccount : TZUGFeRDBankAccount in Descriptor.CreditorBankAccounts do
    begin
      WriteComment(Writer, options, TZUGFeRDInvoiceCommentConstants.SpecifiedTradeSettlementPaymentMeansComment);
      Writer.WriteStartElement('ram:SpecifiedTradeSettlementPaymentMeans', ALL_PROFILES  - [TZUGFeRDProfile.Minimum]);

      if (Descriptor.PaymentMeans <> nil) and Descriptor.PaymentMeans.TypeCode.HasValue then
      begin
        Writer.WriteElementString('ram:TypeCode', TEnumExtensions<TZUGFeRDPaymentMeansTypeCodes>.EnumToString(Descriptor.PaymentMeans.TypeCode), ALL_PROFILES  - [TZUGFeRDProfile.Minimum]);
        Writer.WriteOptionalElementString('ram:Information', Descriptor.PaymentMeans.Information, PROFILE_COMFORT_EXTENDED_XRECHNUNG);

        if (Descriptor.PaymentMeans.FinancialCard <> nil) then
        begin
            Writer.WriteStartElement('ram:ApplicableTradeSettlementFinancialCard', PROFILE_COMFORT_EXTENDED_XRECHNUNG);
            Writer.WriteOptionalElementString('ram:ID', Descriptor.PaymentMeans.FinancialCard.Id);
            Writer.WriteOptionalElementString('ram:CardholderName', Descriptor.PaymentMeans.FinancialCard.CardholderName);
            Writer.WriteEndElement(); // !ram:ApplicableTradeSettlementFinancialCard
        end;
      end;

      Writer.WriteStartElement('ram:PayeePartyCreditorFinancialAccount', ALL_PROFILES  - [TZUGFeRDProfile.Minimum]);
      Writer.WriteElementString('ram:IBANID', creditorAccount.IBAN);
      Writer.WriteOptionalElementString('ram:AccountName', creditorAccount.Name, PROFILE_COMFORT_EXTENDED_XRECHNUNG);
      Writer.WriteOptionalElementString('ram:ProprietaryID', creditorAccount.ID);
      Writer.WriteEndElement(); // !PayeePartyCreditorFinancialAccount

      if (creditorAccount.BIC<>'') then
      begin
        Writer.WriteStartElement('ram:PayeeSpecifiedCreditorFinancialInstitution',PROFILE_COMFORT_EXTENDED_XRECHNUNG);
        Writer.WriteElementString('ram:BICID', creditorAccount.BIC);
        Writer.WriteEndElement(); // !PayeeSpecifiedCreditorFinancialInstitution
      end;

      Writer.WriteEndElement(); // !SpecifiedTradeSettlementPaymentMeans
    end;

    for var debitorAccount : TZUGFeRDBankAccount in Descriptor.DebitorBankAccounts do
    begin
      Writer.WriteStartElement('ram:SpecifiedTradeSettlementPaymentMeans', ALL_PROFILES  - [TZUGFeRDProfile.Minimum]); // BG-16

      if (Descriptor.PaymentMeans <> nil) and Descriptor.PaymentMeans.TypeCode.HasValue then
      begin
        Writer.WriteElementString('ram:TypeCode', TEnumExtensions<TZUGFeRDPaymentMeansTypeCodes>.EnumToString(Descriptor.PaymentMeans.TypeCode), ALL_PROFILES  - [TZUGFeRDProfile.Minimum]);
        Writer.WriteOptionalElementString('ram:Information', Descriptor.PaymentMeans.Information, PROFILE_COMFORT_EXTENDED_XRECHNUNG);
      end;

      Writer.WriteStartElement('ram:PayerPartyDebtorFinancialAccount', ALL_PROFILES  - [TZUGFeRDProfile.Minimum]);
      Writer.WriteElementString('ram:IBANID', debitorAccount.IBAN);
      // CII-SR-382: EN16931 erlaubt beim Debitor keinen AccountName; EXTENDED erlaubt ihn weiterhin.
      // https://github.com/ConnectingEurope/eInvoicing-EN16931/blob/master/cii/schematron/CII/EN16931-CII-syntax.sch
      Writer.WriteOptionalElementString('ram:AccountName', debitorAccount.Name, [TZUGFeRDProfile.Extended]);
      Writer.WriteOptionalElementString('ram:ProprietaryID', debitorAccount.ID);
      Writer.WriteEndElement(); // !PayerPartyDebtorFinancialAccount

      Writer.WriteEndElement(); // !SpecifiedTradeSettlementPaymentMeans
    end;
  end;
  //#endregion

  //#region ApplicableTradeTax
  //  11. ApplicableTradeTax (optional)
  _writeOptionalTaxes(Writer, options);
  //#endregion

  //#region BillingSpecifiedPeriod
  //  12. BillingSpecifiedPeriod (optional)
  if Descriptor.BillingPeriodStart.HasValue or Descriptor.BillingPeriodEnd.HasValue then
  begin
    Writer.WriteStartElement('ram:BillingSpecifiedPeriod', ALL_PROFILES  - [TZUGFeRDProfile.Minimum]);
    if Descriptor.BillingPeriodStart.HasValue then
    begin
        Writer.WriteStartElement('ram:StartDateTime');
        _writeElementWithAttributeWithPrefix(Writer, 'udt:DateTimeString', 'format', '102', _formatDate(Descriptor.BillingPeriodStart));
        Writer.WriteEndElement(); // !StartDateTime
    end;

    if (Descriptor.BillingPeriodEnd.HasValue) then
    begin
        Writer.WriteStartElement('ram:EndDateTime');
        _writeElementWithAttributeWithPrefix(Writer, 'udt:DateTimeString', 'format', '102', _formatDate(Descriptor.BillingPeriodEnd));
        Writer.WriteEndElement(); // !EndDateTime
    end;
    Writer.WriteEndElement(); // !BillingSpecifiedPeriod
  end;
  //#endregion

  //13. SpecifiedTradeAllowanceCharge (optional)

  // separate writing would change the order, so we do this different than the C# version
  for var specifiedTradeAllowanceCharge in Descriptor.TradeAllowanceCharges do
    _WriteDocumentLevelSpecifiedTradeAllowanceCharge(Writer, specifiedTradeAllowanceCharge);

  {for var tradeAllowance : TZUGFeRDTradeAllowance in Descriptor.GetTradeAllowances do
    _WriteDocumentLevelSpecifiedTradeAllowanceCharge(Writer, tradeAllowance);
  for var tradeCharge : TZUGFeRDTradeCharge in Descriptor.GetTradeCharges do
    _WriteDocumentLevelSpecifiedTradeAllowanceCharge(Writer, tradeCharge);}

  //  14. SpecifiedLogisticsServiceCharge (optional)
  for var serviceCharge : TZUGFeRDServiceCharge in Descriptor.ServiceCharges do
  begin
    Writer.WriteStartElement('ram:SpecifiedLogisticsServiceCharge', ALL_PROFILES  - [TZUGFeRDProfile.XRechnung1,TZUGFeRDProfile.XRechnung]);
    Writer.WriteOptionalElementString('ram:Description', serviceCharge.Description);
    Writer.WriteElementString('ram:AppliedAmount', _formatDecimal(serviceCharge.Amount));
    if serviceCharge.Tax <> nil then
    begin
      Writer.WriteStartElement('ram:AppliedTradeTax');
      if serviceCharge.Tax.TypeCode.HasValue then
        Writer.WriteElementString('ram:TypeCode', TEnumExtensions<TZUGFeRDTaxTypes>.EnumToString(serviceCharge.Tax.TypeCode));
      if serviceCharge.Tax.CategoryCode.HasValue then
        Writer.WriteElementString('ram:CategoryCode', TEnumExtensions<TZUGFeRDTaxCategoryCodes>.EnumToString(serviceCharge.Tax.CategoryCode));
      Writer.WriteElementString('ram:RateApplicablePercent', _formatDecimal(serviceCharge.Tax.Percent));
      Writer.WriteEndElement();
    end;
    Writer.WriteEndElement();
  end;

  //  15. SpecifiedTradePaymentTerms (optional)
  //  The cardinality depends on the profile.
  case Descriptor.Profile of
    TZUGFeRDProfile.Unknown,
    TZUGFeRDProfile.Minimum: {do nothing};

    TZUGFeRDProfile.XRechnung:
    if (Descriptor.PaymentTermsList.Count > 0)
    or ((Descriptor.PaymentMeans<>Nil) and (Descriptor.PaymentMeans.SEPAMandateReference<>'')) then
    begin
      // in XRechnung there is only one SpecifiedTradePaymentTerms allowed

      var PaymentNotes: string := '';
      var FirstDueDate: ZUGFeRDNullable<TDateTime>;
      var NetDueDate: ZUGFeRDNullable<TDateTime>;

      for var PaymentTerms: TZUGFeRDPaymentTerms in Descriptor.PaymentTermsList do
      begin
        var PaymentNote: string;
        PaymentNote := FormatXRechnungPaymentText(PaymentTerms.Description);
        if PaymentNote<>'' then
          PaymentNote:= PaymentNote+#13#10;
        var EncodedTerm := FormatEncodedPaymentTerm(PaymentTerms, False);
        if EncodedTerm <> '' then
          PaymentNote := PaymentNote + EncodedTerm + #13#10;
        if PaymentNotes='' then
          PaymentNotes:= PaymentNote
        else
          PaymentNotes:= PaymentNotes + PaymentNote;
        // there can only be one DueDate and we use the first we find
        if PaymentTerms.DueDate.HasValue and Not(FirstDueDate.HasValue) then
          FirstDueDate:= PaymentTerms.DueDate;
        // BT-9 (Fälligkeitsdatum) bezeichnet die Nettofälligkeit; Skonto und Verzug haben einen gesetzten PaymentTermsType.
        if PaymentTerms.DueDate.HasValue and not PaymentTerms.PaymentTermsType.HasValue and not NetDueDate.HasValue then
          NetDueDate := PaymentTerms.DueDate;
      end;
      // Ohne eigenes Nettoziel bleibt das erste explizite DueDate erhalten, etwa bei vom Aufrufer typisiert angelegten Einträgen.
      if NetDueDate.HasValue then
        FirstDueDate := NetDueDate;
      Writer.WriteStartElement('ram:SpecifiedTradePaymentTerms');
      Writer.WriteOptionalElementString('ram:Description', PaymentNotes);
      if FirstDueDate.HasValue then
      begin
        Writer.WriteStartElement('ram:DueDateDateTime');
        _writeElementWithAttribute(Writer, 'udt:DateTimeString', 'format', '102', _formatDate(FirstDueDate.Value));
        Writer.WriteEndElement(); // !ram:DueDateDateTime
      end;

      // BT-89 is only required/allowed on DirectDebit (BR-DE-29)
      if (Descriptor.PaymentMeans<>Nil) and (Descriptor.PaymentMeans.SEPAMandateReference<>'')
      and (Descriptor.PaymentMeans.TypeCode in [TZUGFeRDPaymentMeansTypeCodes.DirectDebit, TZUGFeRDPaymentMeansTypeCodes.SEPADirectDebit]) then // BT-89 is only required/allowed on DirectDebit (BR-DE-29)
        Writer.WriteOptionalElementString('ram:DirectDebitMandateID', _descriptor.PaymentMeans.SEPAMandateReference);

      Writer.WriteEndElement();  // !ram:SpecifiedTradePaymentTerms
    end;

    TZUGFeRDProfile.Comfort:
    begin
      // EN16931 CII-SR-452/453: höchstens ein Zahlungsbedingungsblock mit einer Beschreibung.
      // https://github.com/ConnectingEurope/eInvoicing-EN16931/blob/master/cii/schematron/CII/EN16931-CII-syntax.sch
      // Nur die Ausgabe zusammenführen; die Liste und strukturierte Konditionen des Aufrufers bleiben erhalten.
      var PaymentNotes: string := '';
      var FirstDueDate: ZUGFeRDNullable<TDateTime>;
      var NetDueDate: ZUGFeRDNullable<TDateTime>;
      var MandateReference: string := '';
      for var PaymentTerms: TZUGFeRDPaymentTerms in Descriptor.PaymentTermsList do
      begin
        // Freitext bleibt Freitext; codierte Skonto-/Verzugszeilen entstehen aus den strukturierten Feldern.
        var PaymentNote: string := '';
        if Trim(PaymentTerms.Description) <> '' then
          PaymentNote := PaymentTerms.Description;
        var EncodedTerm := FormatEncodedPaymentTerm(PaymentTerms, True);
        if EncodedTerm <> '' then
        begin
          // Einen vorhandenen LF-/CRLF-Abschluss vor der Staffel nicht zur Leerzeile verdoppeln.
          if (PaymentNote <> '') and not PaymentNote.EndsWith(#10) then
            PaymentNote := PaymentNote + #13#10;
          PaymentNote := PaymentNote + EncodedTerm + #13#10;
        end;
        if PaymentNote <> '' then
        begin
          if (PaymentNotes <> '') and not PaymentNotes.EndsWith(#10) then
            PaymentNotes := PaymentNotes + #13#10;
          PaymentNotes := PaymentNotes + PaymentNote;
        end;
        if PaymentTerms.DueDate.HasValue and not FirstDueDate.HasValue then
          FirstDueDate := PaymentTerms.DueDate;
        if PaymentTerms.DueDate.HasValue and not PaymentTerms.PaymentTermsType.HasValue and not NetDueDate.HasValue then
          NetDueDate := PaymentTerms.DueDate;
      end;
      // BT-9 (Fälligkeitsdatum) bevorzugt das Nettoziel. Ohne eigenes Nettoziel bleibt das erste explizite DueDate erhalten,
      // etwa bei vom Aufrufer typisiert angelegten Einträgen. Fehlende Datumsangaben werden nicht berechnet.
      if NetDueDate.HasValue then
        FirstDueDate := NetDueDate;
      if Descriptor.PaymentMeans <> nil then
        MandateReference := Descriptor.PaymentMeans.SEPAMandateReference;
      if (PaymentNotes <> '') or FirstDueDate.HasValue or (Trim(MandateReference) <> '') then
      begin
        Writer.WriteStartElement('ram:SpecifiedTradePaymentTerms');
        Writer.WriteOptionalElementString('ram:Description', PaymentNotes);
        if FirstDueDate.HasValue then
        begin
          Writer.WriteStartElement('ram:DueDateDateTime');
          _writeElementWithAttribute(Writer, 'udt:DateTimeString', 'format', '102', _formatDate(FirstDueDate.Value));
          Writer.WriteEndElement(); // !ram:DueDateDateTime
        end;
        Writer.WriteOptionalElementString('ram:DirectDebitMandateID', MandateReference);
        Writer.WriteEndElement(); // !ram:SpecifiedTradePaymentTerms
      end;
    end;

    TZUGFeRDProfile.Extended:
    begin
      for var PaymentTerms: TZUGFeRDPaymentTerms in Descriptor.PaymentTermsList do
      begin
        Writer.WriteStartElement('ram:SpecifiedTradePaymentTerms');
        Writer.WriteOptionalElementString('ram:Description', PaymentTerms.Description);
        if PaymentTerms.DueDate.HasValue then
        begin
          Writer.WriteStartElement('ram:DueDateDateTime');
          _writeElementWithAttributeWithPrefix(Writer, 'udt:DateTimeString', 'format', '102', _formatDate(PaymentTerms.DueDate.Value));
          Writer.WriteEndElement(); // !ram:DueDateDateTime
        end;
        if (_descriptor.PaymentMeans <> nil) then
          Writer.WriteOptionalElementString('ram:DirectDebitMandateID', _descriptor.PaymentMeans.SEPAMandateReference);
        _writeOptionalAmount(Writer, 'ram:PartialPaymentAmount', paymentTerms.PartialPaymentAmount);
        if PaymentTerms.PaymentTermsType.HasValue then
        begin
          if PaymentTerms.PaymentTermsType = TZUGFeRDPaymentTermsType.Skonto then
            Writer.WriteStartElement('ram:ApplicableTradePaymentDiscountTerms')
          else
            Writer.WriteStartElement('ram:ApplicableTradePaymentPenaltyTerms');
          if PaymentTerms.MaturityDate.HasValue then
          begin
            Writer.WriteStartElement('ram:BasisDateTime');
            _writeElementWithAttributeWithPrefix(Writer, 'udt:DateTimeString', 'format', '102', _formatDate(PaymentTerms.MaturityDate.Value));
            Writer.WriteEndElement(); // !ram:BasisDateTime
          end;
          if paymentTerms.DueDays.HasValue then
            _writeElementWithAttributeWithPrefix(Writer, 'ram:BasisPeriodMeasure', 'unitCode', TEnumExtensions<TZUGFeRDQuantityCodes>.EnumToString(TZUGFeRDQuantityCodes.DAY), IntToStr(paymentTerms.DueDays.Value));
          _writeOptionalAmount(Writer, 'ram:BasisAmount', paymentTerms.BaseAmount); // forceCurrency false by default
          if paymentTerms.Percentage.HasValue then
            Writer.WriteOptionalElementString('ram:CalculationPercent', _formatDecimal(paymentTerms.Percentage));
          if PaymentTerms.PaymentTermsType = TZUGFeRDPaymentTermsType.Skonto then
            _writeOptionalAmount(Writer, 'ram:ActualDiscountAmount', paymentTerms.ActualAmount)
          else
            _writeOptionalAmount(Writer, 'ram:ActualPenaltyAmount', paymentTerms.ActualAmount);
          Writer.WriteEndElement(); // !ram:ApplicableTradePaymentDiscountTerms or  !ram:ApplicableTradePaymentPenaltyTerms
        end;
        Writer.WriteEndElement();
      end;
      if (_descriptor.PaymentTermsList.Count=0)
      and (_descriptor.PaymentMeans<>Nil) and (_descriptor.PaymentMeans.SEPAMandateReference<>'') then
      begin
        Writer.WriteStartElement('ram:SpecifiedTradePaymentTerms');
        Writer.WriteOptionalElementString('ram:DirectDebitMandateID', _descriptor.PaymentMeans.SEPAMandateReference);
        Writer.WriteEndElement();
      end;
    end;
  else
    for var PaymentTerms: TZUGFeRDPaymentTerms in Descriptor.PaymentTermsList do
    begin
      Writer.WriteStartElement('ram:SpecifiedTradePaymentTerms');
      Writer.WriteOptionalElementString('ram:Description', PaymentTerms.Description, ALL_PROFILES - [TZUGFeRDProfile.Minimum]);
      if (PaymentTerms.DueDate.HasValue) then
      begin
        Writer.WriteStartElement('ram:DueDateDateTime', ALL_PROFILES - [TZUGFeRDProfile.Minimum]);
        _writeElementWithAttribute(Writer, 'udt:DateTimeString', 'format', '102', _formatDate(PaymentTerms.DueDate.Value));
        Writer.WriteEndElement(); // !ram:DueDateDateTime
      end;
      if (_descriptor.PaymentMeans <> nil) then
        Writer.WriteOptionalElementString('ram:DirectDebitMandateID', _descriptor.PaymentMeans.SEPAMandateReference, ALL_PROFILES - [TZUGFeRDProfile.Minimum]);
      Writer.WriteEndElement(); // !ram:SpecifiedTradePaymentTerms
    end;
  end;

  //#region SpecifiedTradeSettlementHeaderMonetarySummation
  //  16. SpecifiedTradeSettlementHeaderMonetarySummation
  //Gesamtsummen auf Dokumentenebene
  WriteComment(Writer, options, TZUGFeRDInvoiceCommentConstants.SpecifiedTradeSettlementHeaderMonetarySummationComment);
  Writer.WriteStartElement('ram:SpecifiedTradeSettlementHeaderMonetarySummation');
  _writeAmount(Writer, 'ram:LineTotalAmount', Descriptor.LineTotalAmount, 0.0, 2, false, ALL_PROFILES-[TZUGFeRDProfile.Minimum]);                    // Summe der Nettobeträge aller Rechnungspositionen
  _writeOptionalAmount(Writer, 'ram:ChargeTotalAmount', Descriptor.ChargeTotalAmount, 2, false, ALL_PROFILES-[TZUGFeRDProfile.Minimum]);        // Summe der Zuschläge auf Dokumentenebene
  _writeOptionalAmount(Writer, 'ram:AllowanceTotalAmount', Descriptor.AllowanceTotalAmount, 2, false, ALL_PROFILES-[TZUGFeRDProfile.Minimum]);  // Summe der Abschläge auf Dokumentenebene

  if Descriptor.Profile = TZUGFeRDProfile.Extended then
    // there shall be no currency for tax basis total amount, see
    // https://github.com/stephanstapel/ZUGFeRD-csharp/issues/56#issuecomment-655525467
    _writeOptionalAmount(Writer, 'ram:TaxBasisTotalAmount', Descriptor.TaxBasisAmount, 2, false)   // Rechnungsgesamtbetrag ohne Umsatzsteuer
  else
    _writeOptionalAmount(Writer, 'ram:TaxBasisTotalAmount', Descriptor.TaxBasisAmount);   // Rechnungsgesamtbetrag ohne Umsatzsteuer
  _writeOptionalAmount(Writer, 'ram:TaxTotalAmount', Descriptor.TaxTotalAmount, 2, true);               // BT-110: Gesamtbetrag der Rechnungsumsatzsteuer in Rechnungswährung

  // BT-111: TaxTotalAmount in accounting currency, an dieselbe Bedingung geknüpft wie BT-6
  if writeAccountingCurrency then
  begin
    Writer.WriteStartElement('ram:TaxTotalAmount');
    Writer.WriteAttributeString('currencyID', TEnumExtensions<TZUGFeRDCurrencyCodes>.EnumToString(Descriptor.TaxCurrency.Value));
    Writer.WriteValue(_formatDecimal(Descriptor.TaxTotalAmountInAccountingCurrency.Value, 2));
    Writer.WriteEndElement(); // !ram:TaxTotalAmount
  end;

  _writeOptionalAmount(Writer, 'ram:RoundingAmount', Descriptor.RoundingAmount, 2, false,[TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung1,TZUGFeRDProfile.XRechnung]);  // RoundingAmount  //Rundungsbetrag
  _writeOptionalAmount(Writer, 'ram:GrandTotalAmount', Descriptor.GrandTotalAmount);                                // Rechnungsgesamtbetrag einschließlich Umsatzsteuer
  _writeOptionalAmount(Writer, 'ram:TotalPrepaidAmount', Descriptor.TotalPrepaidAmount);                            // Vorauszahlungsbetrag
  _writeOptionalAmount(Writer, 'ram:DuePayableAmount', Descriptor.DuePayableAmount);                                // Fälliger Zahlungsbetrag
  Writer.WriteEndElement(); // !ram:SpecifiedTradeSettlementMonetarySummation
  //#endregion

  for var invoiceReferencedDocument: TZUGFeRDInvoiceReferencedDocument in Descriptor.InvoiceReferencedDocuments do
  begin
    Writer.WriteStartElement('ram:InvoiceReferencedDocument',ALL_PROFILES-[TZUGFeRDProfile.Minimum]);
    Writer.WriteOptionalElementString('ram:IssuerAssignedID', InvoiceReferencedDocument.ID);
    Writer.WriteOptionalElementString('ram:TypeCode', TEnumExtensions<TZUGFeRDInvoiceType>.EnumToString(invoiceReferencedDocument.TypeCode), [TZUGFeRDProfile.Extended]); // BT-X-332
    if invoiceReferencedDocument.IssueDateTime.HasValue then
    begin
      Writer.WriteStartElement('ram:FormattedIssueDateTime');
      _writeElementWithAttribute(Writer, 'qdt:DateTimeString', 'format', '102', _formatDate(InvoiceReferencedDocument.IssueDateTime.Value));
      Writer.WriteEndElement(); // !ram:FormattedIssueDateTime
    end;
    Writer.WriteEndElement(); // !ram:InvoiceReferencedDocument
  end;

  //#region ReceivableSpecifiedTradeAccountingAccount
  // Detailinformationen zur Buchungsreferenz, BT-19-00
  for var tradeAccountingAccount : TZUGFeRDReceivableSpecifiedTradeAccountingAccount in Descriptor.ReceivableSpecifiedTradeAccountingAccounts do
    if tradeAccountingAccount.TradeAccountID<>'' then
    begin
      Writer.WriteStartElement('ram:ReceivableSpecifiedTradeAccountingAccount', ALL_PROFILES - [TZUGFeRDProfile.Minimum]);
      Writer.WriteStartElement('ram:ID');
      Writer.WriteValue(tradeAccountingAccount.TradeAccountID); // BT-19
      Writer.WriteEndElement(); // !ram:ID

      if tradeAccountingAccount.TradeAccountTypeCode.HasValue then
      begin
        Writer.WriteStartElement('ram:TypeCode', [TZUGFeRDProfile.Extended]);
        Writer.WriteValue(Integer(tradeAccountingAccount.TradeAccountTypeCode.Value).ToString);  // BT-X-290
        Writer.WriteEndElement(); // !ram:TypeCode
      end;

      Writer.WriteEndElement(); // !ram:ReceivableSpecifiedTradeAccountingAccount
      if not(Descriptor.Profile in [TZUGFeRDProfile.BasicWL, TZUGFeRDProfile.Extended]) then
        break;  // Only BasicWL and Extended allow multiple accounts
    end;

  //#region SpecifiedAdvancePayment
  //Vorauszahlungen / Anzahlungen, BG-X-45. Nur EXTENDED, 0..n.
  for var advancePayment: TZUGFeRDAdvancePayment in Descriptor.AdvancePayments do
  begin
    Writer.WriteStartElement('ram:SpecifiedAdvancePayment', [TZUGFeRDProfile.Extended]);

    _writeOptionalAmount(Writer, 'ram:PaidAmount', advancePayment.PaidAmount, 2, false, [TZUGFeRDProfile.Extended]);

    if advancePayment.FormattedReceivedDateTime.HasValue then
    begin
      Writer.WriteStartElement('ram:FormattedReceivedDateTime', [TZUGFeRDProfile.Extended]);
      Writer.WriteStartElement('qdt:DateTimeString');
      Writer.WriteAttributeString('format', '102');
      Writer.WriteValue(_formatDate(advancePayment.FormattedReceivedDateTime.Value));
      Writer.WriteEndElement(); // !qdt:DateTimeString
      Writer.WriteEndElement(); // !ram:FormattedReceivedDateTime
    end;

    for var includedTax: TZUGFeRDTax in advancePayment.IncludedTradeTaxes do
    begin
      Writer.WriteStartElement('ram:IncludedTradeTax', [TZUGFeRDProfile.Extended]);
      Writer.WriteOptionalElementString('ram:CalculatedAmount', _formatDecimal(includedTax.TaxAmount.Value));
      if includedTax.TypeCode.HasValue then
        Writer.WriteOptionalElementString('ram:TypeCode', TEnumExtensions<TZUGFeRDTaxTypes>.EnumToString(includedTax.TypeCode));
      if includedTax.CategoryCode.HasValue then
        Writer.WriteOptionalElementString('ram:CategoryCode', TEnumExtensions<TZUGFeRDTaxCategoryCodes>.EnumToString(includedTax.CategoryCode));
      Writer.WriteOptionalElementString('ram:RateApplicablePercent', _formatDecimal(includedTax.Percent));
      Writer.WriteEndElement(); // !ram:IncludedTradeTax
    end;

    if Assigned(advancePayment.InvoiceSpecifiedReferencedDocument) then
    begin
      Writer.WriteStartElement('ram:InvoiceSpecifiedReferencedDocument', [TZUGFeRDProfile.Extended]);
      Writer.WriteOptionalElementString('ram:IssuerAssignedID', advancePayment.InvoiceSpecifiedReferencedDocument.ID);
      if advancePayment.InvoiceSpecifiedReferencedDocument.TypeCode.HasValue then
        Writer.WriteOptionalElementString('ram:TypeCode',
          TEnumExtensions<TZUGFeRDInvoiceType>.EnumToString(
            advancePayment.InvoiceSpecifiedReferencedDocument.TypeCode));
      if advancePayment.InvoiceSpecifiedReferencedDocument.IssueDateTime.HasValue then
      begin
        Writer.WriteStartElement('ram:FormattedIssueDateTime');
        Writer.WriteStartElement('qdt:DateTimeString');
        Writer.WriteAttributeString('format', '102');
        Writer.WriteValue(_formatDate(advancePayment.InvoiceSpecifiedReferencedDocument.IssueDateTime.Value));
        Writer.WriteEndElement(); // !qdt:DateTimeString
        Writer.WriteEndElement(); // !ram:FormattedIssueDateTime
      end;
      Writer.WriteEndElement(); // !ram:InvoiceSpecifiedReferencedDocument
    end;

    Writer.WriteEndElement(); // !ram:SpecifiedAdvancePayment
  end;
  //#endregion

  //#endregion
  Writer.WriteEndElement(); // !ram:ApplicableHeaderTradeSettlement

  //#endregion

  Writer.WriteEndElement(); // !ram:SpecifiedSupplyChainTradeTransaction
  //#endregion

  Writer.WriteEndElement(); // !ram:Invoice
  Writer.WriteEndDocument();
  Writer.Flush();
  Writer.Free;

  _stream.Seek(streamPosition, soFromBeginning);
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._writeDocumentLevelSpecifiedTradeAllowanceCharge(_writer: TZUGFeRDProfileAwareXmlTextWriter; tradeAllowanceCharge: TZUGFeRDAbstractTradeAllowanceCharge);
begin
  if tradeAllowanceCharge=Nil then
    exit;

  Writer.WriteStartElement('ram:SpecifiedTradeAllowanceCharge', ALL_PROFILES - [TZUGFeRDProfile.Minimum]);
  Writer.WriteStartElement('ram:ChargeIndicator');  // BG-21-0
  Writer.WriteElementString('udt:Indicator', ifthen(tradeAllowanceCharge.ChargeIndicator,'true','false'));  // BG-21-1
  Writer.WriteEndElement(); // !ram:ChargeIndicator

  // TODO: SequenceNumeric, BT-X-268, Berechnungsreihenfolge

  if tradeAllowanceCharge.ChargePercentage.HasValue then
  begin
    Writer.WriteStartElement('ram:CalculationPercent'); // allowance: BT-94, charge: BT-101
    Writer.WriteValue(_formatDecimal(tradeAllowanceCharge.ChargePercentage));
    Writer.WriteEndElement();
  end;

  if tradeAllowanceCharge.BasisAmount.HasValue then
  begin
    Writer.WriteStartElement('ram:BasisAmount'); // allowance: BT-137, charge: BT-100
    Writer.WriteValue(_formatDecimal(tradeAllowanceCharge.BasisAmount));
    Writer.WriteEndElement();
  end;

  // TODO: BasisQuantity (+unitCode), BT-X-269, Basismenge des Rabatts

  Writer.WriteStartElement('ram:ActualAmount');  // BT-99
  Writer.WriteValue(_formatDecimal(tradeAllowanceCharge.ActualAmount, 2));
  Writer.WriteEndElement();

  if tradeAllowanceCharge is TZUGFeRDTradeAllowance then
  begin
    var allowance:= tradeAllowanceCharge as TZUGFeRDTradeAllowance;
    if allowance.ReasonCode.HasValue then
      Writer.WriteOptionalElementString('ram:ReasonCode', TEnumExtensions<TZUGFeRDAllowanceReasonCodes>.EnumToString(allowance.ReasonCode));
  end
  else
  if tradeAllowanceCharge is TZUGFeRDTradeCharge then
  begin
    var charge:= tradeAllowanceCharge as TZUGFeRDTradeCharge;
    if charge.ReasonCode.HasValue then
      Writer.WriteOptionalElementString('ram:ReasonCode', TEnumExtensions<TZUGFeRDChargeReasonCodes>.EnumToString(charge.ReasonCode));
  end;

  Writer.WriteOptionalElementString('ram:Reason', tradeAllowanceCharge.Reason);  // BT-97

  if tradeAllowanceCharge.Tax<> nil then
  begin
    Writer.WriteStartElement('ram:CategoryTradeTax');
    if tradeAllowanceCharge.Tax.TypeCode.HasValue then
      Writer.WriteElementString('ram:TypeCode', TEnumExtensions<TZUGFeRDTaxTypes>.EnumToString(tradeAllowanceCharge.Tax.TypeCode));
    Writer.WriteOptionalElementString('ram:ExemptionReason', tradeAllowanceCharge.Tax.ExemptionReason, [TZUGFeRDProfile.Extended]);
    if tradeAllowanceCharge.Tax.CategoryCode.HasValue then
      Writer.WriteElementString('ram:CategoryCode', TEnumExtensions<TZUGFeRDTaxCategoryCodes>.EnumToString(tradeAllowanceCharge.Tax.CategoryCode));
    if tradeAllowanceCharge.Tax.ExemptionReasonCode.HasValue then
      Writer.WriteOptionalElementString('ram:ExemptionReasonCode',
        TEnumExtensions<TZUGFeRDTaxExemptionReasonCodes>.EnumToString(tradeAllowanceCharge.Tax.ExemptionReasonCode), [TZUGFeRDProfile.Extended]);
    // BR-O-06 and BR-O-07 prohibit a VAT rate for document allowances and charges outside the scope of VAT.
    if not (tradeAllowanceCharge.Tax.CategoryCode.HasValue and (tradeAllowanceCharge.Tax.CategoryCode.Value = TZUGFeRDTaxCategoryCodes.O)) then
      Writer.WriteElementString('ram:RateApplicablePercent', _formatDecimal(tradeAllowanceCharge.Tax.Percent));
    Writer.WriteEndElement();
  end;
  Writer.WriteEndElement();
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._WriteItemLevelSpecifiedTradeAllowanceCharge(_writer: TZUGFeRDProfileAwareXmlTextWriter; specifiedTradeAllowanceCharge: TZUGFeRDAbstractTradeAllowanceCharge);
begin
  if specifiedTradeAllowanceCharge=Nil then
    exit;

  _writer.WriteStartElement('ram:SpecifiedTradeAllowanceCharge');
  //#region ChargeIndicator
  _writer.WriteStartElement('ram:ChargeIndicator');   // BG-28-0
  _writer.WriteElementString('udt:Indicator', ifthen(specifiedTradeAllowanceCharge.ChargeIndicator,'true','false'));  // BG-28-1
  _writer.WriteEndElement(); // !ram:ChargeIndicator
  //#endregion

  //#region ChargePercentage
  if specifiedTradeAllowanceCharge.ChargePercentage.HasValue then
  begin
    _writer.WriteStartElement('ram:CalculationPercent');  // allowance: BT-138, charge: BT-143
    _writer.WriteValue(_formatDecimal(specifiedTradeAllowanceCharge.ChargePercentage, 2));
    _writer.WriteEndElement();
  end;
  //#endregion

  //#region BasisAmount
  if specifiedTradeAllowanceCharge.BasisAmount.HasValue then
  begin
    // according to CII-SR-123 not in XRechnung for *Applied*TradeAllowanceCharge  but valid for *Specified*TradeAllowanceCharge!
    _writer.WriteStartElement('ram:BasisAmount', ALL_PROFILES-[TZUGFeRDProfile.Basic]); // BT-137, BT-142
    _writer.WriteValue(_formatDecimal(specifiedTradeAllowanceCharge.BasisAmount, 2));
    _writer.WriteEndElement();
  end;
  //#endregion

  //#region ActualAmount
  _writer.WriteStartElement('ram:ActualAmount');
  _writer.WriteValue(_formatDecimal(specifiedTradeAllowanceCharge.ActualAmount, 2));
  _writer.WriteEndElement();
  //#endregion

  if specifiedTradeAllowanceCharge is TZUGFeRDTradeAllowance then
  begin
    var allowance:= specifiedTradeAllowanceCharge as TZUGFeRDTradeAllowance;
    if allowance.ReasonCode.HasValue then
      Writer.WriteOptionalElementString('ram:ReasonCode', TEnumExtensions<TZUGFeRDAllowanceReasonCodes>.EnumToString(allowance.ReasonCode));  // BT-140
  end
  else
  if specifiedTradeAllowanceCharge is TZUGFeRDTradeCharge then
  begin
    var charge:= specifiedTradeAllowanceCharge as TZUGFeRDTradeCharge;
    if charge.ReasonCode.HasValue then
      Writer.WriteOptionalElementString('ram:ReasonCode', TEnumExtensions<TZUGFeRDChargeReasonCodes>.EnumToString(charge.ReasonCode)); // BT-145
  end;

  // according to CII-SR-123 not in XRechnung for *Applied*TradeAllowanceCharge  but valid for *Specified*TradeAllowanceCharge!
  _writer.WriteOptionalElementString('ram:Reason', specifiedTradeAllowanceCharge.Reason);   // BT-139, BT-144

  _writer.WriteEndElement(); // !ram:SpecifiedTradeAllowanceCharge
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._WriteItemLevelAppliedTradeAllowanceCharge(_writer: TZUGFeRDProfileAwareXmlTextWriter; tradeAllowanceCharge: TZUGFeRDAbstractTradeAllowanceCharge);
begin
  if tradeAllowanceCharge=nil then
    exit;

  _writer.WriteStartElement('ram:AppliedTradeAllowanceCharge');

  //#region ChargeIndicator
  _writer.WriteStartElement('ram:ChargeIndicator');
  _writer.WriteElementString('udt:Indicator', ifthen(tradeAllowanceCharge.ChargeIndicator,'true','false'));
  _writer.WriteEndElement(); // !ram:ChargeIndicator
  //#endregion

  //#region ChargePercentage
  if tradeAllowanceCharge.ChargePercentage.HasValue then
  begin
    _writer.WriteStartElement('ram:CalculationPercent', [TZUGFeRDProfile.Extended]);  // not in XRechnung, according to CII-SR-122
    _writeOptionalAdaptiveValue(_writer, tradeAllowanceCharge.ChargePercentage.Value, 2, 4); // BT-X-34
    _writer.WriteEndElement();
  end;
  //#endregion

  //#region BasisAmount
  if tradeAllowanceCharge.BasisAmount.HasValue then
  begin
    _writer.WriteStartElement('ram:BasisAmount', [TZUGFeRDProfile.Extended]); // not in XRechnung, according to CII-SR-123
    _writeOptionalAdaptiveValue(_writer, tradeAllowanceCharge.BasisAmount, 2, 4); // BT-X-35
    _writer.WriteEndElement();
  end;
  //#endregion

  //#region ActualAmount
  _writer.WriteStartElement('ram:ActualAmount');
  _writeOptionalAdaptiveValue(_writer, tradeAllowanceCharge.ActualAmount, 2, 4);  // BT-147
  _writer.WriteEndElement();
  //#endregion

  if tradeAllowanceCharge is TZUGFeRDTradeAllowance then
  begin
    var allowance:= tradeAllowanceCharge as TZUGFeRDTradeAllowance;
    if allowance.ReasonCode.HasValue then
      Writer.WriteOptionalElementString('ram:ReasonCode', TEnumExtensions<TZUGFeRDAllowanceReasonCodes>.EnumToString(allowance.ReasonCode), [TZUGFeRDProfile.Extended]);
  end
  else
  if tradeAllowanceCharge is TZUGFeRDTradeCharge then
  begin
    var charge:= tradeAllowanceCharge as TZUGFeRDTradeCharge;
    if charge.ReasonCode.HasValue then
      Writer.WriteOptionalElementString('ram:ReasonCode', TEnumExtensions<TZUGFeRDChargeReasonCodes>.EnumToString(charge.ReasonCode), [TZUGFeRDProfile.Extended]);
  end;

  _writer.WriteOptionalElementString('ram:Reason', tradeAllowanceCharge.Reason, [TZUGFeRDProfile.Extended]);

  _writer.WriteEndElement(); // !AppliedTradeAllowanceCharge
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._writeAdditionalReferencedDocument(
  _writer: TZUGFeRDProfileAwareXmlTextWriter;
  document: TZUGFeRDAdditionalReferencedDocument; profile: TZUGFeRDProfiles; parentElement: string);
begin
  if document.ID='' then
    exit;

  _writer.WriteStartElement('ram:AdditionalReferencedDocument', profile);
  _writer.WriteOptionalElementString('ram:IssuerAssignedID', document.ID);

  var subProfile:= profile;
  if (parentElement='BT-18-00') or (parentElement='BG-24') then
    subProfile:= [TZUGFeRDProfile.Comfort, TZUGFeRDProfile.Extended, TZUGFeRDProfile.XRechnung]
  else
  if parentElement='BG-X-3' then
    subProfile:= [TZUGFeRDProfile.Extended];
  if (parentElement='BG-24') or (parentElement='BG-X-3') then
    _writer.WriteOptionalElementString('ram:URIID', document.URIID, subProfile);  // BT-124, BT-X-28
  if parentElement='BG-X-3' then
    _writer.WriteOptionalElementString('ram:LineID', document.LineID, subProfile);  // BT-X-29

  if document.TypeCode.HasValue then
    _writer.WriteElementString('ram:TypeCode', TEnumExtensions<TZUGFeRDAdditionalReferencedDocumentTypeCode>.EnumToString(document.TypeCode));
  if document.ReferenceTypeCode.HasValue then
    if (((parentElement = 'BT-18-00') or (parentElement = 'BT-128-00')) and (document.TypeCode = TZUGFeRDAdditionalReferencedDocumentTypeCode.InvoiceDataSheet)) // CII-DT-024: ReferenceTypeCode is only allowed in BT-18-00 and BT-128-00 for InvoiceDataSheet
    or (parentElement = 'BG-X-3') then
      _writer.WriteElementString('ram:ReferenceTypeCode', TEnumExtensions<TZUGFeRDReferenceTypeCodes>.EnumToString(document.ReferenceTypeCode));  // BT-128-1, BT-18-1, BT-X-32
  if (parentElement = 'BG-24') or (parentElement = 'BG-X-3') then
    _writer.WriteOptionalElementString('ram:Name', document.Name, subProfile);
  if (document.AttachmentBinaryObject <> nil) and (document.AttachmentBinaryObject.Size > 0) then
  begin
    _writer.WriteStartElement('ram:AttachmentBinaryObject', subProfile);  // BT-125, BT-X-31
    _writer.WriteAttributeString('filename', document.Filename);
    _writer.WriteAttributeString('mimeCode', TZUGFeRDMimeTypeMapper.GetMimeType(document.Filename));
    _writer.WriteValue(TZUGFeRDHelper.GetDataAsBase64(document.AttachmentBinaryObject));
    _writer.WriteEndElement(); // !AttachmentBinaryObject()
  end;

  if document.IssueDateTime.HasValue then
  begin
    _writer.WriteStartElement('ram:FormattedIssueDateTime', [TZUGFeRDProfile.Extended]);
    _writer.WriteStartElement('qdt:DateTimeString');
    _writer.WriteAttributeString('format', '102');
    _writer.WriteValue(_formatDate(document.IssueDateTime.Value));
    _writer.WriteEndElement(); // !udt:DateTimeString
    _writer.WriteEndElement(); // !ram:IssueDateTime
  end;

  _writer.WriteEndElement(); // !ram:AdditionalReferencedDocument
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._writeOptionalAdaptiveValue (writer: TZUGFeRDProfileAwareXmlTextWriter; value: ZUGFeRDNullable<Currency>; numDecimals: Integer = 2;  maxnumDecimals: Integer = 4; profile : TZUGFeRDProfiles = TZUGFERDPROFILES_DEFAULT);
begin
  if value.HasValue then
  begin
    var rounded: Currency := SimpleRoundTo(value.Value, -numDecimals); // AwayFromZero, numDecmals Nachkommastellen, "-numDecimals" ist korrekt!
    if value.Value=rounded then
      writer.WriteValue(_formatDecimal(value.Value, numDecimals))
    else
      writer.WriteValue(_formatDecimal(value.Value, maxNumDecimals))
  end
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._writeOptionalAdaptiveAmount(
  _writer: TZUGFeRDProfileAwareXmlTextWriter; _tagName: string;
  _value: ZUGFeRDNullable<Currency>;
  _numDecimals: Integer;
  _maxnumDecimals: Integer;
  _forceCurrency: boolean;
   profile : TZUGFeRDProfiles);
begin
  if _value.HasValue then
  begin
    _writer.WriteStartElement(_tagName, profile);
    if _forceCurrency then
      _writer.WriteAttributeString('currencyID', TEnumExtensions<TZUGFeRDCurrencyCodes>.EnumToString(Descriptor.Currency));
    _writeOptionalAdaptiveValue(_writer, _value, _numDecimals, _maxNumDecimals);
    writer.WriteEndElement; // !tagName
  end
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._writeOptionalAmount(
  _writer: TZUGFeRDProfileAwareXmlTextWriter; tagName: string;
  value: ZUGFeRDNullable<Currency>;
  numDecimals: Integer; forceCurrency: Boolean; profile : TZUGFeRDProfiles);
begin
  if value.HasValue then // && (value.Value != decimal.MinValue))
  begin
    _writer.WriteStartElement(tagName,profile);
    if forceCurrency then
      _writer.WriteAttributeString('currencyID', TEnumExtensions<TZUGFeRDCurrencyCodes>.EnumToString(Descriptor.Currency));
    _writer.WriteValue(_formatDecimal(value.Value, numDecimals));
    _writer.WriteEndElement; // !tagName
  end;
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._writeAmount(
  _writer: TZUGFeRDProfileAwareXmlTextWriter; tagName: string;
  value: ZUGFeRDNullable<Currency>;
  defaultValue: Currency;
  numDecimals: Integer; forceCurrency: Boolean; profile : TZUGFeRDProfiles);
begin
  _writer.WriteStartElement(tagName, profile);
  if forceCurrency then
    _writer.WriteAttributeString('currencyID', TEnumExtensions<TZUGFeRDCurrencyCodes>.EnumToString(Descriptor.Currency));
  if value.HasValue then
    _writer.WriteValue(_formatDecimal(value.Value, numDecimals))
  else
    _writer.WriteValue(_formatDecimal(defaultValue, numDecimals));
  _writer.WriteEndElement; // !tagName
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._writeElementWithAttribute(
  _writer : TZUGFeRDProfileAwareXmlTextWriter;
  tagName : String; attributeName : String;
  attributeValue : String; nodeValue: String;
  profile: TZUGFeRDProfiles);
begin
  _writer.WriteStartElement(tagName,profile);
  _writer.WriteAttributeString(attributeName, attributeValue);
  _writer.WriteValue(nodeValue);
  _writer.WriteEndElement(); // !tagName
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._writeElementWithAttributeWithPrefix(
  _writer : TZUGFeRDProfileAwareXmlTextWriter;
  tagName : String; attributeName : String;
  attributeValue : String; nodeValue: String;
  profile: TZUGFeRDProfiles);
begin
  _writer.WriteStartElement(tagName,profile);
  _writer.WriteAttributeString(attributeName, attributeValue);
  _writer.WriteValue(nodeValue);
  _writer.WriteEndElement(); // !tagName
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._writeOptionalTaxes(_writer : TZUGFeRDProfileAwareXmlTextWriter; options: TZUGFeRDInvoiceFormatOptions);
begin
  for var tax : TZUGFeRDTax in Descriptor.Taxes do
  begin
    WriteComment(writer, options, TZUGFeRDInvoiceCommentConstants.ApplicableTradeTaxComment);
    _writer.WriteStartElement('ram:ApplicableTradeTax');

    _writer.WriteStartElement('ram:CalculatedAmount');
    _writer.WriteValue(_formatDecimal(tax.TaxAmount.Value));
    _writer.WriteEndElement(); // !CalculatedAmount

    _writer.WriteElementString('ram:TypeCode', TEnumExtensions<TZUGFeRDTaxTypes>.EnumToString(tax.TypeCode));

    // BR-Z-10: bei Steuerkategorie Z (Nullsatz) darf kein Befreiungsgrund stehen
    if (not tax.CategoryCode.HasValue) or (tax.CategoryCode.Value <> TZUGFeRDTaxCategoryCodes.Z) then
      _writer.WriteOptionalElementString('ram:ExemptionReason', tax.ExemptionReason);

    _writer.WriteStartElement('ram:BasisAmount');
    _writer.WriteValue(_formatDecimal(tax.BasisAmount));
    _writer.WriteEndElement(); // !BasisAmount

    if tax.LineTotalBasisAmount.HasValue and (tax.LineTotalBasisAmount <> 0.0)  then
    begin
      _writer.WriteStartElement('ram:LineTotalBasisAmount', [TZUGFeRDProfile.Extended]);
      _writer.WriteValue(_formatDecimal(tax.LineTotalBasisAmount));
      _writer.WriteEndElement(); // !LineTotalBasisAmount
    end;

    if tax.AllowanceChargeBasisAmount.HasValue and (tax.AllowanceChargeBasisAmount <> 0.0) then
    begin
      _writer.WriteStartElement('ram:AllowanceChargeBasisAmount', [TZUGFeRDProfile.Extended]);
      _writer.WriteValue(_formatDecimal(tax.AllowanceChargeBasisAmount));
      _writer.WriteEndElement(); // !AllowanceChargeBasisAmount
    end;

    if tax.CategoryCode.HasValue then
      _writer.WriteElementString('ram:CategoryCode', TEnumExtensions<TZUGFeRDTaxCategoryCodes>.EnumToString(tax.CategoryCode));
    // BR-Z-10: bei Steuerkategorie Z (Nullsatz) darf kein Befreiungsgrund stehen
    if tax.ExemptionReasonCode.HasValue and
       ((not tax.CategoryCode.HasValue) or (tax.CategoryCode.Value <> TZUGFeRDTaxCategoryCodes.Z)) then
      _writer.WriteElementString('ram:ExemptionReasonCode', TEnumExtensions<TZUGFeRDTaxExemptionReasonCodes>.EnumToString(tax.ExemptionReasonCode));
    if tax.TaxPointDate.HasValue then
    begin
      _writer.WriteStartElement('ram:TaxPointDate');
      _writer.WriteStartElement('udt:DateString');
      _writer.WriteAttributeString('format', '102');
      _writer.WriteValue(_formatDate(tax.TaxPointDate.Value));
      _writer.WriteEndElement(); // !udt:DateString
      _writer.WriteEndElement(); // !TaxPointDate
    end
    else if tax.DueDateTypeCode.HasValue then
      _writer.WriteElementString('ram:DueDateTypeCode', TEnumExtensions<TZUGFeRDDateTypeCodes>.EnumToString(tax.DueDateTypeCode));

    _writer.WriteElementString('ram:RateApplicablePercent', _formatDecimal(tax.Percent));
    _writer.WriteEndElement(); // !ApplicableTradeTax
  end;
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._writeNotes(_writer : TZUGFeRDProfileAwareXmlTextWriter; notes : TObjectList<TZUGFeRDNote>; profile: TZUGFeRDProfiles);
begin
  for var note : TZUGFeRDNote in notes do
  begin
    _writer.WriteStartElement('ram:IncludedNote', profile);
    if note.ContentCode.HasValue then
      _writer.WriteElementString('ram:ContentCode', TEnumExtensions<TZUGFeRDContentCodes>.EnumToString(note.ContentCode), [TZUGFeRDProfile.Extended]);
    _writer.WriteOptionalElementString('ram:Content', note.Content);
    if note.SubjectCode.HasValue then
      _writer.WriteElementString('ram:SubjectCode', TEnumExtensions<TZUGFeRDSubjectCodes>.EnumToString(note.SubjectCode));
    _writer.WriteEndElement();
  end;
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._writeOptionalLegalOrganization(
  _writer : TZUGFeRDProfileAwareXmlTextWriter;
  legalOrganizationTag : String;
  legalOrganization : TZUGFeRDLegalOrganization;
  partyType : TZUGFeRDPartyTypes = TZUGFeRDPartyTypes.Unknown);
begin
  if legalOrganization = nil then
    exit;

  case partyType of
    TZUGFeRDPartyTypes.SellerTradeParty: ; // all profiles
    TZUGFeRDPartyTypes.BuyerTradeParty: ; // all profiles
    TZUGFeRDPartyTypes.ShipToTradeParty: if Descriptor.Profile = TZUGFeRDProfile.Minimum then exit; // // it is also possible to add ShipToTradeParty() to a LineItem. In this case, the correct profile filter is different!
    TZUGFeRDPartyTypes.PayeeTradeParty: if Descriptor.Profile = TZUGFeRDProfile.Minimum then exit; // BT-61 / BT-X-508-00
    TZUGFeRDPartyTypes.BuyerAgentTradeParty,
    TZUGFeRDPartyTypes.BuyerTaxRepresentativeTradeParty,
    TZUGFeRDPartyTypes.InvoiceeTradeParty,
    TZUGFeRDPartyTypes.InvoicerTradeParty,
    TZUGFeRDPartyTypes.PayerTradeParty,
    TZUGFeRDPartyTypes.ProductEndUserTradeParty,
    TZUGFeRDPartyTypes.SalesAgentTradeParty,
    TZUGFeRDPartyTypes.ShipFromTradeParty,
    TZUGFeRDPartyTypes.UltimateShipToTradeParty:
      if Descriptor.Profile<>TZUGFeRDProfile.Extended then
        exit;
  else
    exit;
  end;

  writer.WriteStartElement(legalOrganizationTag, [Descriptor.Profile]);
  if (legalOrganization.ID <> nil) and (legalOrganization.ID.ID <> '') then
  begin
    if legalOrganization.ID.SchemeID.HasValue and (TEnumExtensions<TZUGFeRDGlobalIDSchemeIdentifiers>.EnumToString(legalOrganization.ID.SchemeID)<> '') then
    begin
      writer.WriteStartElement('ram:ID');
      writer.WriteAttributeString('schemeID', TEnumExtensions<TZUGFeRDGlobalIDSchemeIdentifiers>.EnumToString(legalOrganization.ID.SchemeID));
      writer.WriteValue(legalOrganization.ID.ID);
      writer.WriteEndElement();
    end
    else
      writer.WriteElementString('ram:ID', legalOrganization.ID.ID);
  end;

  // filter according to https://github.com/stephanstapel/ZUGFeRD-csharp/pull/221
  if (Descriptor.Profile = TZUGFeRDProfile.Extended)
  or ((partyType = TZUGFeRDPartyTypes.SellerTradeParty) and (Descriptor.Profile <> TZUGFeRDProfile.Minimum))
  or ((partyType = TZUGFeRDPartyTypes.BuyerTradeParty) and (Descriptor.Profile in [TZUGFeRDProfile.Comfort, TZUGFeRDProfile.XRechnung1, TZUGFeRDProfile.XRechnung, TZUGFeRDProfile.Extended])) then
    writer.WriteOptionalElementString('ram:TradingBusinessName', legalOrganization.TradingBusinessName, [Descriptor.Profile]);
  writer.WriteEndElement();
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._writeOptionalParty(
  _writer: TZUGFeRDProfileAwareXmlTextWriter;
  partyType : TZUGFeRDPartyTypes;
  party : TZUGFeRDParty;
  profile: TZUGFeRDProfiles = [TZUGFeRDProfile.Unknown];
  contact : TZUGFeRDContact = nil;
  electronicAddress : TZUGFeRDElectronicAddress = nil;
  taxRegistrations : TObjectList<TZUGFeRDTaxRegistration> = nil);
begin
  if party = nil then
    exit;

  case partyType of
    TZUGFeRDPartyTypes.SellerTradeParty:                  writer.WriteStartElement('ram:SellerTradeParty', Profile);
    TZUGFeRDPartyTypes.SellerTaxRepresentativeTradeParty: writer.WriteStartElement('ram:SellerTaxRepresentativeTradeParty', Profile);
    TZUGFeRDPartyTypes.BuyerTradeParty:                   writer.WriteStartElement('ram:BuyerTradeParty', Profile);
    TZUGFeRDPartyTypes.ShipToTradeParty:                  writer.WriteStartElement('ram:ShipToTradeParty', Profile);
    TZUGFeRDPartyTypes.UltimateShipToTradeParty:          writer.WriteStartElement('ram:UltimateShipToTradeParty', Profile);
    TZUGFeRDPartyTypes.ShipFromTradeParty:                writer.WriteStartElement('ram:ShipFromTradeParty', Profile);
    TZUGFeRDPartyTypes.InvoiceeTradeParty:                writer.WriteStartElement('ram:InvoiceeTradeParty', Profile);
    TZUGFeRDPartyTypes.PayeeTradeParty:                   writer.WriteStartElement('ram:PayeeTradeParty', Profile);
    TZUGFeRDPartyTypes.PayerTradeParty:                   writer.WriteStartElement('ram:PayerTradeParty', Profile);
    TZUGFeRDPartyTypes.SalesAgentTradeParty:              writer.WriteStartElement('ram:SalesAgentTradeParty', Profile);
    TZUGFeRDPartyTypes.BuyerTaxRepresentativeTradeParty:  writer.WriteStartElement('ram:BuyerTaxRepresentativeTradeParty', Profile);
    TZUGFeRDPartyTypes.ProductEndUserTradeParty:          writer.WriteStartElement('ram:ProductEndUserTradeParty', Profile);
    TZUGFeRDPartyTypes.BuyerAgentTradeParty:              writer.WriteStartElement('ram:BuyerAgentTradeParty', Profile);
    TZUGFeRDPartyTypes.InvoicerTradeParty:                writer.WriteStartElement('ram:InvoicerTradeParty', Profile);
  else
    exit;
  end;

  if (Party.ID <> nil) and (Party.ID.ID <> '') then
    writer.WriteOptionalElementString('ram:ID', party.ID.ID);

  if (party.GlobalID <> nil) and (party.GlobalID.ID <> '') and party.GlobalID.SchemeID.HasValue then
  begin
    writer.WriteStartElement('ram:GlobalID');
    writer.WriteAttributeString('schemeID', TEnumExtensions<TZUGFeRDGlobalIDSchemeIdentifiers>.EnumToString(party.GlobalID.SchemeID));
    writer.WriteValue(party.GlobalID.ID);
    writer.WriteEndElement();
  end;

  writer.WriteOptionalElementString('ram:Name', party.Name);
  writer.WriteOptionalElementString('ram:Description', Party.Description, [TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung1, TZUGFeRDProfile.XRechnung]);

  _writeOptionalLegalOrganization(writer, 'ram:SpecifiedLegalOrganization', party.SpecifiedLegalOrganization, partyType);
  _writeOptionalContact(writer, 'ram:DefinedTradeContact', contact, [TZUGFeRDProfile.Comfort,TZUGFeRDProfile.Extended,TZUGFeRDProfile.XRechnung1,TZUGFeRDProfile.XRechnung], partyType);

  // spec 2.3 says: Minimum/BuyerTradeParty does not include PostalTradeAddress
  if (Descriptor.Profile = TZUGFeRDProfile.Extended) or (partyType In [TZUGFeRDPartyTypes.BuyerTradeParty, TZUGFeRDPartyTypes.SellerTradeParty, TZUGFeRDPartyTypes.SellerTaxRepresentativeTradeParty, TZUGFeRDPartyTypes.BuyerTaxRepresentativeTradeParty, TZUGFeRDPartyTypes.ShipToTradeParty, TZUGFeRDPartyTypes.ShipToTradeParty, TZUGFeRDPartyTypes.UltimateShipToTradeParty, TZUGFeRDPartyTypes.SalesAgentTradeParty]) then
  begin
    writer.WriteStartElement('ram:PostalTradeAddress');
    writer.WriteOptionalElementString('ram:PostcodeCode', party.Postcode); //buyer: BT-53
    writer.WriteOptionalElementString('ram:LineOne', ifthen(party.Street2 <> '', party.Street2, ifthen(party.ContactName <> '', party.ContactName, party.Street))); //buyer: BT-50
    if (party.Street2 <> '') or (party.ContactName <> '') then
      writer.WriteOptionalElementString('ram:LineTwo', party.Street); //buyer: BT-51

    writer.WriteOptionalElementString('ram:LineThree', party.AddressLine3); //buyer: BT-163
    writer.WriteOptionalElementString('ram:CityName', party.City); //buyer: BT-52
    if party.Country.HasValue then
      writer.WriteElementString('ram:CountryID', TEnumExtensions<TZUGFeRDCountryCodes>.EnumToString(party.Country)); //buyer: BT-55
    writer.WriteOptionalElementString('ram:CountrySubDivisionName', party.CountrySubdivisionName); // BT-79
    writer.WriteEndElement(); // !PostalTradeAddress
  end;

  if (electronicAddress <> nil) then
  begin
    if (ElectronicAddress.Address<>'') then
    begin
      writer.WriteStartElement('ram:URIUniversalCommunication');
      writer.WriteStartElement('ram:URIID');
      writer.WriteAttributeString('schemeID', TEnumExtensions<TZUGFeRDElectronicAddressSchemeIdentifiers>.EnumToString(electronicAddress.ElectronicAddressSchemeID));
      writer.WriteValue(electronicAddress.Address);
      writer.WriteEndElement();
      writer.WriteEndElement();
    end;
  end;

  if (taxRegistrations <> nil) then
  begin
      // for seller: BT-31
      // for buyer : BT-48
    for var _reg : TZUGFeRDTaxRegistration in taxRegistrations do
    begin
      if _reg.No <> '' then
      begin
        // FC allowed only in Comfort, Extended and XRechnung Profile for TZUGFeRDPartyTypes.SellerTradeParty (and TODO: TZUGFeRDPartyTypes.ItemSellerTradeParty)
        if (_reg.SchemeID=TZUGFeRDTaxRegistrationSchemeID.VA)
        or ((_reg.SchemeID=TZUGFeRDTaxRegistrationSchemeID.FC) and (partyType In [TZUGFeRDPartyTypes.SellerTradeParty]) and (Descriptor.Profile in PROFILE_COMFORT_EXTENDED_XRECHNUNG)) then
        begin
          writer.WriteStartElement('ram:SpecifiedTaxRegistration');
          writer.WriteStartElement('ram:ID');
          writer.WriteAttributeString('schemeID', TEnumExtensions<TZUGFeRDTaxRegistrationSchemeID>.EnumToString(_reg.SchemeID));
          writer.WriteValue(_reg.No);
          writer.WriteEndElement();
          writer.WriteEndElement();
        end;
      end;
    end;
  end;
  writer.WriteEndElement(); // !*TradeParty
end;

procedure TZUGFeRDInvoiceDescriptor23CIIWriter._writeOptionalContact(
  _writer: TZUGFeRDProfileAwareXmlTextWriter; contactTag : String;
  contact : TZUGFeRDContact; profile : TZUGFeRDProfiles; partyType: TZUGFeRDPartyTypes);
begin
  if contact = nil then
    exit;

  // BG-X-26 erweitert den Leistungsempfänger nur in EXTENDED um Kontaktdaten.
  if (partyType = TZUGFeRDPartyTypes.ShipToTradeParty) and (Descriptor.Profile <> TZUGFeRDProfile.Extended) then
    exit;

  _writer.WriteStartElement(contactTag,profile);

  // PersonName und DepartmentName bilden bei Verkäufer und Käufer denselben BT ab und dürfen nach CII-SR-465/466 nicht gemeinsam vorkommen.
  if partyType in [TZUGFeRDPartyTypes.SellerTradeParty, TZUGFeRDPartyTypes.BuyerTradeParty] then
  begin
    if contact.Name <> '' then
      _writer.WriteOptionalElementString('ram:PersonName', contact.Name)
    else
      _writer.WriteOptionalElementString('ram:DepartmentName', contact.OrgUnit);
  end
  else
  begin
    _writer.WriteOptionalElementString('ram:PersonName', contact.Name);
    _writer.WriteOptionalElementString('ram:DepartmentName', contact.OrgUnit);
  end;

  if (contact.PhoneNo <> '') then
  begin
    _writer.WriteStartElement('ram:TelephoneUniversalCommunication');
    _writer.WriteElementString('ram:CompleteNumber', contact.PhoneNo);
    _writer.WriteEndElement();
  end;

  if (contact.FaxNo <> '') then
  begin
    _writer.WriteStartElement('ram:FaxUniversalCommunication',[TZUGFeRDProfile.Extended]);
    _writer.WriteElementString('ram:CompleteNumber', contact.FaxNo);
    _writer.WriteEndElement();
  end;

  if (contact.EmailAddress <> '') then
  begin
    _writer.WriteStartElement('ram:EmailURIUniversalCommunication');
    _writer.WriteElementString('ram:URIID', contact.EmailAddress);
    _writer.WriteEndElement();
  end;

  _writer.WriteEndElement();
end;

(*
function TZUGFeRDInvoiceDescriptor23CIIWriter._translateInvoiceType(type_ : TZUGFeRDInvoiceType) : String;
begin
  case type_ of
    SelfBilledInvoice,
    Invoice: Result := 'RECHNUNG';
    SelfBilledCreditNote,
    CreditNote: Result := 'GUTSCHRIFT';
    DebitNote: Result := 'BELASTUNGSANZEIGE';
    DebitnoteRelatedToFinancialAdjustments: Result := 'WERTBELASTUNG';
    PartialInvoice: Result := 'TEILRECHNUNG';
    PrepaymentInvoice: Result := 'VORAUSZAHLUNGSRECHNUNG';
    InvoiceInformation: Result := 'KEINERECHNUNG';
    Correction,
    CorrectionOld: Result := 'KORREKTURRECHNUNG';
    else Result := '';
  end;
end;
*)

function TZUGFeRDInvoiceDescriptor23CIIWriter.Validate(
  _descriptor: TZUGFeRDInvoiceDescriptor; _throwExceptions: Boolean): Boolean;
begin
  // Dieselben Regeln wie über den Dispatcher TZUGFeRDInvoiceDescriptor23Writer;
  // vorher lieferte die Methode konstant false und Save(filename) schrieb keine Datei.
  Result := ValidateVersion23(_descriptor, _throwExceptions);
end;

end.
