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

unit intf.XRechnungUBLTests.UnitTests;

interface

uses
  DUnitX.TestFramework,
  intf.ZUGFeRDTestBase,
  intf.ZUGFeRDInvoiceDescriptor;

type
  [TestFixture]
  TXRechnungUBLTests = class(TZUGFeRDTestBase)
  private
    /// <summary>
    /// Writes an XRechnung invoice to UBL and returns the UTF-8 XML.
    /// </summary>
    function SaveAsUBL(Descriptor: TZUGFeRDInvoiceDescriptor): string;
    /// <summary>
    /// Verifies that a non-positive BT-149 is rejected before a calculated
    /// BT-131 can be written.
    /// </summary>
    procedure AssertLineExtensionAmountCalculationRejectsBaseQuantity(const UnitQuantity: Currency);
  public
    [Test]
    procedure TestParentLineId;
    [Test]
    procedure TestLineExtensionAmountIsCalculatedWhenMissing;
    [Test]
    procedure TestCalculatedLineExtensionAmountIncludesLineLevelAdjustments;
    [Test]
    procedure TestLineExtensionAmountCalculationRequiresNetUnitPrice;
    [Test]
    procedure TestLineExtensionAmountCalculationRejectsZeroBaseQuantity;
    [Test]
    procedure TestLineExtensionAmountCalculationRejectsNegativeBaseQuantity;
    [Test]
    procedure TestTaxRepresentativePartyNoNestedPartyElement;
    [Test]
    procedure TestInvoiceCreation;
    [Test]
    procedure TestTradelineitemProductCharacterstics;
    [Test]
    procedure TestSpecialUnitCodes;
    [Test]
    [TestCase('DiscountFirst', '0,20261230')]
    [TestCase('NetFirst', '1,20261230')]
    [TestCase('OnlyTypedTerms', '2,20261214')]
    procedure TestPaymentTermsNetDueDateIsBT9(variant: Integer; const expectedDueDate: string);
    [Test]
    procedure TestPriceBaseQuantityUnitCodeIsRead;
    [TestCase('InvoiceWithHeader', '0,1')]
    [TestCase('InvoiceWithoutHeader', '0,0')]
    [TestCase('CreditNoteWithHeader', '1,1')]
    [TestCase('CreditNoteWithoutHeader', '1,0')]
    procedure TestAccountingReferencesRemainAtTheirLevel(CreditNote, IncludeHeader: Integer);
    [Test]
    procedure TestMissingPriceBaseQuantityUnitCodeRemainsEmpty;
    [Test]
    procedure TestPriceBaseQuantityUnitCodeIsWritten;
    [Test]
    procedure TestPriceBaseQuantityUnitCodeFallsBackToInvoicedUnit;
    [Test]
    procedure TestPriceBaseQuantityUnitCodeSurvivesCIIToUBL;
    [Test]
    procedure TestTradelineitemAdditionalDocuments;
    [Test]
    procedure TestSkippingOfAllowanceChargeBasisAmount;
    [Test]
    procedure TestAllowanceChargeOnDocumentLevel;
    [Test]
    procedure TestLineLevelAllowanceIsNotMixedWithPriceDiscount;
    [Test]
    procedure TestInvoiceWithAttachment;
    [Test]
    procedure TestActualDeliveryDateWithoutDeliveryAddress;
    [Test]
    procedure TestActualDeliveryDateWithDeliveryAddress;
    [Test]
    procedure TestActualDeliveryAddressWithoutDeliveryDate;
    [Test]
    procedure TestTaxTypes;
    [Test]
    procedure TestSingleSkontoForCorrectIndention;
    [Test]
    procedure TestMultiSkontoForCorrectIndention;
    [Test]
    procedure TestBuyerOrderReferenceLineId;
    [Test]
    procedure TestMultipleCreditorBankAccounts;
    [Test]
    procedure TestBuyerPartyIdwithoutGloablID;
    [Test]
    procedure TestPartyIdentificationForSeller;
    [Test]
    procedure TestPartyIdentificationShouldExistOneTime;
    [Test]
    procedure TestInDebitInvoiceTheFinancialAccountNameAndFinancialInstitutionBranchShouldNotExist;
    [Test]
    procedure TestInDebitInvoiceThePaymentMandateIdShouldExist;
    [Test]
    procedure TestInvoiceWithoutOrderReferenceShouldNotWriteEmptyOrderReferenceElement;
    [Test]
    procedure TestApplicableTradeTaxWithExemption;
    [Test]
    procedure TestNote;
    [Test]
    procedure TestDespatchDocumentReference;
    [Test]
    procedure TestReceivingAdviceDocumentReference;
    [Test]
    procedure TestSampleCreditNote326;
    [Test]
    procedure TestSampleCreditNote384;
    [Test]
    procedure TestReferenceXRechnung21UBL;
    [Test]
    procedure TestDecimals;
    [Test]
    procedure TestDesignatedProductClassificationWithFullClassification;
    [Test]
    procedure TestBasicCreditNote;
    [Test]
    procedure TestCreaditNoteTagNS0;
    [Test]
    procedure TestNonStandardDateTimeFormat;
    [Test]
    procedure TestDontMixInvoicePeriodWithTradeLineItem;
    [Test]
    procedure TestSellerPartyDescription;
    [Test]
    procedure TestBuyerSellerSchemeIds;
    [Test]
    procedure TestProfileIsReadFromCustomizationID;
  end;

implementation

uses
  System.SysUtils, System.Classes, System.Math, System.RegularExpressions,
  System.Generics.Collections,
  intf.ZUGFeRDInvoiceProvider,
  intf.ZUGFeRDExceptions,
  intf.ZUGFeRDProfile,
  intf.ZUGFeRDInvoiceTypes,
  intf.ZUGFeRDVersion,
  intf.ZUGFeRDFormats,
  intf.ZUGFeRDHelper,
  intf.ZUGFeRDCurrencyCodes,
  intf.ZUGFeRDCountryCodes,
  intf.ZUGFeRDQuantityCodes,
  intf.ZUGFeRDTaxTypes,
  intf.ZUGFeRDTaxCategoryCodes,
  intf.ZUGFeRDTaxExemptionReasonCodes,
  intf.ZUGFeRDPaymentMeansTypeCodes,
  intf.ZUGFeRDGlobalID,
  intf.ZUGFeRDGlobalIDSchemeIdentifiers,
  intf.ZUGFeRDLegalOrganization,
  intf.ZUGFeRDTaxRegistrationSchemeID,
  intf.ZUGFeRDPaymentMeans,
  intf.ZUGFeRDPaymentTerms,
  intf.ZUGFeRDTradeLineItem,
  intf.ZUGFeRDAdditionalReferencedDocument,
  intf.ZUGFeRDAdditionalReferencedDocumentTypeCodes,
  intf.ZUGFeRDParty,
  intf.ZUGFeRDBankAccount,
  intf.ZUGFeRDTradeAllowanceCharge,
  intf.ZUGFeRDAllowanceReasonCodes,
  intf.ZUGFeRDReferenceTypeCodes,
  intf.ZUGFeRDTax,
  intf.ZUGFeRDNote,
  intf.ZUGFeRDAssociatedDocument,
  intf.ZUGFeRDContact,
  intf.ZUGFeRDDespatchAdviceReferencedDocument,
  intf.ZUGFeRDDesignatedProductClassification,
  intf.ZUGFeRDDesignatedProductClassificationClassCodes,
  intf.ZUGFeRDElectronicAddressSchemeIdentifiers,
  intf.ZUGFeRDBuyerOrderReferencedDocument,
  intf.ZUGFeRDApplicableProductCharacteristic;

{ TXRechnungUBLTests }

procedure TXRechnungUBLTests.AssertLineExtensionAmountCalculationRejectsBaseQuantity(
  const UnitQuantity: Currency);
var
  Descriptor: TZUGFeRDInvoiceDescriptor;
  Raised: Boolean;
begin
  Descriptor := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    Descriptor.TradeLineItems.Clear;
    Descriptor.AddTradeLineItem(
      {name=}            'Invalid price base quantity',
      {netUnitPrice=}    TZUGFeRDNullableParam<Currency>.Create(100),
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.H87),
      {unitQuantity=}    TZUGFeRDNullableParam<Currency>.Create(UnitQuantity),
      {grossUnitPrice=}  nil,
      {billedQuantity=}  2,
      {lineTotalAmount=} nil,
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      19.0);
    Raised := False;
    try
      SaveAsUBL(Descriptor);
    except
      on E: TZUGFeRDArgumentException do
      begin
        Raised := True;
        Assert.IsTrue(E.Message.Contains('BT-149'),
          'The validation message does not identify BT-149: ' + E.Message);
        Assert.IsTrue(E.Message.Contains('PEPPOL-EN16931-R121'),
          'The validation message does not identify PEPPOL-EN16931-R121: ' + E.Message);
      end;
    end;
    Assert.IsTrue(Raised, 'A non-positive price base quantity was not rejected');
  finally
    Descriptor.Free;
  end;
end;

function TXRechnungUBLTests.SaveAsUBL(Descriptor: TZUGFeRDInvoiceDescriptor): string;
var
  Stream: TMemoryStream;
  Bytes: TBytes;
begin
  Stream := TMemoryStream.Create;
  try
    Descriptor.Save(Stream, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
    Stream.Position := 0;
    SetLength(Bytes, Stream.Size);
    if Stream.Size > 0 then
      Stream.ReadBuffer(Bytes[0], Stream.Size);
    Result := TEncoding.UTF8.GetString(Bytes);
  finally
    Stream.Free;
  end;
end;

procedure TXRechnungUBLTests.TestParentLineId;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  subTradeLineItem1, subTradeLineItem2, subTradeLineItem3: TZUGFeRDTradeLineItem;
  ms: TMemoryStream;
begin
  desc := TZUGFeRDInvoiceDescriptor.Load(DemodataPath('xRechnung\xRechnung UBL.xml'));
  try
    desc.TradeLineItems.Clear;
    desc.AdditionalReferencedDocuments.Clear;

    desc._AddTradeLineItem('1',
      {name=}            'Trennbl'+#$00E4+'tter A4',
      {netUnitPrice=}    TZUGFeRDNullableParam<Currency>.Create(9.9),
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.H87),
      {unitQuantity=}    nil,
      {grossUnitPrice=}  TZUGFeRDNullableParam<Currency>.Create(9.9),
      {billedQuantity=}  20,
      {lineTotalAmount=} TZUGFeRDNullableParam<Currency>.Create(0),
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      19.0
    );

    desc._AddTradeLineItem('2',
      {name=}            'Abschlagsrechnungen',
      {netUnitPrice=}    TZUGFeRDNullableParam<Currency>.Create(0),
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.C62),
      {unitQuantity=}    nil,
      {grossUnitPrice=}  nil,
      {billedQuantity=}  0,
      {lineTotalAmount=} TZUGFeRDNullableParam<Currency>.Create(0),
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      0
    );

    subTradeLineItem1 := desc._AddTradeLineItem('2.1',
      {name=}            'Abschlagsrechnung vom 01.01.2024',
      {netUnitPrice=}    TZUGFeRDNullableParam<Currency>.Create(500),
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.C62),
      {unitQuantity=}    nil,
      {grossUnitPrice=}  nil,
      {billedQuantity=}  -1,
      {lineTotalAmount=} TZUGFeRDNullableParam<Currency>.Create(0),
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      19.0
    );
    subTradeLineItem1.SetParentLineId('2');

    subTradeLineItem2 := desc._AddTradeLineItem('2.2',
      {name=}            'Abschlagsrechnung vom 20.01.2024',
      {netUnitPrice=}    TZUGFeRDNullableParam<Currency>.Create(500),
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.C62),
      {unitQuantity=}    nil,
      {grossUnitPrice=}  nil,
      {billedQuantity=}  -1,
      {lineTotalAmount=} TZUGFeRDNullableParam<Currency>.Create(0),
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      19.0
    );
    subTradeLineItem2.SetParentLineId('2');

    subTradeLineItem3 := desc._AddTradeLineItem('2.2.1',
      {name=}            'Abschlagsrechnung vom 10.01.2024',
      {netUnitPrice=}    TZUGFeRDNullableParam<Currency>.Create(100),
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.C62),
      {unitQuantity=}    nil,
      {grossUnitPrice=}  nil,
      {billedQuantity=}  -1,
      {lineTotalAmount=} TZUGFeRDNullableParam<Currency>.Create(0),
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      19.0
    );
    subTradeLineItem3.SetParentLineId('2.2');

    desc._AddTradeLineItem('3',
      {name=}            'Joghurt Banane',
      {netUnitPrice=}    TZUGFeRDNullableParam<Currency>.Create(5.5),
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.H87),
      {unitQuantity=}    nil,
      {grossUnitPrice=}  TZUGFeRDNullableParam<Currency>.Create(5.5),
      {billedQuantity=}  50,
      {lineTotalAmount=} TZUGFeRDNullableParam<Currency>.Create(0),
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      7.0
    );

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.AreEqual<NativeInt>(6, loadedInvoice.TradeLineItems.Count);
        Assert.AreEqual('', loadedInvoice.TradeLineItems[0].AssociatedDocument.ParentLineID);
        Assert.AreEqual('', loadedInvoice.TradeLineItems[1].AssociatedDocument.ParentLineID);
        Assert.AreEqual('2', loadedInvoice.TradeLineItems[2].AssociatedDocument.ParentLineID);
        Assert.AreEqual('2', loadedInvoice.TradeLineItems[3].AssociatedDocument.ParentLineID);
        Assert.AreEqual('2.2', loadedInvoice.TradeLineItems[4].AssociatedDocument.ParentLineID);
        Assert.AreEqual('', loadedInvoice.TradeLineItems[5].AssociatedDocument.ParentLineID);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestTaxRepresentativePartyNoNestedPartyElement;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  content: string;
  bytes: TBytes;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.SellerTaxRepresentative := TZUGFeRDParty.Create;
    desc.SellerTaxRepresentative.Name := 'Tax Rep GmbH';
    desc.SellerTaxRepresentative.Postcode := '12345';
    desc.SellerTaxRepresentative.City := 'Berlin';
    desc.SellerTaxRepresentative.Country := TZUGFeRDCountryCodes.DE;
    desc.AddSellerTaxRepresentativeTaxRegistration('DE999999999', TZUGFeRDTaxRegistrationSchemeID.VA);

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);

      // Verify XML structure: TaxRepresentativeParty must NOT contain nested cac:Party
      SetLength(bytes, ms.Size);
      ms.Position := 0;
      ms.ReadBuffer(bytes, ms.Size);
      content := TEncoding.UTF8.GetString(bytes);
      Assert.IsTrue(content.Contains('<cac:TaxRepresentativeParty>'),
        'TaxRepresentativeParty element should exist');
      Assert.IsFalse(TRegEx.IsMatch(content, '<cac:TaxRepresentativeParty>\s*<cac:Party>'),
        'TaxRepresentativeParty must not contain nested cac:Party element (UBL schema)');

      // Verify roundtrip
      ms.Position := 0;
      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.IsNotNull(loadedInvoice.SellerTaxRepresentative);
        Assert.AreEqual('Tax Rep GmbH', loadedInvoice.SellerTaxRepresentative.Name);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestInvoiceCreation;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.IsNull(loadedInvoice.Invoicee);
        Assert.IsNotNull(loadedInvoice.Seller);
        Assert.AreEqual<NativeInt>(2, loadedInvoice.Taxes.Count);
        Assert.AreEqual('Max Mustermann', loadedInvoice.SellerContact.Name);
        Assert.IsNull(loadedInvoice.BuyerContact);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestTradelineitemProductCharacterstics;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.TradeLineItems[0].ApplicableProductCharacteristics.Add(TZUGFeRDApplicableProductCharacteristic.Create);
    desc.TradeLineItems[0].ApplicableProductCharacteristics.Last.Description := 'Test Description';
    desc.TradeLineItems[0].ApplicableProductCharacteristics.Last.Value := '1.5 kg';
    desc.TradeLineItems[0].ApplicableProductCharacteristics.Add(TZUGFeRDApplicableProductCharacteristic.Create);
    desc.TradeLineItems[0].ApplicableProductCharacteristics.Last.Description := 'UBL Characterstics 2';
    desc.TradeLineItems[0].ApplicableProductCharacteristics.Last.Value := '3 kg';

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.IsNotNull(loadedInvoice.TradeLineItems);
        Assert.AreEqual<NativeInt>(2, loadedInvoice.TradeLineItems[0].ApplicableProductCharacteristics.Count);
        Assert.AreEqual('Test Description', loadedInvoice.TradeLineItems[0].ApplicableProductCharacteristics[0].Description);
        Assert.AreEqual('3 kg', loadedInvoice.TradeLineItems[0].ApplicableProductCharacteristics[1].Value);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

// BT-9 ist die Nettofälligkeit: ein Skontodatum vor dem Nettoziel darf es nicht verdrängen.
procedure TXRechnungUBLTests.TestPaymentTermsNetDueDateIsBT9(variant: Integer; const expectedDueDate: string);
var
  desc: TZUGFeRDInvoiceDescriptor;
  stream: TStringStream;
  content, expected: string;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.InvoiceDate := EncodeDate(2026, 11, 10);
    desc.ClearTradePaymentTerms;
    desc.AddTradePaymentTerms('Discount');
    desc.PaymentTermsList[0].PaymentTermsType := TZUGFeRDPaymentTermsType.Skonto;
    desc.PaymentTermsList[0].DueDate := EncodeDate(2026, 12, 14);
    desc.PaymentTermsList[0].DueDays := 34;
    desc.PaymentTermsList[0].Percentage := Currency(2);
    if variant = 2 then
    begin
      desc.AddTradePaymentTerms('Penalty');
      desc.PaymentTermsList[1].PaymentTermsType := TZUGFeRDPaymentTermsType.Verzug;
      desc.PaymentTermsList[1].DueDate := EncodeDate(2027, 1, 15);
    end
    else
    begin
      desc.AddTradePaymentTerms('Net');
      desc.PaymentTermsList[1].DueDate := EncodeDate(2026, 12, 30);
      if variant = 1 then
        desc.PaymentTermsList.Exchange(0, 1);
    end;

    stream := TStringStream.Create('', TEncoding.UTF8);
    try
      desc.Save(stream, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      content := stream.DataString;
    finally
      stream.Free;
    end;

    expected := '<cbc:DueDate>' + Copy(expectedDueDate, 1, 4) + '-' + Copy(expectedDueDate, 5, 2) + '-' + Copy(expectedDueDate, 7, 2) + '</cbc:DueDate>';
    Assert.IsTrue(content.Contains(expected), 'BT-9 erwartet: ' + expected);
    Assert.AreEqual(content.IndexOf('<cbc:DueDate>'), content.LastIndexOf('<cbc:DueDate>'), 'UBL darf nur ein BT-9 schreiben.');
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestSpecialUnitCodes;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  content: string;
  bytes: TBytes;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.TradeLineItems[0].UnitCode := TZUGFeRDQuantityCodes._4G;
    desc.TradeLineItems[1].UnitCode := TZUGFeRDQuantityCodes.H87;

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        // test the raw xml file
        SetLength(bytes, ms.Size);
        ms.Position := 0;
        ms.ReadBuffer(bytes[0], ms.Size);
        content := TEncoding.UTF8.GetString(bytes);
        Assert.IsTrue(content.ToLower.Contains('unitcode="h87"'));
        Assert.IsTrue(content.ToLower.Contains('unitcode="4g"'));

        Assert.IsNotNull(loadedInvoice.TradeLineItems);
        Assert.AreEqual(TZUGFeRDQuantityCodes._4G, loadedInvoice.TradeLineItems[0].UnitCode.Value);
        Assert.AreEqual(TZUGFeRDQuantityCodes.H87, loadedInvoice.TradeLineItems[1].UnitCode.Value);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestPriceBaseQuantityUnitCodeIsRead;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  stream: TStringStream;
  content: string;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.TradeLineItems[0].NetQuantity := 1;
    desc.TradeLineItems[0].UnitCode := TZUGFeRDQuantityCodes.MTR;
    content := SaveAsUBL(desc);
    Assert.IsTrue(content.Contains('<cbc:BaseQuantity unitCode="MTR">'));

    stream := TStringStream.Create(content, TEncoding.UTF8);
    try
      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(stream);
      try
        Assert.IsTrue(loadedInvoice.TradeLineItems[0].NetUnitCode.HasValue);
        Assert.AreEqual(TZUGFeRDQuantityCodes.MTR, loadedInvoice.TradeLineItems[0].NetUnitCode.Value);
      finally
        loadedInvoice.Free;
      end;
    finally
      stream.Free;
    end;
  finally
    desc.Free;
  end;
end;

// BT-19 (Buchungsreferenz des Käufers) und BT-133 (Buchungsreferenz des Käufers auf Positionsebene) bleiben getrennt.
procedure TXRechnungUBLTests.TestAccountingReferencesRemainAtTheirLevel(CreditNote, IncludeHeader: Integer);
const
  AmountEnd = '</cbc:LineExtensionAmount>';
var
  Descriptor, LoadedInvoice: TZUGFeRDInvoiceDescriptor;
  Stream: TStringStream;
  Content, LineTag: string;
  LineStart, AmountEndPosition: Integer;
begin
  Descriptor := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    if CreditNote = 1 then
      Descriptor.Type_ := TZUGFeRDInvoiceType.CreditNote;
    if IncludeHeader = 1 then
      Descriptor.AddReceivableSpecifiedTradeAccountingAccount('HEADER-TEST');
    Content := SaveAsUBL(Descriptor);
    if CreditNote = 1 then
      LineTag := '<cac:CreditNoteLine>'
    else
      LineTag := '<cac:InvoiceLine>';
    LineStart := Pos(LineTag, Content);
    Assert.IsTrue(LineStart > 0);
    AmountEndPosition := Pos(AmountEnd, Content, LineStart);
    Assert.IsTrue(AmountEndPosition > LineStart);
    // Der Eingangswert wird unabhängig von der Schreibunterstützung in die erste Position eingefügt.
    Insert('<cbc:AccountingCost>547350;75</cbc:AccountingCost>', Content, AmountEndPosition + Length(AmountEnd));
    Stream := TStringStream.Create(Content, TEncoding.UTF8);
    try
      LoadedInvoice := TZUGFeRDInvoiceDescriptor.Load(Stream);
      try
        Assert.AreEqual(IncludeHeader, Integer(LoadedInvoice.ReceivableSpecifiedTradeAccountingAccounts.Count));
        if IncludeHeader = 1 then
          Assert.AreEqual('HEADER-TEST', LoadedInvoice.ReceivableSpecifiedTradeAccountingAccounts[0].TradeAccountID);
        Assert.AreEqual(1, Integer(LoadedInvoice.TradeLineItems[0].ReceivableSpecifiedTradeAccountingAccounts.Count));
        Assert.AreEqual('547350;75', LoadedInvoice.TradeLineItems[0].ReceivableSpecifiedTradeAccountingAccounts[0].TradeAccountID);
        Assert.AreEqual(0, Integer(LoadedInvoice.TradeLineItems[1].ReceivableSpecifiedTradeAccountingAccounts.Count));
      finally
        LoadedInvoice.Free;
      end;
    finally
      Stream.Free;
    end;
  finally
    Descriptor.Free;
  end;
end;

procedure TXRechnungUBLTests.TestMissingPriceBaseQuantityUnitCodeRemainsEmpty;
const
  BaseQuantityWithUnitCode = '<cbc:BaseQuantity unitCode="MTR">';
  BaseQuantityWithoutUnitCode = '<cbc:BaseQuantity>';
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  stream: TStringStream;
  content: string;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.TradeLineItems[0].NetQuantity := 1;
    desc.TradeLineItems[0].UnitCode := TZUGFeRDQuantityCodes.MTR;
    content := SaveAsUBL(desc);
    Assert.IsTrue(content.Contains(BaseQuantityWithUnitCode));
    content := content.Replace(BaseQuantityWithUnitCode, BaseQuantityWithoutUnitCode);

    stream := TStringStream.Create(content, TEncoding.UTF8);
    try
      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(stream);
      try
        Assert.IsTrue(loadedInvoice.TradeLineItems[0].NetQuantity.HasValue);
        Assert.IsFalse(loadedInvoice.TradeLineItems[0].NetUnitCode.HasValue);
      finally
        loadedInvoice.Free;
      end;
    finally
      stream.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestPriceBaseQuantityUnitCodeIsWritten;
var
  desc: TZUGFeRDInvoiceDescriptor;
  content: string;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    // BT-150 weicht hier bewusst von BT-130 ab: der Writer darf den Modellwert nicht
    // still durch die Einheit der berechneten Menge ersetzen.
    desc.TradeLineItems[0].NetQuantity := 1;
    desc.TradeLineItems[0].UnitCode := TZUGFeRDQuantityCodes.H87;
    desc.TradeLineItems[0].NetUnitCode := TZUGFeRDQuantityCodes.MTR;

    content := SaveAsUBL(desc);

    Assert.IsTrue(content.Contains('<cbc:BaseQuantity unitCode="MTR">'),
      'BT-150 wurde nicht aus NetUnitCode geschrieben:'#13#10 + content);
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestPriceBaseQuantityUnitCodeFallsBackToInvoicedUnit;
var
  desc: TZUGFeRDInvoiceDescriptor;
  content: string;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.TradeLineItems[0].NetQuantity := 1;
    desc.TradeLineItems[0].UnitCode := TZUGFeRDQuantityCodes.H87;
    desc.TradeLineItems[0].NetUnitCode := nil;

    content := SaveAsUBL(desc);

    Assert.IsTrue(content.Contains('<cbc:BaseQuantity unitCode="H87">'),
      'Ohne NetUnitCode muss BT-130 als Rueckfall dienen:'#13#10 + content);
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestPriceBaseQuantityUnitCodeSurvivesCIIToUBL;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ciiStream: TMemoryStream;
  content: string;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.TradeLineItems[0].NetQuantity := 1;
    desc.TradeLineItems[0].UnitCode := TZUGFeRDQuantityCodes.H87;
    desc.TradeLineItems[0].NetUnitCode := TZUGFeRDQuantityCodes.MTR;

    ciiStream := TMemoryStream.Create;
    try
      desc.Save(ciiStream, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.CII);
      ciiStream.Position := 0;
      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ciiStream);
      try
        Assert.IsTrue(loadedInvoice.TradeLineItems[0].NetUnitCode.HasValue,
          'Der CII-Reader hat BT-150 nicht gelesen');
        Assert.AreEqual(TZUGFeRDQuantityCodes.MTR, loadedInvoice.TradeLineItems[0].NetUnitCode.Value);

        content := SaveAsUBL(loadedInvoice);
        Assert.IsTrue(content.Contains('<cbc:BaseQuantity unitCode="MTR">'),
          'BT-150 ging beim Weg von CII nach UBL verloren:'#13#10 + content);
      finally
        loadedInvoice.Free;
      end;
    finally
      ciiStream.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestTradelineitemAdditionalDocuments;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.TradeLineItems[0].AddAdditionalReferencedDocument('testid',
      TZUGFeRDAdditionalReferencedDocumentTypeCode.InvoiceDataSheet, 0, '',
      TZUGFeRDNullableParam<TZUGFeRDReferenceTypeCodes>.Create(TZUGFeRDReferenceTypeCodes.ON));
    desc.TradeLineItems[0].AddAdditionalReferencedDocument('testid2',
      TZUGFeRDAdditionalReferencedDocumentTypeCode.InvoiceDataSheet, 0, '',
      TZUGFeRDNullableParam<TZUGFeRDReferenceTypeCodes>.Create(TZUGFeRDReferenceTypeCodes.ON));

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.IsNotNull(loadedInvoice.TradeLineItems);
        Assert.AreEqual<NativeInt>(2, loadedInvoice.TradeLineItems[0].AdditionalReferencedDocuments.Count);
        Assert.AreEqual('testid', loadedInvoice.TradeLineItems[0].AdditionalReferencedDocuments[0].ID);
        Assert.AreEqual('testid2', loadedInvoice.TradeLineItems[0].AdditionalReferencedDocuments[1].ID);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestSkippingOfAllowanceChargeBasisAmount;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  basisAmount, percent, allowanceChargeBasisAmount: Currency;
  tax: TZUGFeRDTax;
  i: Integer;
begin
  basisAmount := 123.0;
  percent := 11.0;
  allowanceChargeBasisAmount := 121.0;

  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.AddApplicableTradeTax(basisAmount / 100 * percent, basisAmount, percent,
      TZUGFeRDTaxTypes.LOC, TZUGFeRDTaxCategoryCodes.K,
      TZUGFeRDNullableParam<Currency>.Create(allowanceChargeBasisAmount));

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        tax := nil;
        for i := 0 to loadedInvoice.Taxes.Count - 1 do
        begin
          if loadedInvoice.Taxes[i].TypeCode.Value = TZUGFeRDTaxTypes.LOC then
          begin
            tax := loadedInvoice.Taxes[i];
            Break;
          end;
        end;

        Assert.IsNotNull(tax);
        Assert.AreEqual<Currency>(basisAmount, tax.BasisAmount);
        Assert.AreEqual<Currency>(percent, tax.Percent);
        Assert.IsFalse(tax.AllowanceChargeBasisAmount.HasValue);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestAllowanceChargeOnDocumentLevel;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  basisAmount: Currency;
  actualAmount: Currency;
  taxPercent: Currency;
  reason: string;
  allowances: TArray<TZUGFeRDTradeAllowance>;
  loadedAllowance: TZUGFeRDTradeAllowance;
begin
  basisAmount := 123.45;
  actualAmount := 12.34;
  reason := 'Besondere Vereinbarung';
  taxPercent := 19.0;

  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.AddTradeAllowance(
      basisAmount, TZUGFeRDCurrencyCodes.EUR, actualAmount, reason,
      TZUGFeRDTaxTypes.VAT, TZUGFeRDTaxCategoryCodes.AA, taxPercent,
      TZUGFeRDNullableParam<TZUGFeRDAllowanceReasonCodes>.Create(TZUGFeRDAllowanceReasonCodes.SpecialAgreement));

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        allowances := loadedInvoice.GetTradeAllowances;
        Assert.IsTrue(Length(allowances) > 0, 'No trade allowances found');
        loadedAllowance := allowances[0];

        Assert.AreEqual(False, loadedAllowance.ChargeIndicator, 'isDiscount');
        Assert.AreEqual<Currency>(basisAmount, loadedAllowance.BasisAmount.Value, 'basisAmount');
        Assert.AreEqual(TZUGFeRDCurrencyCodes.EUR, loadedAllowance.Currency, 'currency');
        Assert.AreEqual<Currency>(actualAmount, loadedAllowance.ActualAmount, 'actualAmount');
        Assert.AreEqual(reason, loadedAllowance.Reason, 'reason');
        Assert.AreEqual(TZUGFeRDAllowanceReasonCodes.SpecialAgreement, loadedAllowance.ReasonCode.Value, 'reasonCode');
        Assert.AreEqual(TZUGFeRDTaxTypes.VAT, loadedAllowance.Tax.TypeCode.Value, 'taxTypeCode');
        Assert.AreEqual(TZUGFeRDTaxCategoryCodes.AA, loadedAllowance.Tax.CategoryCode.Value, 'taxCategoryCode');
        Assert.AreEqual<Currency>(taxPercent, loadedAllowance.Tax.Percent, 'taxPercent');
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

/// <summary>
/// UBL kennt zwei verschiedene Rabatte auf einer Position: die Zu- und Abschlaege der
/// Position selbst (BG-27/BG-28, cac:InvoiceLine/cac:AllowanceCharge) und den Nachlass
/// auf den Einzelpreis (BT-147/BT-148, cac:Price/cac:AllowanceCharge). Der Reader hat
/// beides frueher in denselben Topf gelegt, wodurch ein Zeilenrabatt beim Schreiben nach
/// CII unter GrossPriceProductTradePrice landete statt im SpecifiedTradeAllowanceCharge.
/// </summary>
procedure TXRechnungUBLTests.TestLineLevelAllowanceIsNotMixedWithPriceDiscount;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  lineItem, loadedLine: TZUGFeRDTradeLineItem;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.TradeLineItems.Clear;

    lineItem := desc.AddTradeLineItem(
      {name=}            'Artikel mit beiden Rabattarten',
      {netUnitPrice=}    TZUGFeRDNullableParam<Currency>.Create(9.0),
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.H87),
      {unitQuantity=}    nil,
      {grossUnitPrice=}  TZUGFeRDNullableParam<Currency>.Create(10.0),
      {billedQuantity=}  10,
      {lineTotalAmount=} TZUGFeRDNullableParam<Currency>.Create(85),
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      19.0
    );

    // BT-147/BT-148: Nachlass auf den Einzelpreis, 10,00 brutto abzueglich 1,00
    lineItem.AddTradeAllowance(TZUGFeRDCurrencyCodes.EUR,
      TZUGFeRDNullableParam<Currency>.Create(10.0), 1.0, 'Preisnachlass');

    // BG-27: Abschlag auf die Position selbst
    lineItem.AddSpecifiedTradeAllowance(TZUGFeRDCurrencyCodes.EUR,
      TZUGFeRDNullableParam<Currency>.Create(90.0), 5.0, 'Mengenrabatt');

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.AreEqual<Integer>(1, loadedInvoice.TradeLineItems.Count);
        loadedLine := loadedInvoice.TradeLineItems[0];

        Assert.AreEqual<Integer>(1, loadedLine.SpecifiedTradeAllowanceCharges.Count,
          'Der Zeilenabschlag (BG-27) fehlt oder wurde dem Preisnachlass zugeschlagen');
        Assert.AreEqual<Currency>(5.0, loadedLine.SpecifiedTradeAllowanceCharges[0].ActualAmount);
        Assert.AreEqual('Mengenrabatt', loadedLine.SpecifiedTradeAllowanceCharges[0].Reason);

        Assert.AreEqual<Integer>(1, loadedLine.TradeAllowanceCharges.Count,
          'Der Preisnachlass (BT-147) fehlt oder wurde dem Zeilenabschlag zugeschlagen');
        Assert.AreEqual<Currency>(1.0, loadedLine.TradeAllowanceCharges[0].ActualAmount);
        // Ein Grund wird bewusst nicht geprueft: BG-29 kennt nur BT-146 bis BT-150,
        // fuer den Preisnachlass ist in EN16931 kein Grund vorgesehen. Der UBL-Writer
        // schreibt ihn daher nicht, er kann den Roundtrip also nicht ueberstehen.

        // BT-148 stand als BaseAmount in der Datei und muss als Bruttopreis zurueckkommen
        Assert.IsTrue(loadedLine.GrossUnitPrice.HasValue, 'GrossUnitPrice fehlt');
        Assert.AreEqual<Currency>(10.0, loadedLine.GrossUnitPrice.Value,
          'GrossUnitPrice muss BT-148 sein, nicht der Nettopreis');
        Assert.AreEqual<Currency>(9.0, loadedLine.NetUnitPrice.Value);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestInvoiceWithAttachment;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms, attachmentStream: TMemoryStream;
  filename: string;
  data: TBytes;
  loadedData: TBytes;
  i: Integer;
  doc: TZUGFeRDAdditionalReferencedDocument;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    filename := 'myrandomdata.bin';
    SetLength(data, 32768);
    for i := 0 to Length(data) - 1 do
      data[i] := Random(256);

    attachmentStream := TMemoryStream.Create;
    try
      attachmentStream.WriteBuffer(data[0], Length(data));
      attachmentStream.Position := 0;

      desc.AddAdditionalReferencedDocument(
        {id=} 'My-File',
        {typeCode=} TZUGFeRDAdditionalReferencedDocumentTypeCode.ReferenceDocument,
        {issueDateTime=} nil,
        {name=} 'Ausf'+#$00FC+'hrbare Datei',
        {referenceTypeCode=} nil,
        {attachmentBinaryObject=} attachmentStream,
        {filename=} filename);
    finally
      attachmentStream.Free;
    end;

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.AreEqual<NativeInt>(1, loadedInvoice.AdditionalReferencedDocuments.Count);

        for doc in loadedInvoice.AdditionalReferencedDocuments do
        begin
          if doc.ID = 'My-File' then
          begin
            SetLength(loadedData, doc.AttachmentBinaryObject.Size);
            doc.AttachmentBinaryObject.Position := 0;
            doc.AttachmentBinaryObject.ReadBuffer(loadedData, doc.AttachmentBinaryObject.Size);
            Assert.AreEqual(Length(data), Length(loadedData));
            for i := 0 to Length(data) - 1 do
              Assert.AreEqual(data[i], loadedData[i]);
            Assert.AreEqual(filename, doc.Filename);
            Break;
          end;
        end;
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestActualDeliveryDateWithoutDeliveryAddress;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  timestamp: TDateTime;
begin
  timestamp := EncodeDate(2024, 08, 11);

  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.ActualDeliveryDate := timestamp;

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.AreEqual(timestamp, loadedInvoice.ActualDeliveryDate.Value);
        Assert.IsNull(loadedInvoice.ShipTo);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestActualDeliveryDateWithDeliveryAddress;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  timestamp: TDateTime;
  shipToID, shipToName: string;
begin
  timestamp := EncodeDate(2024, 08, 11);
  shipToID := '1234';
  shipToName := 'Test ShipTo Name';

  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.ActualDeliveryDate := timestamp;

    desc.ShipTo := TZUGFeRDParty.Create;
    desc.ShipTo.ID := TZUGFeRDGlobalID.Create;
    desc.ShipTo.ID.ID := shipToID;
    desc.ShipTo.Name := shipToName;
    desc.ShipTo.Country := TZUGFeRDCountryCodes.DE;

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.AreEqual(timestamp, loadedInvoice.ActualDeliveryDate.Value);
        Assert.IsNotNull(loadedInvoice.ShipTo);
        Assert.IsNotNull(loadedInvoice.ShipTo.ID);
        Assert.AreEqual(shipToID, loadedInvoice.ShipTo.ID.ID);
        Assert.AreEqual(shipToName, loadedInvoice.ShipTo.Name);
        Assert.AreEqual(TZUGFeRDCountryCodes.DE, loadedInvoice.ShipTo.Country.Value);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestActualDeliveryAddressWithoutDeliveryDate;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  shipToID, shipToName: string;
begin
  shipToID := '1234';
  shipToName := 'Test ShipTo Name';

  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    // ActualDeliveryDate is set by the InvoiceProvider, we are resetting it
    desc.ActualDeliveryDate := Nil;

    desc.ShipTo := TZUGFeRDParty.Create;
    desc.ShipTo.ID := TZUGFeRDGlobalID.Create;
    desc.ShipTo.ID.ID := shipToID;
    desc.ShipTo.Name := shipToName;
    desc.ShipTo.Country := TZUGFeRDCountryCodes.DE;

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.IsFalse(loadedInvoice.ActualDeliveryDate.HasValue);
        Assert.IsNotNull(loadedInvoice.ShipTo);
        Assert.IsNotNull(loadedInvoice.ShipTo.ID);
        Assert.AreEqual(shipToID, loadedInvoice.ShipTo.ID.ID);
        Assert.AreEqual(shipToName, loadedInvoice.ShipTo.Name);
        Assert.AreEqual(TZUGFeRDCountryCodes.DE, loadedInvoice.ShipTo.Country.Value);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestTaxTypes;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  content: string;
  bytes: TBytes;
  i: Integer;
  allVAT: Boolean;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        // test writing and parsing
        Assert.AreEqual<NativeInt>(2, loadedInvoice.Taxes.Count);
        allVAT := True;
        for i := 0 to loadedInvoice.Taxes.Count - 1 do
          if loadedInvoice.Taxes[i].TypeCode.Value <> TZUGFeRDTaxTypes.VAT then
            allVAT := False;
        Assert.IsTrue(allVAT);

        // test the raw xml file
        SetLength(bytes, ms.Size);
        ms.Position := 0;
        ms.ReadBuffer(bytes[0], ms.Size);
        content := TEncoding.UTF8.GetString(bytes);
        Assert.IsFalse(content.ToLower.Contains('<cbc:id>va</cbc:id>'));
        Assert.IsTrue(content.ToLower.Contains('<cbc:id>vat</cbc:id>'));
        Assert.IsFalse(content.ToLower.Contains('<cbc:id>fc</cbc:id>'));
        Assert.IsTrue(content.ToLower.Contains('<cbc:id>id</cbc:id>'));
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestSingleSkontoForCorrectIndention;
var
  desc: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  reader: TStreamReader;
  lines: TArray<string>;
  insidePaymentTerms, insideCbcNote: Boolean;
  noteIndentation, endNoteIndentation, indention, i, j: Integer;
  line, trimmedLine: string;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.ClearTradePaymentTerms;
    desc.AddTradePaymentTerms('#SKONTO#TAGE#14#PROZENT=0.00#BASISBETRAG=123.45#');

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      reader := TStreamReader.Create(ms, TEncoding.UTF8);
      try
        lines := reader.ReadToEnd.Split([sLineBreak]);
      finally
        reader.Free;
      end;

      insidePaymentTerms := False;
      insideCbcNote := False;
      noteIndentation := -1;

      for i := 0 to Length(lines) - 1 do
      begin
        line := lines[i];
        trimmedLine := line.Trim;

        if trimmedLine.ToLower.StartsWith('<cac:paymentterms>') then
        begin
          insidePaymentTerms := True;
          Continue;
        end
        else if not insidePaymentTerms then
          Continue;

        if (not insideCbcNote) and trimmedLine.ToLower.StartsWith('<cbc:note>') then
        begin
          insideCbcNote := True;
          noteIndentation := 0;
          for j := 1 to Length(line) do
            if line[j] = ' ' then
              Inc(noteIndentation)
            else
              Break;
          Assert.IsTrue(noteIndentation >= 0, 'Indentation for <cbc:Note> should be non-negative.');
          Continue;
        end;

        if insideCbcNote and trimmedLine.ToLower.StartsWith('</cbc:note>') then
        begin
          endNoteIndentation := 0;
          for j := 1 to Length(line) do
            if line[j] = ' ' then
              Inc(endNoteIndentation)
            else
              Break;
          Assert.AreEqual(noteIndentation, endNoteIndentation);
          insideCbcNote := False;
          Break;
        end;

        if insideCbcNote then
        begin
          indention := 0;
          for j := 1 to Length(line) do
            if line[j] = ' ' then
              Inc(indention)
            else
              Break;
          Assert.AreEqual(noteIndentation + 2, indention);
          Continue;
        end;
      end;

      Assert.IsFalse(insideCbcNote, 'We should have exited the <cbc:Note> block.');
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestMultiSkontoForCorrectIndention;
var
  desc: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  reader: TStreamReader;
  lines: TArray<string>;
  insidePaymentTerms, insideCbcNote: Boolean;
  noteIndentation, endNoteIndentation, indention, i, j: Integer;
  line, trimmedLine: string;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.ClearTradePaymentTerms;
    desc.AddTradePaymentTerms('#SKONTO#TAGE#14#PROZENT=5.00#BASISBETRAG=123.45#');
    desc.AddTradePaymentTerms('#SKONTO#TAGE#21#PROZENT=1.00#BASISBETRAG=123.45#');

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      reader := TStreamReader.Create(ms, TEncoding.UTF8);
      try
        lines := reader.ReadToEnd.Split([sLineBreak]);
      finally
        reader.Free;
      end;

      insidePaymentTerms := False;
      insideCbcNote := False;
      noteIndentation := -1;

      for i := 0 to Length(lines) - 1 do
      begin
        line := lines[i];
        trimmedLine := line.Trim;

        if trimmedLine.ToLower.StartsWith('<cac:paymentterms>') then
        begin
          insidePaymentTerms := True;
          Continue;
        end
        else if not insidePaymentTerms then
          Continue;

        if (not insideCbcNote) and trimmedLine.ToLower.StartsWith('<cbc:note>') then
        begin
          insideCbcNote := True;
          noteIndentation := 0;
          for j := 1 to Length(line) do
            if line[j] = ' ' then
              Inc(noteIndentation)
            else
              Break;
          Assert.IsTrue(noteIndentation >= 0, 'Indentation for <cbc:Note> should be non-negative.');
          Continue;
        end;

        if insideCbcNote and trimmedLine.ToLower.StartsWith('</cbc:note>') then
        begin
          endNoteIndentation := 0;
          for j := 1 to Length(line) do
            if line[j] = ' ' then
              Inc(endNoteIndentation)
            else
              Break;
          Assert.AreEqual(noteIndentation, endNoteIndentation);
          insideCbcNote := False;
          Break;
        end;

        if insideCbcNote then
        begin
          indention := 0;
          for j := 1 to Length(line) do
            if line[j] = ' ' then
              Inc(indention)
            else
              Break;
          Assert.AreEqual(noteIndentation + 2, indention);
          Continue;
        end;
      end;

      Assert.IsFalse(insideCbcNote, 'We should have exited the <cbc:Note> block.');
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestBuyerOrderReferenceLineId;
var
  desc: TZUGFeRDInvoiceDescriptor;
begin
  desc := TZUGFeRDInvoiceDescriptor.Load(DemodataPath('xRechnung\xRechnung with LineId.xml'));
  try
    Assert.AreEqual('6171175.1', desc.TradeLineItems[0].BuyerOrderReferencedDocument.LineID);
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestMultipleCreditorBankAccounts;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  iban1, iban2, bic1, bic2: string;
  bankAccount: TZUGFeRDBankAccount;
begin
  iban1 := 'DE901213213312311231';
  iban2 := 'DE911213213312311231';
  bic1 := 'BIC-Test';
  bic2 := 'BIC-Test2';

  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.CreditorBankAccounts.Clear;

    bankAccount := TZUGFeRDBankAccount.Create;
    bankAccount.IBAN := iban1;
    bankAccount.BIC := bic1;
    desc.CreditorBankAccounts.Add(bankAccount);

    bankAccount := TZUGFeRDBankAccount.Create;
    bankAccount.IBAN := iban2;
    bankAccount.BIC := bic2;
    desc.CreditorBankAccounts.Add(bankAccount);

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.AreEqual(iban1, loadedInvoice.CreditorBankAccounts[0].IBAN);
        Assert.AreEqual(bic1, loadedInvoice.CreditorBankAccounts[0].BIC);
        Assert.AreEqual(iban2, loadedInvoice.CreditorBankAccounts[1].IBAN);
        Assert.AreEqual(bic2, loadedInvoice.CreditorBankAccounts[1].BIC);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestBuyerPartyIdwithoutGloablID;
var
  d, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
begin
  d := TZUGFeRDInvoiceDescriptor.Create;
  try
    d.Type_ := TZUGFeRDInvoiceType.Invoice;
    d.InvoiceNo := '471102';
    d.Currency := TZUGFeRDCurrencyCodes.EUR;
    d.InvoiceDate := EncodeDate(2018, 3, 5);
    d.SetBuyer(
      {name=}     'Kunden AG Mitte',
      {postcode=} '69876',
      {city=}     'Frankfurt',
      {street=}   'Kundenstra'+#$00DF+'e 15',
      {country=}  TZUGFeRDNullableParam<TZUGFeRDCountryCodes>.Create(TZUGFeRDCountryCodes.DE),
      {id=}       'GE2020211'
    );

    ms := TMemoryStream.Create;
    try
      d.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.AreEqual('GE2020211', loadedInvoice.Buyer.ID.ID);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    d.Free;
  end;
end;

procedure TXRechnungUBLTests.TestPartyIdentificationForSeller;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms, resultStream: TMemoryStream;
  content: string;
  bytes: TBytes;
  countSupplier, countCustomer, idx: Integer;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        loadedInvoice.SetPaymentMeans(TZUGFeRDPaymentMeansTypeCodes.SEPACreditTransfer,
          'Hier sind Informationen', 'DE75512108001245126199', '[Mandate reference identifier]');

        resultStream := TMemoryStream.Create;
        try
          loadedInvoice.Save(resultStream, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);

          SetLength(bytes, resultStream.Size);
          resultStream.Position := 0;
          resultStream.ReadBuffer(bytes, resultStream.Size);
          content := TEncoding.UTF8.GetString(bytes);

          // Count PartyIdentification within AccountingSupplierParty
          countSupplier := 0;
          idx := Pos('<cac:AccountingSupplierParty>', content);
          if idx > 0 then
          begin
            idx := Pos('<cac:PartyIdentification>', content, idx);
            while (idx > 0) and (idx < Pos('</cac:AccountingSupplierParty>', content)) do
            begin
              Inc(countSupplier);
              idx := Pos('<cac:PartyIdentification>', content, idx + 1);
            end;
          end;
          Assert.AreEqual(1, countSupplier);

          // Count PartyIdentification within AccountingCustomerParty
          countCustomer := 0;
          idx := Pos('<cac:AccountingCustomerParty>', content);
          if idx > 0 then
          begin
            idx := Pos('<cac:PartyIdentification>', content, idx);
            while (idx > 0) and (idx < Pos('</cac:AccountingCustomerParty>', content)) do
            begin
              Inc(countCustomer);
              idx := Pos('<cac:PartyIdentification>', content, idx + 1);
            end;
          end;
          Assert.AreEqual(1, countCustomer);
        finally
          resultStream.Free;
        end;
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestPartyIdentificationShouldExistOneTime;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms, resultStream: TMemoryStream;
  content: string;
  bytes: TBytes;
  count, idx: Integer;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        resultStream := TMemoryStream.Create;
        try
          loadedInvoice.Save(resultStream, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);

          SetLength(bytes, resultStream.Size);
          resultStream.Position := 0;
          resultStream.ReadBuffer(bytes, resultStream.Size);
          content := TEncoding.UTF8.GetString(bytes);

          count := 0;
          idx := Pos('<cac:PartyIdentification>', content);
          while idx > 0 do
          begin
            Inc(count);
            idx := Pos('<cac:PartyIdentification>', content, idx + 1);
          end;
          Assert.AreEqual(1, count);
        finally
          resultStream.Free;
        end;
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestInDebitInvoiceTheFinancialAccountNameAndFinancialInstitutionBranchShouldNotExist;
var
  d: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  content: string;
  bytes: TBytes;
begin
  d := TZUGFeRDInvoiceDescriptor.Create;
  try
    d.Type_ := TZUGFeRDInvoiceType.Invoice;
    d.InvoiceNo := '471102';
    d.Currency := TZUGFeRDCurrencyCodes.EUR;
    d.InvoiceDate := EncodeDate(2018, 3, 5);

    d._AddTradeLineItem('1',
      {name=}            'Trennbl'+#$00E4+'tter A4',
      {netUnitPrice=}    TZUGFeRDNullableParam<Currency>.Create(9.9),
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.H87),
      {unitQuantity=}    nil,
      {grossUnitPrice=}  TZUGFeRDNullableParam<Currency>.Create(11.781),
      {billedQuantity=}  20,
      {lineTotalAmount=} TZUGFeRDNullableParam<Currency>.Create(0),
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      19.0,
      {comment=}         '',
      {id=}              TZUGFeRDGlobalID.CreateWithParams(TZUGFeRDGlobalIDSchemeIdentifiers.EAN, '4012345001235'),
      {sellerAssignedID=} 'TB100A4'
    );

    d.SetSeller(
      {name=}     'Lieferant GmbH',
      {postcode=} '80333',
      {city=}     'M'+#$00FC+'nchen',
      {street=}   'Lieferantenstra'+#$00DF+'e 20',
      {country=}  TZUGFeRDNullableParam<TZUGFeRDCountryCodes>.Create(TZUGFeRDCountryCodes.DE),
      {id=}       '',
      {globalID=} TZUGFeRDGlobalID.CreateWithParams(TZUGFeRDGlobalIDSchemeIdentifiers.GLN, '4000001123452'),
      {legalOrg=} TZUGFeRDLegalOrganization.CreateWithParams(TZUGFeRDNullableParam<TZUGFeRDGlobalIDSchemeIdentifiers>.Create(TZUGFeRDGlobalIDSchemeIdentifiers.GLN), '4000001123452', 'Lieferant GmbH')
    );

    d.SetBuyer(
      {name=}     'Kunden AG Mitte',
      {postcode=} '69876',
      {city=}     'Frankfurt',
      {street=}   'Kundenstra'+#$00DF+'e 15',
      {country=}  TZUGFeRDNullableParam<TZUGFeRDCountryCodes>.Create(TZUGFeRDCountryCodes.DE),
      {id=}       'GE2020211',
      {globalID=} TZUGFeRDGlobalID.CreateWithParams(TZUGFeRDGlobalIDSchemeIdentifiers.GLN, '4000001987658')
    );

    d.SetPaymentMeansSepaDirectDebit('DE98ZZZ09999999999', 'REF A-123');
    d.AddDebitorFinancialAccount('DE21860000000086001055', '');

    d.AddTradePaymentTerms(
      'Der Betrag in H'+#$00F6+'he von EUR 235,62 wird am 20.03.2018 von Ihrem Konto per SEPA-Lastschrift eingezogen.');

    d.SetTotals(
      {lineTotalAmount=}   198.00,
      {chargeTotalAmount=} 0.00,
      {allowanceTotalAmount=} 0.00,
      {taxBasisAmount=}    198.00,
      {taxTotalAmount=}    37.62,
      {grandTotalAmount=}  235.62,
      {totalPrepaidAmount=} 0.00,
      {duePayableAmount=}  235.62
    );

    d.AddSellerTaxRegistration('201/113/40209', TZUGFeRDTaxRegistrationSchemeID.FC);
    d.AddSellerTaxRegistration('DE123456789', TZUGFeRDTaxRegistrationSchemeID.VA);

    d.AddApplicableTradeTax(
      {calculatedAmount=} 198.00 / 100 * 19.00,
      {basisAmount=}      198.00,
      {percent=}          19.00,
      {typeCode=}         TZUGFeRDTaxTypes.VAT,
      {categoryCode=}     TZUGFeRDTaxCategoryCodes.S
    );

    ms := TMemoryStream.Create;
    try
      d.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      SetLength(bytes, ms.Size);
      ms.Position := 0;
      ms.ReadBuffer(bytes[0], ms.Size);
      content := TEncoding.UTF8.GetString(bytes);

      Assert.IsFalse(TRegEx.IsMatch(content, '<cac:PaymentMandate.*>.*<cbc:Name.*>.*</cac:PaymentMandate>', [roSingleLine]));
      Assert.IsFalse(TRegEx.IsMatch(content, '<cac:PaymentMandate.*>.*<cac:FinancialInstitutionBranch.*></cac:PaymentMandate>', [roSingleLine]));
    finally
      ms.Free;
    end;
  finally
    d.Free;
  end;
end;

procedure TXRechnungUBLTests.TestInDebitInvoiceThePaymentMandateIdShouldExist;
var
  d: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  content: string;
  bytes: TBytes;
begin
  d := TZUGFeRDInvoiceDescriptor.Create;
  try
    d.Type_ := TZUGFeRDInvoiceType.Invoice;
    d.InvoiceNo := '471102';
    d.Currency := TZUGFeRDCurrencyCodes.EUR;
    d.InvoiceDate := EncodeDate(2018, 3, 5);

    d._AddTradeLineItem('1',
      {name=}            'Trennbl'+#$00E4+'tter A4',
      {netUnitPrice=}    TZUGFeRDNullableParam<Currency>.Create(9.9),
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.H87),
      {unitQuantity=}    nil,
      {grossUnitPrice=}  TZUGFeRDNullableParam<Currency>.Create(11.781),
      {billedQuantity=}  20,
      {lineTotalAmount=} TZUGFeRDNullableParam<Currency>.Create(0),
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      19.0,
      {comment=}         '',
      {id=}              TZUGFeRDGlobalID.CreateWithParams(TZUGFeRDGlobalIDSchemeIdentifiers.EAN, '4012345001235'),
      {sellerAssignedID=} 'TB100A4'
    );

    d.SetSeller(
      {name=}     'Lieferant GmbH',
      {postcode=} '80333',
      {city=}     'M'+#$00FC+'nchen',
      {street=}   'Lieferantenstra'+#$00DF+'e 20',
      {country=}  TZUGFeRDNullableParam<TZUGFeRDCountryCodes>.Create(TZUGFeRDCountryCodes.DE),
      {id=}       '',
      {globalID=} TZUGFeRDGlobalID.CreateWithParams(TZUGFeRDGlobalIDSchemeIdentifiers.GLN, '4000001123452'),
      {legalOrg=} TZUGFeRDLegalOrganization.CreateWithParams(TZUGFeRDNullableParam<TZUGFeRDGlobalIDSchemeIdentifiers>.Create(TZUGFeRDGlobalIDSchemeIdentifiers.GLN), '4000001123452', 'Lieferant GmbH')
    );

    d.SetBuyer(
      {name=}     'Kunden AG Mitte',
      {postcode=} '69876',
      {city=}     'Frankfurt',
      {street=}   'Kundenstra'+#$00DF+'e 15',
      {country=}  TZUGFeRDNullableParam<TZUGFeRDCountryCodes>.Create(TZUGFeRDCountryCodes.DE),
      {id=}       'GE2020211',
      {globalID=} TZUGFeRDGlobalID.CreateWithParams(TZUGFeRDGlobalIDSchemeIdentifiers.GLN, '4000001987658')
    );

    d.SetPaymentMeansSepaDirectDebit('DE98ZZZ09999999999', 'REF A-123');
    d.AddDebitorFinancialAccount('DE21860000000086001055', '');

    d.AddTradePaymentTerms(
      'Der Betrag in H'+#$00F6+'he von EUR 235,62 wird am 20.03.2018 von Ihrem Konto per SEPA-Lastschrift eingezogen.');

    d.SetTotals(
      {lineTotalAmount=}   198.00,
      {chargeTotalAmount=} 0.00,
      {allowanceTotalAmount=} 0.00,
      {taxBasisAmount=}    198.00,
      {taxTotalAmount=}    37.62,
      {grandTotalAmount=}  235.62,
      {totalPrepaidAmount=} 0.00,
      {duePayableAmount=}  235.62
    );

    d.AddSellerTaxRegistration('201/113/40209', TZUGFeRDTaxRegistrationSchemeID.FC);
    d.AddSellerTaxRegistration('DE123456789', TZUGFeRDTaxRegistrationSchemeID.VA);

    d.AddApplicableTradeTax(
      {calculatedAmount=} 198.00 / 100 * 19.00,
      {basisAmount=}      198.00,
      {percent=}          19.00,
      {typeCode=}         TZUGFeRDTaxTypes.VAT,
      {categoryCode=}     TZUGFeRDTaxCategoryCodes.S
    );

    ms := TMemoryStream.Create;
    try
      d.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      SetLength(bytes, ms.Size);
      ms.Position := 0;
      ms.ReadBuffer(bytes[0], ms.Size);
      content := TEncoding.UTF8.GetString(bytes);

      Assert.IsTrue(TRegEx.IsMatch(content,
        '<cac:PaymentMeans.*>.*<cac:PaymentMandate.*>.*<cbc:ID.*>REF A-123</cbc:ID.*>.*</cac:PaymentMandate>',
        [roSingleLine]));
    finally
      ms.Free;
    end;
  finally
    d.Free;
  end;
end;

procedure TXRechnungUBLTests.TestInvoiceWithoutOrderReferenceShouldNotWriteEmptyOrderReferenceElement;
var
  d: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  content: string;
  bytes: TBytes;
begin
  d := TZUGFeRDInvoiceDescriptor.Create;
  try
    d.Type_ := TZUGFeRDInvoiceType.Invoice;
    d.InvoiceNo := '471102';
    d.Currency := TZUGFeRDCurrencyCodes.EUR;
    d.InvoiceDate := EncodeDate(2018, 3, 5);

    d._AddTradeLineItem('1',
      {name=}            'Trennbl'+#$00E4+'tter A4',
      {netUnitPrice=}    TZUGFeRDNullableParam<Currency>.Create(9.9),
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.H87),
      {unitQuantity=}    nil,
      {grossUnitPrice=}  TZUGFeRDNullableParam<Currency>.Create(11.781),
      {billedQuantity=}  20,
      {lineTotalAmount=} TZUGFeRDNullableParam<Currency>.Create(0),
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      19.0,
      {comment=}         '',
      {id=}              TZUGFeRDGlobalID.CreateWithParams(TZUGFeRDGlobalIDSchemeIdentifiers.EAN, '4012345001235'),
      {sellerAssignedID=} 'TB100A4'
    );

    d.SetSeller(
      {name=}     'Lieferant GmbH',
      {postcode=} '80333',
      {city=}     'M'+#$00FC+'nchen',
      {street=}   'Lieferantenstra'+#$00DF+'e 20',
      {country=}  TZUGFeRDNullableParam<TZUGFeRDCountryCodes>.Create(TZUGFeRDCountryCodes.DE),
      {id=}       '',
      {globalID=} TZUGFeRDGlobalID.CreateWithParams(TZUGFeRDGlobalIDSchemeIdentifiers.GLN, '4000001123452'),
      {legalOrg=} TZUGFeRDLegalOrganization.CreateWithParams(TZUGFeRDNullableParam<TZUGFeRDGlobalIDSchemeIdentifiers>.Create(TZUGFeRDGlobalIDSchemeIdentifiers.GLN), '4000001123452', 'Lieferant GmbH')
    );

    d.SetBuyer(
      {name=}     'Kunden AG Mitte',
      {postcode=} '69876',
      {city=}     'Frankfurt',
      {street=}   'Kundenstra'+#$00DF+'e 15',
      {country=}  TZUGFeRDNullableParam<TZUGFeRDCountryCodes>.Create(TZUGFeRDCountryCodes.DE),
      {id=}       'GE2020211',
      {globalID=} TZUGFeRDGlobalID.CreateWithParams(TZUGFeRDGlobalIDSchemeIdentifiers.GLN, '4000001987658')
    );

    d.SetPaymentMeansSepaDirectDebit('DE98ZZZ09999999999', 'REF A-123');
    d.AddDebitorFinancialAccount('DE21860000000086001055', '');

    d.AddTradePaymentTerms(
      'Der Betrag in H'+#$00F6+'he von EUR 235,62 wird am 20.03.2018 von Ihrem Konto per SEPA-Lastschrift eingezogen.');

    d.SetTotals(
      {lineTotalAmount=}   198.00,
      {chargeTotalAmount=} 0.00,
      {allowanceTotalAmount=} 0.00,
      {taxBasisAmount=}    198.00,
      {taxTotalAmount=}    37.62,
      {grandTotalAmount=}  235.62,
      {totalPrepaidAmount=} 0.00,
      {duePayableAmount=}  235.62
    );

    d.AddSellerTaxRegistration('201/113/40209', TZUGFeRDTaxRegistrationSchemeID.FC);
    d.AddSellerTaxRegistration('DE123456789', TZUGFeRDTaxRegistrationSchemeID.VA);

    d.AddApplicableTradeTax(
      {calculatedAmount=} 198.00 / 100 * 19.00,
      {basisAmount=}      198.00,
      {percent=}          19.00,
      {typeCode=}         TZUGFeRDTaxTypes.VAT,
      {categoryCode=}     TZUGFeRDTaxCategoryCodes.S
    );

    ms := TMemoryStream.Create;
    try
      d.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      SetLength(bytes, ms.Size);
      ms.Position := 0;
      ms.ReadBuffer(bytes[0], ms.Size);
      content := TEncoding.UTF8.GetString(bytes);

      Assert.IsFalse(content.Contains('OrderReference'));
    finally
      ms.Free;
    end;
  finally
    d.Free;
  end;
end;

procedure TXRechnungUBLTests.TestApplicableTradeTaxWithExemption;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  taxCount: Integer;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    taxCount := desc.Taxes.Count;
    desc.AddApplicableTradeTax(23.00, 123.00, 23, TZUGFeRDTaxTypes.VAT, TZUGFeRDTaxCategoryCodes.S,
      nil,
      TZUGFeRDNullableParam<TZUGFeRDTaxExemptionReasonCodes>.Create(TZUGFeRDTaxExemptionReasonCodes.VATEX_EU_132),
      'Tax exemption reason');

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.IsNotNull(loadedInvoice);
        Assert.AreEqual<NativeInt>(taxCount + 1, loadedInvoice.Taxes.Count);
        Assert.AreEqual('Tax exemption reason', loadedInvoice.Taxes[loadedInvoice.Taxes.Count - 1].ExemptionReason);
        Assert.AreEqual(TZUGFeRDTaxExemptionReasonCodes.VATEX_EU_132, loadedInvoice.Taxes[loadedInvoice.Taxes.Count - 1].ExemptionReasonCode.Value);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestNote;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  note: string;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    note := TGUID.NewGuid.ToString;
    desc.AddNote(note);

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.IsNotNull(loadedInvoice);
        Assert.AreEqual<NativeInt>(3, loadedInvoice.Notes.Count); // 2 notes are already added by the InvoiceProvider
        Assert.AreEqual(note, loadedInvoice.Notes[loadedInvoice.Notes.Count - 1].Content);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestDespatchDocumentReference;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  reference: string;
  adviseDate: TDateTime;
begin
  reference := TGUID.NewGuid.ToString;
  adviseDate := Date;

  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.SetDespatchAdviceReferencedDocument(reference, TZUGFeRDNullableParam<TDateTime>.Create(adviseDate));

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.IsNotNull(loadedInvoice);
        Assert.IsNotNull(loadedInvoice.DespatchAdviceReferencedDocument);
        Assert.AreEqual(reference, loadedInvoice.DespatchAdviceReferencedDocument.ID);
        Assert.IsFalse(loadedInvoice.DespatchAdviceReferencedDocument.IssueDateTime.HasValue); // not defined in Peppol standard!
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestReceivingAdviceDocumentReference;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  reference: string;
  adviceDate: TDateTime;
  bytes: TBytes;
  xmlContent: string;
begin
  reference := 'RAR123456789';
  adviceDate := EncodeDate(2024, 5, 14);

  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.SetReceivingAdviceReferencedDocument(reference,
      TZUGFeRDNullableParam<TDateTime>.Create(adviceDate));

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;
      SetLength(bytes, ms.Size);
      ms.ReadBuffer(bytes[0], ms.Size);
      xmlContent := TEncoding.UTF8.GetString(bytes);

      Assert.IsTrue(TRegEx.IsMatch(xmlContent,
        '<cac:ReceiptDocumentReference>\s*<cbc:ID>' + reference + '</cbc:ID>\s*</cac:ReceiptDocumentReference>'));
      Assert.IsFalse(TRegEx.IsMatch(xmlContent,
        '<cac:ReceiptDocumentReference>.*<cbc:IssueDate>', [roSingleLine]));

      ms.Position := 0;
      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.IsNotNull(loadedInvoice.ReceivingAdviceReferencedDocument);
        Assert.AreEqual(reference, loadedInvoice.ReceivingAdviceReferencedDocument.ID);
        Assert.IsFalse(loadedInvoice.ReceivingAdviceReferencedDocument.IssueDateTime.HasValue); // not defined in Peppol standard!
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestSampleCreditNote326;
var
  desc: TZUGFeRDInvoiceDescriptor;
begin
  desc := TZUGFeRDInvoiceDescriptor.Load(DemodataPath('xRechnung\ubl-cn-br-de-17-test-557-code-326.xml'));
  try
    Assert.AreEqual(TZUGFeRDInvoiceType.PartialInvoice, desc.Type_);
    Assert.AreEqual<NativeInt>(1, desc.Notes.Count);
    Assert.AreEqual('Invoice Note Description', desc.Notes[0].Content);
    Assert.AreEqual<NativeInt>(2, desc.TradeLineItems.Count);
    Assert.AreEqual('Beratung', desc.TradeLineItems[0].Name);
    Assert.AreEqual('Anforderungmanagament', desc.TradeLineItems[0].Description);
    Assert.AreEqual('Beratung', desc.TradeLineItems[desc.TradeLineItems.Count - 1].Name);
    Assert.AreEqual('', desc.TradeLineItems[desc.TradeLineItems.Count - 1].Description);
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestSampleCreditNote384;
var
  desc: TZUGFeRDInvoiceDescriptor;
begin
  desc := TZUGFeRDInvoiceDescriptor.Load(DemodataPath('xRechnung\ubl-cn-br-de-17-test-559-code-384.xml'));
  try
    Assert.AreEqual(TZUGFeRDInvoiceType.Correction, desc.Type_);
    Assert.AreEqual<NativeInt>(1, desc.Notes.Count);
    Assert.AreEqual('Invoice Note Description', desc.Notes[0].Content);
    Assert.AreEqual<NativeInt>(2, desc.TradeLineItems.Count);
    Assert.AreEqual('Beratung', desc.TradeLineItems[0].Name);
    Assert.AreEqual('Anforderungmanagament', desc.TradeLineItems[0].Description);
    Assert.AreEqual('Beratung', desc.TradeLineItems[desc.TradeLineItems.Count - 1].Name);
    Assert.AreEqual('', desc.TradeLineItems[desc.TradeLineItems.Count - 1].Description);
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestReferenceXRechnung21UBL;
var
  desc: TZUGFeRDInvoiceDescriptor;
begin
  desc := TZUGFeRDInvoiceDescriptor.Load(DemodataPath('xRechnung\xRechnung UBL.xml'));
  try
    Assert.AreEqual(TZUGFeRDProfile.XRechnung, desc.Profile);
    Assert.AreEqual(TZUGFeRDInvoiceType.Invoice, desc.Type_);

    Assert.AreEqual('0815-99-1-a', desc.InvoiceNo);
    Assert.AreEqual<TDateTime>(EncodeDate(2020, 6, 21), desc.InvoiceDate);
    Assert.AreEqual('0815-99-1-a', desc.PaymentReference);
    Assert.AreEqual('0815-99-1', desc.OrderNo);
    Assert.AreEqual(TZUGFeRDCurrencyCodes.EUR, desc.Currency);

    Assert.AreEqual('Rechnungs Roulette GmbH & Co KG', desc.Buyer.Name);
    Assert.AreEqual('Klein Schlappstadt a.d. Lusche', desc.Buyer.City);
    Assert.AreEqual('12345', desc.Buyer.Postcode);
    Assert.AreEqual(TZUGFeRDCountryCodes.DE, desc.Buyer.Country.Value);
    Assert.AreEqual('Beispielgasse 17b', desc.Buyer.Street);
    Assert.AreEqual('', desc.Buyer.SpecifiedLegalOrganization.TradingBusinessName);

    Assert.AreEqual('Manfred Mustermann', desc.BuyerContact.Name);
    Assert.AreEqual('manfred.mustermann@rr.de', desc.BuyerContact.EmailAddress);
    Assert.AreEqual('012345 98 765 - 44', desc.BuyerContact.PhoneNo);

    Assert.AreEqual('Harry Hirsch Holz- und Trockenbau', desc.Seller.Name);
    Assert.AreEqual('Klein Schlappstadt a.d. Lusche', desc.Seller.City);
    Assert.AreEqual('12345', desc.Seller.Postcode);
    Assert.AreEqual(TZUGFeRDCountryCodes.DE, desc.Seller.Country.Value);
    Assert.AreEqual('Beispielgasse 17a', desc.Seller.Street);
    Assert.AreEqual('', desc.Seller.SpecifiedLegalOrganization.TradingBusinessName);

    Assert.AreEqual('Harry Hirsch', desc.SellerContact.Name);
    Assert.AreEqual('harry.hirsch@hhhtb.de', desc.SellerContact.EmailAddress);
    Assert.AreEqual('012345 78 657 - 8', desc.SellerContact.PhoneNo);

    Assert.AreEqual<NativeInt>(2, desc.TradeLineItems.Count);

    Assert.AreEqual('0815', desc.TradeLineItems[0].SellerAssignedID);
    Assert.AreEqual('Leimbinder', desc.TradeLineItems[0].Name);
    Assert.AreEqual('Leimbinder 2x18m; Birke', desc.TradeLineItems[0].Description);
    Assert.AreEqual<Currency>(1, desc.TradeLineItems[0].BilledQuantity);
    Assert.AreEqual<Currency>(1245.98, desc.TradeLineItems[0].LineTotalAmount);
    Assert.AreEqual<Currency>(19, desc.TradeLineItems[0].TaxPercent);

    Assert.AreEqual('MON', desc.TradeLineItems[1].SellerAssignedID);
    Assert.AreEqual('Montage', desc.TradeLineItems[1].Name);
    Assert.AreEqual('Montage durch Fachpersonal', desc.TradeLineItems[1].Description);
    Assert.AreEqual<Currency>(1, desc.TradeLineItems[1].BilledQuantity);
    Assert.AreEqual<Currency>(200.00, desc.TradeLineItems[1].LineTotalAmount);
    Assert.AreEqual<Currency>(7, desc.TradeLineItems[1].TaxPercent);

    Assert.AreEqual<Currency>(1445.98, desc.LineTotalAmount.Value);
    Assert.AreEqual<Currency>(250.74, desc.TaxTotalAmount.Value);
    Assert.AreEqual<Currency>(1696.72, desc.GrandTotalAmount.Value);
    Assert.AreEqual<Currency>(1696.72, desc.DuePayableAmount.Value);

    Assert.AreEqual<Currency>(236.74, desc.Taxes[0].TaxAmount);
    Assert.AreEqual<Currency>(1245.98, desc.Taxes[0].BasisAmount);
    Assert.AreEqual<Currency>(19, desc.Taxes[0].Percent);
    Assert.AreEqual(TZUGFeRDTaxTypes.VAT, desc.Taxes[0].TypeCode.Value);
    Assert.AreEqual(TZUGFeRDTaxCategoryCodes.S, desc.Taxes[0].CategoryCode.Value);

    Assert.AreEqual<Currency>(14.0000, desc.Taxes[1].TaxAmount);
    Assert.AreEqual<Currency>(200.00, desc.Taxes[1].BasisAmount);
    Assert.AreEqual<Currency>(7, desc.Taxes[1].Percent);
    Assert.AreEqual(TZUGFeRDTaxTypes.VAT, desc.Taxes[1].TypeCode.Value);
    Assert.AreEqual(TZUGFeRDTaxCategoryCodes.S, desc.Taxes[1].CategoryCode.Value);

    Assert.AreEqual<TDateTime>(EncodeDate(2020, 6, 21), desc.PaymentTermsList[0].DueDate.Value);

    Assert.AreEqual('DE12500105170648489890', desc.CreditorBankAccounts[0].IBAN);
    Assert.AreEqual('INGDDEFFXXX', desc.CreditorBankAccounts[0].BIC);
    Assert.AreEqual('Harry Hirsch', desc.CreditorBankAccounts[0].Name);

    Assert.AreEqual<TZUGFeRDPaymentMeansTypeCodes>(TZUGFeRDPaymentMeansTypeCodes.CreditTransferNonSEPA, desc.PaymentMeans.TypeCode.Value);
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestDecimals;
var
  desc: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  netUnitPrice, lineTotalTotalAmount, taxBasisAmount, grandTotalAmount, duePayableAmount: Currency;
  invoiceAsString: string;
  bytes: TBytes;
  rounded2, rounded4: Currency;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.TradeLineItems.Clear;

    netUnitPrice := 9.1235; // Currency has 4 decimal places in Delphi
    lineTotalTotalAmount := 123.4568;
    taxBasisAmount := 123.4568;
    grandTotalAmount := 123.4568;
    duePayableAmount := 123.4568;

    desc.LineTotalAmount := lineTotalTotalAmount;
    desc.TaxBasisAmount := taxBasisAmount;
    desc.GrandTotalAmount := grandTotalAmount;
    desc.DuePayableAmount := duePayableAmount;

    desc._AddTradeLineItem('1',
      {name=}            'Trennbl'+#$00E4+'tter A4',
      {netUnitPrice=}    TZUGFeRDNullableParam<Currency>.Create(netUnitPrice),
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.H87),
      {unitQuantity=}    nil,
      {grossUnitPrice=}  nil,
      {billedQuantity=}  20,
      {lineTotalAmount=} TZUGFeRDNullableParam<Currency>.Create(0),
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      19,
      {comment=}         '',
      {id=}              TZUGFeRDGlobalID.CreateWithParams(TZUGFeRDGlobalIDSchemeIdentifiers.EAN, '4012345001235'),
      {sellerAssignedID=} 'TB100A4'
    );

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      desc.Free;
      desc := TZUGFeRDInvoiceDescriptor.Load(ms);

      SetLength(bytes, ms.Size);
      ms.Position := 0;
      ms.ReadBuffer(bytes[0], ms.Size);
      invoiceAsString := TEncoding.UTF8.GetString(bytes);

      // PriceAmount might have 4 decimals
      rounded2 := SimpleRoundTo(netUnitPrice, -2);
      rounded4 := SimpleRoundTo(netUnitPrice, -4);
      Assert.IsFalse(invoiceAsString.Contains('>' + FormatFloat('0.00', rounded2, TFormatSettings.Invariant) + '<'));
      Assert.IsTrue(invoiceAsString.Contains('>' + FormatFloat('0.0000', rounded4, TFormatSettings.Invariant) + '<'));
      Assert.AreEqual<Currency>(rounded4, desc.TradeLineItems[0].NetUnitPrice.Value);

      // Grand total, due payable etc. must have two decimals max
      rounded2 := SimpleRoundTo(lineTotalTotalAmount, -2);
      rounded4 := SimpleRoundTo(lineTotalTotalAmount, -4);
      Assert.IsTrue(invoiceAsString.Contains('>' + FormatFloat('0.00', rounded2, TFormatSettings.Invariant) + '<'));
      Assert.IsFalse(invoiceAsString.Contains('>' + FormatFloat('0.0000', rounded4, TFormatSettings.Invariant) + '<'));
      Assert.AreEqual<Currency>(rounded2, desc.LineTotalAmount.Value);

      rounded2 := SimpleRoundTo(taxBasisAmount, -2);
      rounded4 := SimpleRoundTo(taxBasisAmount, -4);
      Assert.IsTrue(invoiceAsString.Contains('>' + FormatFloat('0.00', rounded2, TFormatSettings.Invariant) + '<'));
      Assert.IsFalse(invoiceAsString.Contains('>' + FormatFloat('0.0000', rounded4, TFormatSettings.Invariant) + '<'));
      Assert.AreEqual<Currency>(rounded2, desc.TaxBasisAmount.Value);

      rounded2 := SimpleRoundTo(grandTotalAmount, -2);
      rounded4 := SimpleRoundTo(grandTotalAmount, -4);
      Assert.IsTrue(invoiceAsString.Contains('>' + FormatFloat('0.00', rounded2, TFormatSettings.Invariant) + '<'));
      Assert.IsFalse(invoiceAsString.Contains('>' + FormatFloat('0.0000', rounded4, TFormatSettings.Invariant) + '<'));
      Assert.AreEqual<Currency>(rounded2, desc.GrandTotalAmount.Value);

      rounded2 := SimpleRoundTo(duePayableAmount, -2);
      rounded4 := SimpleRoundTo(duePayableAmount, -4);
      Assert.IsTrue(invoiceAsString.Contains('>' + FormatFloat('0.00', rounded2, TFormatSettings.Invariant) + '<'));
      Assert.IsFalse(invoiceAsString.Contains('>' + FormatFloat('0.0000', rounded4, TFormatSettings.Invariant) + '<'));
      Assert.AreEqual<Currency>(rounded2, desc.DuePayableAmount.Value);
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestDesignatedProductClassificationWithFullClassification;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  content: string;
  bytes: TBytes;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.TradeLineItems[0].AddDesignatedProductClassification(
      TZUGFeRDDesignatedProductClassificationClassCodes.HS,
      'List Version ID Value',
      'Class Code',
      'Class Name');

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);

      // string comparison
      ms.Position := 0;
      SetLength(bytes, ms.Size);
      ms.ReadBuffer(bytes[0], ms.Size);
      content := TEncoding.UTF8.GetString(bytes);
      Assert.IsTrue(content.Contains('<cac:CommodityClassification>'));
      Assert.IsTrue(content.Contains('<cbc:ItemClassificationCode listID="HS" listVersionID="List Version ID Value">Class Code</cbc:ItemClassificationCode>'));
      Assert.IsTrue(content.Contains('</cac:CommodityClassification>'));

      // structure comparison
      ms.Position := 0;
      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.AreEqual(TZUGFeRDDesignatedProductClassificationClassCodes.HS, loadedInvoice.TradeLineItems[0].DesignedProductClassifications[0].ListID.Value);
        Assert.AreEqual('List Version ID Value', loadedInvoice.TradeLineItems[0].DesignedProductClassifications[0].ListVersionID);
        Assert.AreEqual('Class Code', loadedInvoice.TradeLineItems[0].DesignedProductClassifications[0].ClassCode);
        Assert.AreEqual('', loadedInvoice.TradeLineItems[0].DesignedProductClassifications[0].ClassName_);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestBasicCreditNote;
var
  desc: TZUGFeRDInvoiceDescriptor;
begin
  desc := TZUGFeRDInvoiceDescriptor.Load(DemodataPath('xRechnung\ubl-cn-br-de-17-test-559-code-384.xml'));
  try
    Assert.AreEqual(TZUGFeRDInvoiceType.Correction, desc.Type_);
    Assert.AreEqual<NativeInt>(2, desc.TradeLineItems.Count);
    Assert.AreEqual<Currency>(33, desc.TradeLineItems[0].BilledQuantity);
    Assert.AreEqual(TZUGFeRDQuantityCodes.XPP, desc.TradeLineItems[0].UnitCode.Value);
    Assert.AreEqual<Currency>(42, desc.TradeLineItems[desc.TradeLineItems.Count - 1].BilledQuantity);
    Assert.AreEqual(TZUGFeRDQuantityCodes.XPP, desc.TradeLineItems[desc.TradeLineItems.Count - 1].UnitCode.Value);
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestCreaditNoteTagNS0;
var
  desc: TZUGFeRDInvoiceDescriptor;
begin
  desc := TZUGFeRDInvoiceDescriptor.Load(DemodataPath('xRechnung\maxRechnung_creditnote.xml'));
  try
    Assert.AreEqual(TZUGFeRDProfile.XRechnung, desc.Profile);
    Assert.AreEqual('1234567890', desc.InvoiceNo);
    Assert.AreEqual<TDateTime>(EncodeDate(2018, 10, 15), desc.InvoiceDate);
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestNonStandardDateTimeFormat;
var
  desc: TZUGFeRDInvoiceDescriptor;
begin
  desc := TZUGFeRDInvoiceDescriptor.Load(DemodataPath('xRechnung\01.01a-INVOICE_ubl.xml'));
  try
    Assert.AreEqual<TDateTime>(EncodeDate(2016, 04, 04), desc.InvoiceDate);
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestDontMixInvoicePeriodWithTradeLineItem;
var
  desc: TZUGFeRDInvoiceDescriptor;
begin
  desc := TZUGFeRDInvoiceDescriptor.Load(DemodataPath('xRechnung\01.01a-INVOICE_ubl.xml'));
  try
    Assert.IsFalse(desc.BillingPeriodStart.HasValue);
    Assert.IsFalse(desc.BillingPeriodEnd.HasValue);
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestSellerPartyDescription;
var
  desc: TZUGFeRDInvoiceDescriptor;
begin
  desc := TZUGFeRDInvoiceDescriptor.Load(DemodataPath('xRechnung\maxRechnung_creditnote.xml'));
  try
    Assert.AreEqual('Weitere rechtliche' + #10 + #9#9#9#9#9 + 'Informationen', desc.Seller.Description);
  finally
    desc.Free;
  end;
end;

procedure TXRechnungUBLTests.TestBuyerSellerSchemeIds;
var
  desc, loadedInvoice: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.Buyer.ID := TZUGFeRDGlobalID.CreateWithParams(TZUGFeRDGlobalIDSchemeIdentifiers.DUNS, '123456789');
    desc.Seller.ID := TZUGFeRDGlobalID.CreateWithParams(TZUGFeRDGlobalIDSchemeIdentifiers.AbnScheme, '987654321');
    desc.Buyer.SpecifiedLegalOrganization := TZUGFeRDLegalOrganization.CreateWithParams(
      TZUGFeRDNullableParam<TZUGFeRDGlobalIDSchemeIdentifiers>.Create(TZUGFeRDGlobalIDSchemeIdentifiers.DUNS),
      '123456789',
      'Buyer Company Ltd.');
    desc.Seller.SpecifiedLegalOrganization := TZUGFeRDLegalOrganization.CreateWithParams(
      TZUGFeRDNullableParam<TZUGFeRDGlobalIDSchemeIdentifiers>.Create(TZUGFeRDGlobalIDSchemeIdentifiers.AbnScheme),
      '987654321',
      'Seller Company Ltd.');

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;

      loadedInvoice := TZUGFeRDInvoiceDescriptor.Load(ms);
      try
        Assert.AreEqual<TZUGFeRDGlobalIDSchemeIdentifiers>(TZUGFeRDGlobalIDSchemeIdentifiers.DUNS, loadedInvoice.Buyer.ID.SchemeID.Value);
        Assert.AreEqual('123456789', loadedInvoice.Buyer.ID.ID);
        Assert.AreEqual<TZUGFeRDGlobalIDSchemeIdentifiers>(TZUGFeRDGlobalIDSchemeIdentifiers.AbnScheme, loadedInvoice.Seller.ID.SchemeID.Value);
        Assert.AreEqual('987654321', loadedInvoice.Seller.ID.ID);

        Assert.AreEqual<TZUGFeRDGlobalIDSchemeIdentifiers>(TZUGFeRDGlobalIDSchemeIdentifiers.DUNS, loadedInvoice.Buyer.SpecifiedLegalOrganization.ID.SchemeID.Value);
        Assert.AreEqual('123456789', loadedInvoice.Buyer.SpecifiedLegalOrganization.ID.ID);
        Assert.AreEqual<TZUGFeRDGlobalIDSchemeIdentifiers>(TZUGFeRDGlobalIDSchemeIdentifiers.AbnScheme, loadedInvoice.Seller.SpecifiedLegalOrganization.ID.SchemeID.Value);
        Assert.AreEqual('987654321', loadedInvoice.Seller.SpecifiedLegalOrganization.ID.ID);
      finally
        loadedInvoice.Free;
      end;
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

/// <summary>
/// BT-131 is mandatory in cac:InvoiceLine. If it is missing from the descriptor,
/// the writer calculates it from the net price, invoiced quantity and price base
/// quantity instead of omitting the element.
/// </summary>
procedure TXRechnungUBLTests.TestLineExtensionAmountIsCalculatedWhenMissing;
var
  desc: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  bytes: TBytes;
  xmlContent: string;
begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    desc.TradeLineItems.Clear;

    // 100,00 je 10 Stueck bei 2 berechneten Stueck ergibt einen Positionsbetrag
    // von 20,00; LineTotalAmount bleibt bewusst ungesetzt.
    var lineItem := desc.AddTradeLineItem(
      {name=}            'Testartikel',
      {netUnitPrice=}    TZUGFeRDNullableParam<Currency>.Create(100),
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.H87),
      {unitQuantity=}    TZUGFeRDNullableParam<Currency>.Create(10),
      {grossUnitPrice=}  nil,
      {billedQuantity=}  2,
      {lineTotalAmount=} nil,
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      19.0);
    Assert.IsFalse(lineItem.LineTotalAmount.HasValue, 'Der Test setzt eine Position ohne BT-131 voraus');

    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      ms.Position := 0;
      SetLength(bytes, ms.Size);
      ms.ReadBuffer(bytes[0], ms.Size);
      xmlContent := TEncoding.UTF8.GetString(bytes);

      Assert.IsTrue(Pos('<cbc:LineExtensionAmount currencyID="EUR">20.00</cbc:LineExtensionAmount>', xmlContent) > 0,
        'Der Positionsbetrag wurde nicht aus Preis und Menge gebildet:'#13#10 + xmlContent);
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;
end;

/// <summary>
/// PEPPOL-EN16931-R120 includes BG-27 allowances and BG-28 charges in BT-131.
/// A BG-29 price allowance is already reflected in BT-146 and must not be
/// subtracted a second time.
/// </summary>
procedure TXRechnungUBLTests.TestCalculatedLineExtensionAmountIncludesLineLevelAdjustments;
var
  Descriptor: TZUGFeRDInvoiceDescriptor;
  LineItem: TZUGFeRDTradeLineItem;
  XmlContent: string;
begin
  Descriptor := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    Descriptor.TradeLineItems.Clear;
    LineItem := Descriptor.AddTradeLineItem(
      {name=}            'Line adjustments',
      {netUnitPrice=}    TZUGFeRDNullableParam<Currency>.Create(100),
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.H87),
      {unitQuantity=}    TZUGFeRDNullableParam<Currency>.Create(10),
      {grossUnitPrice=}  TZUGFeRDNullableParam<Currency>.Create(110),
      {billedQuantity=}  2,
      {lineTotalAmount=} nil,
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      19.0);
    LineItem.AddTradeAllowance(TZUGFeRDCurrencyCodes.EUR,
      TZUGFeRDNullableParam<Currency>.Create(110), 10, 'Price allowance');
    LineItem.AddSpecifiedTradeAllowance(TZUGFeRDCurrencyCodes.EUR,
      TZUGFeRDNullableParam<Currency>.Create(20), 3, 'Line allowance');
    LineItem.AddSpecifiedTradeCharge(TZUGFeRDCurrencyCodes.EUR,
      TZUGFeRDNullableParam<Currency>.Create(20), 1, 'Line charge');

    XmlContent := SaveAsUBL(Descriptor);

    Assert.IsTrue(XmlContent.Contains('<cbc:LineExtensionAmount currencyID="EUR">18.00</cbc:LineExtensionAmount>'),
      'BT-131 does not include the BG-27 allowance and BG-28 charge exactly once:'#13#10 + XmlContent);
  finally
    Descriptor.Free;
  end;
end;

/// <summary>
/// BT-146 is mandatory and is required to calculate a missing BT-131. Writing
/// 0.00 would hide the missing source value and change the invoice semantics.
/// </summary>
procedure TXRechnungUBLTests.TestLineExtensionAmountCalculationRequiresNetUnitPrice;
var
  Descriptor: TZUGFeRDInvoiceDescriptor;
  Raised: Boolean;
begin
  Descriptor := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    Descriptor.TradeLineItems.Clear;
    Descriptor.AddTradeLineItem(
      {name=}            'Missing net price',
      {netUnitPrice=}    nil,
      {description=}     '',
      {unitCode=}        TZUGFeRDNullableParam<TZUGFeRDQuantityCodes>.Create(TZUGFeRDQuantityCodes.H87),
      {unitQuantity=}    nil,
      {grossUnitPrice=}  nil,
      {billedQuantity=}  2,
      {lineTotalAmount=} nil,
      {taxType=}         TZUGFeRDNullableParam<TZUGFeRDTaxTypes>.Create(TZUGFeRDTaxTypes.VAT),
      {categoryCode=}    TZUGFeRDNullableParam<TZUGFeRDTaxCategoryCodes>.Create(TZUGFeRDTaxCategoryCodes.S),
      {taxPercent=}      19.0);
    Raised := False;
    try
      SaveAsUBL(Descriptor);
    except
      on E: TZUGFeRDMissingDataException do
      begin
        Raised := True;
        Assert.IsTrue(E.Message.Contains('BT-146'),
          'The validation message does not identify BT-146: ' + E.Message);
      end;
    end;
    Assert.IsTrue(Raised, 'A missing net unit price was silently written as 0.00');
  finally
    Descriptor.Free;
  end;
end;

/// <summary>
/// PEPPOL-EN16931-R121 requires a positive price base quantity.
/// </summary>
procedure TXRechnungUBLTests.TestLineExtensionAmountCalculationRejectsZeroBaseQuantity;
begin
  AssertLineExtensionAmountCalculationRejectsBaseQuantity(0);
end;

/// <summary>
/// PEPPOL-EN16931-R121 also excludes negative price base quantities.
/// </summary>
procedure TXRechnungUBLTests.TestLineExtensionAmountCalculationRejectsNegativeBaseQuantity;
begin
  AssertLineExtensionAmountCalculationRejectsBaseQuantity(-1);
end;


/// <summary>
/// Der UBL-Reader leitet das Profil aus cbc:CustomizationID (BT-24) ab: XRechnung-URNs
/// ergeben XRechnung, reines EN 16931 ergibt Comfort, eine fremde CIUS wie Peppol BIS
/// Billing 3.0 bleibt Unknown und wird nicht stillschweigend zu XRechnung.
/// </summary>
procedure TXRechnungUBLTests.TestProfileIsReadFromCustomizationID;
const
  XRECHNUNG_30 = 'urn:cen.eu:en16931:2017#compliant#urn:xeinkauf.de:kosit:xrechnung_3.0';
var
  desc: TZUGFeRDInvoiceDescriptor;
  ms: TMemoryStream;
  bytes: TBytes;
  xml: string;

  function LoadWithCustomizationID(const customizationID: string;
    const nestedExtensionID: string = ''): TZUGFeRDProfile;
  var
    replaced: string;
    ss: TStringStream;
    loaded: TZUGFeRDInvoiceDescriptor;
  begin
    replaced := StringReplace(xml, XRECHNUNG_30, customizationID, []);
    Assert.IsTrue((customizationID = XRECHNUNG_30) or (replaced <> xml),
      'CustomizationID wurde im erzeugten UBL nicht gefunden.');
    if nestedExtensionID <> '' then
      // ext:UBLExtensions steht vor BT-24 und darf beliebigen Inhalt tragen; eine dort
      // verschachtelte cbc:CustomizationID darf nicht als BT-24 gelesen werden.
      replaced := StringReplace(replaced, '<cbc:CustomizationID>',
        '<ext:UBLExtensions xmlns:ext="urn:oasis:names:specification:ubl:schema:xsd:CommonExtensionComponents-2">' +
        '<ext:UBLExtension><ext:ExtensionContent><cbc:CustomizationID>' + nestedExtensionID +
        '</cbc:CustomizationID></ext:ExtensionContent></ext:UBLExtension></ext:UBLExtensions>' +
        '<cbc:CustomizationID>', []);
    ss := TStringStream.Create(replaced, TEncoding.UTF8);
    try
      ss.Position := 0;
      loaded := TZUGFeRDInvoiceDescriptor.Load(ss);
      try
        Result := loaded.Profile;
        Assert.AreEqual(customizationID, loaded.GuideLine, 'BT-24 muss unverändert in GuideLine stehen.');
      finally
        loaded.Free;
      end;
    finally
      ss.Free;
    end;
  end;

begin
  desc := TZUGFeRDInvoiceProvider.CreateInvoice;
  try
    ms := TMemoryStream.Create;
    try
      desc.Save(ms, TZUGFeRDVersion.Version23, TZUGFeRDProfile.XRechnung, TZUGFeRDFormats.UBL);
      SetLength(bytes, ms.Size);
      ms.Position := 0;
      ms.ReadBuffer(bytes[0], ms.Size);
      xml := TEncoding.UTF8.GetString(bytes);
    finally
      ms.Free;
    end;
  finally
    desc.Free;
  end;

  Assert.AreEqual(TZUGFeRDProfile.XRechnung, LoadWithCustomizationID(XRECHNUNG_30));
  Assert.AreEqual(TZUGFeRDProfile.XRechnung, LoadWithCustomizationID(
    'urn:cen.eu:en16931:2017#compliant#urn:xoev-de:kosit:standard:xrechnung_2.3'));
  Assert.AreEqual(TZUGFeRDProfile.XRechnung, LoadWithCustomizationID(
    'urn:cen.eu:en16931:2017#compliant#urn:xeinkauf.de:kosit:xrechnung_3.0#conformant#urn:xeinkauf.de:kosit:extension:xrechnung_3.0'));
  Assert.AreEqual(TZUGFeRDProfile.XRechnung, LoadWithCustomizationID(
    'urn:cen.eu:en16931:2017#compliant#urn:xoev-de:kosit:standard:xrechnung_2.3#conformant#urn:xoev-de:kosit:extension:xrechnung_2.3'));
  // XRechnung 1.2: der UBL-Writer kennt nur XRechnung, deshalb bewusst kein XRechnung1
  Assert.AreEqual(TZUGFeRDProfile.XRechnung, LoadWithCustomizationID(
    'urn:cen.eu:en16931:2017#compliant#urn:xoev-de:kosit:standard:xrechnung_1.2'));
  Assert.AreEqual(TZUGFeRDProfile.Comfort, LoadWithCustomizationID('urn:cen.eu:en16931:2017'));
  Assert.AreEqual(TZUGFeRDProfile.Unknown, LoadWithCustomizationID(
    'urn:cen.eu:en16931:2017#compliant#urn:fdc:peppol.eu:2017:poacc:billing:3.0'));
  // Fingierte oder zur Basis nicht passende Extension-Kennungen bleiben Unknown
  Assert.AreEqual(TZUGFeRDProfile.Unknown, LoadWithCustomizationID(
    'urn:cen.eu:en16931:2017#compliant#urn:xoev-de:kosit:standard:xrechnung_2.0#conformant#urn:xoev-de:kosit:extension:xrechnung_9.9'));
  Assert.AreEqual(TZUGFeRDProfile.Unknown, LoadWithCustomizationID(
    'urn:cen.eu:en16931:2017#compliant#urn:xeinkauf.de:kosit:xrechnung_3.0#conformant#urn:example.org:extension:xrechnung_3.0'));
  // Verschachtelte CustomizationID in ext:UBLExtensions darf BT-24 nicht verdrängen
  Assert.AreEqual(TZUGFeRDProfile.XRechnung, LoadWithCustomizationID(XRECHNUNG_30,
    'urn:cen.eu:en16931:2017#compliant#urn:fdc:peppol.eu:2017:poacc:billing:3.0'));
  Assert.AreEqual(TZUGFeRDProfile.Unknown, LoadWithCustomizationID(
    'urn:cen.eu:en16931:2017#compliant#urn:fdc:peppol.eu:2017:poacc:billing:3.0', XRECHNUNG_30));
end;

initialization
  TDUnitX.RegisterTestFixture(TXRechnungUBLTests);

end.
