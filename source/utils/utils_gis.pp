{ Xolmis Geographical Data library

  Copyright (C) 2023 Christian Beier <hello@christianbeier.studio>

  This source is free software; you can redistribute it and/or modify it under the terms of the GNU General
  Public License as published by the Free Software Foundation; either version 3 of the License, or (at your
  option) any later version.

  This code is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied
  warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
  details.

  You should have received a copy of the GNU General Public License along with this program.  If not,
  see <https://www.gnu.org/licenses/>.
}

unit utils_gis;

{$mode ObjFPC}{$H+}
{$modeSwitch advancedRecords}

interface

uses
  { System }
  Classes, Types, SysUtils, Math, LazUTF8, StrUtils, RegExpr, XMLRead, XMLWrite, DOM, Zipper, fgl, ModernEditButton,
  fpjson, jsonparser, jsonscanner, CSVDocument, DateUtils, TypInfo,
  { VCL }
  Forms, Controls, ExtCtrls, laz.VirtualTrees, mvMapViewer, EditBtn,
  { Data }
  DB, SQLDB, data_types;

const
  DATUM_A: Extended = 6378137;          // equatorial radius (in meters), semi major axis
  DATUM_B: Extended = 6356752.31424518; // semi minor axis
  N_0: Integer = 10000000;              // in meters (10000 km)
  K_0: Double = 0.9996;
  E_0: Integer = 500000;                // in meters (500 km)

type
  TMapCoordinateType = (mcDecimal, mcDMS, mcUTM);
  TMapAxis = (maBoth, maLongitude, maLatitude);
  TMapHemisphere = (mhNorth, mhSouth, mhEast, mhWest);

  TGazetteerAutofillType = (gatCountries, gatCities);

const
  GLOBE_HEMISPHERES: array[TMapHemisphere] of Char = ('N', 'S', 'E', 'W');
  UTM_BANDS: array[-9..10] of Char = ('C', 'D', 'E', 'F', 'G', 'H', 'J', 'K', 'L', 'M', 'N', 'P',
    'Q', 'R', 'S', 'T', 'U', 'V', 'W', 'X');
  DMS_SYMBOLS: set of Char = [#176, #186, #39, #146, #180, #34, #148];  { °, º, ', ’, ´, ", ” }

  GAZETTEER_AUTOFILL_SOURCE_FILE: String = 'countries+states+cities.json';

type

  TCoordinateFormatOptions = record
    IncludeSymbols: Boolean;   // DMS: ° ' "
    IncludeZone: Boolean;      // UTM: zone and band
    Precision: Integer;        // decimal places
    Separator: TSeparator;     // textual separator
    Axis: TMapAxis;            // one or both axis
  end;

  { TMapPoint }

  TMapPoint = record
    X, Y: Extended;
    Name: String;
    Notes: String;
    function FromString(aCoord: String; aSeparator: TSeparator = spSemicolon): Boolean;
    function ToString(aPrecision: Integer; aSeparator: TSeparator = spSemicolon): String;
  end;

  { TDMS }

  TDMS = record
    Degrees: Integer;
    Minutes: Integer;
    Seconds: Extended;
    Hemisphere: Char;
    Text: String;
    function FromString(aCoord: String): Boolean;
    function ToString(WithSymbols: Boolean = False): String;
  end;

  { TDMSPoint }

  TDMSPoint = record
    X, Y: TDMS;
    function FromString(aCoord: String; aSeparator: TSeparator = spSemicolon): Boolean;
    function ToString(WithSymbols: Boolean = False; aSeparator: TSeparator = spSemicolon): String;
  end;

  { TUTMPoint }

  TUTMPoint = record
    X: Extended;
    Y: Extended;
    Zone: Integer;
    Band: Char;
    Hemisphere: Char;
    function FromString(aCoord: String; aSeparator: TSeparator = spSemicolon): Boolean;
    function ToString(WithZone: Boolean = False; aSeparator: TSeparator = spNone): String;
  end;

  TMercatorPoint = record
    X, Y: Extended;
  end;

  { TMapPointObject }

  TMapPointObject = class
  private
    FData: TMapPoint;
  public
    constructor Create(aX, aY: Extended; aName: String = ''; aNote: String = '');
    property Data: TMapPoint read FData write FData;
  end;

  TMapPointList = specialize TFPGObjectList<TMapPointObject>;

  IMapCoordinate = interface ['{445B465E-F437-4AE2-9498-3EA48C228536}']
    function ToDecimal: TMapPoint;
    function FromDecimal(const P: TMapPoint): IMapCoordinate;

    function ToString(const Options: TCoordinateFormatOptions): String;
    function FromString(const S: String): Boolean;

    function GetCoordinateType: TMapCoordinateType;
  end;

  { TDecimalCoord }

  TDecimalCoord = class(TInterfacedObject, IMapCoordinate)
  private
    FPoint: TMapPoint;
  public
    constructor Create; overload;
    constructor Create(const P: TMapPoint); overload;

    function ToDecimal: TMapPoint;
    function FromDecimal(const P: TMapPoint): IMapCoordinate;

    function ToString(const Options: TCoordinateFormatOptions): String; reintroduce;
    function FromString(const S: String): Boolean;

    function GetCoordinateType: TMapCoordinateType;
  end;

  { TDMSCoord }

  TDMSCoord = class(TInterfacedObject, IMapCoordinate)
  private
    FPoint: TDMSPoint;
  public
    constructor Create; overload;
    constructor Create(const P: TDMSPoint); overload;

    function ToDecimal: TMapPoint;
    function FromDecimal(const P: TMapPoint): IMapCoordinate;

    function ToString(const Options: TCoordinateFormatOptions): String; reintroduce;
    function FromString(const S: String): Boolean;

    function GetCoordinateType: TMapCoordinateType;
  end;

  { TUTMCoord }

  TUTMCoord = class(TInterfacedObject, IMapCoordinate)
  private
    FPoint: TUTMPoint;
  public
    constructor Create; overload;
    constructor Create(const P: TUTMPoint); overload;

    function ToDecimal: TMapPoint;
    function FromDecimal(const P: TMapPoint): IMapCoordinate;

    function ToString(const Options: TCoordinateFormatOptions): String; reintroduce;
    function FromString(const S: String): Boolean;

    function GetCoordinateType: TMapCoordinateType;
  end;

  { TCoordinateRegistry }

  TCoordinateRegistry = class
  private
    class var FFormats: array[TMapCoordinateType] of TClass;
  public
    class procedure RegisterFormat(AType: TMapCoordinateType; AClass: TClass);
    class function CreateInstance(AType: TMapCoordinateType): IMapCoordinate;
  end;

  { TCoordinateConverter }

  TCoordinateConverter = class
  public
    class function Convert(const Source: IMapCoordinate; TargetType: TMapCoordinateType): IMapCoordinate;
  end;

type
  TCountry = record
    Id: Integer;
    Name: String;
    NamePtbr: String;
    Iso2: String;
    Iso3: String;
    Capital: String;
    Region: String;
    SubRegion: String;
    Latitude: String;
    Longitude: String;
  end;

  TProvince = record
    Id: Integer;
    Name: String;
    Iso2: String;
    Iso3166_2: String;
    Latitude: String;
    Longitude: String;
    DivisionType: String;
  end;

  TCity = record
    Id: Integer;
    Name: String;
    Latitude: String;
    Longitude: String;
    Timezone: String;
  end;

  PCountry = ^TCountry;
  PProvince = ^TProvince;
  PCity = ^TCity;

type
  ECoordinateParseError = class(Exception);
  ECoordinateConversionError = class(Exception);

var
  GazetteerJSONData: TJSONData = nil;
  GazetteerJSONArray: TJSONArray = nil;

  { Geographic coordinates conversion routines }

  function DefaultCoordinateOptions: TCoordinateFormatOptions;
  function RemoveSymbolsDMS(aCoord: String): String;

  { >> returns Map Points }
  function DecimalToDms(aDec: TMapPoint): TDMSPoint; deprecated;
  function UtmToDms(aUtm: TUTMPoint): TDMSPoint; deprecated;
  function DmsToDecimal(aDms: TDMSPoint): TMapPoint; deprecated;
  function UtmToDecimal(aUtm: TUTMPoint): TMapPoint; deprecated;
  function DecimalToUtm(aDec: TMapPoint): TUTMPoint; deprecated;
  function DmsToUtm(aDms: TDMSPoint): TUTMPoint; deprecated;
  function DecimalToMercator(aDec: TMapPoint): TMercatorPoint; deprecated;
  function MercatorToDecimal(aMerc: TMercatorPoint): TMapPoint; deprecated;

  { >> returns only Longitude or Latitude }
  function AxisDecToDMS(aCoord: String; aAxis: TMapAxis; WithSymbols: Boolean = False): String; overload; deprecated;
  function AxisDecToDMS(aCoord: TMapPoint; aAxis: TMapAxis; WithSymbols: Boolean = False): String; overload; deprecated;
  function AxisDMSToDec(aCoord: String; aAxis: TMapAxis): Extended; overload; deprecated;
  function AxisDMSToDec(aCoord: TDMS; aAxis: TMapAxis): Extended; overload; deprecated;

  { Maps and KML }
  procedure AddKMLPoint(Doc: TXMLDocument; RootNode: TDOMNode; aMapPoint: TMapPoint);
  procedure SavePointsToKML(MapPoints: TMapPointList; aFileName: String; Compressed: Boolean = False);
  procedure SavePointsToGPX(MapPoints: TMapPointList; aFileName: String);
  procedure SavePointsToCSV(MapPoints: TMapPointList; aFileName: String);
  procedure SavePointsToGeoJSON(MapPoints: TMapPointList; aFileName: String);
  procedure LoadKMLPoints(const aFileName: String);
  procedure LoadGPXPoints(const aFileName: String);
  procedure LoadCSVPoints(const aFileName: String);
  procedure LoadGeoJSONPoints(const aFileName: String);
  function ReadGeoJSONToString(const FileName: String): String;
  procedure DBToMapPoints(const aTableType: TTableType; aDataSet: TDataSet; ClearList: Boolean; var aMapPointList: TMapPointList);
  procedure ViewMapPoint(aMapPoint: TMapPoint; aZoom: Integer; aMap: TMapView);

  { Dialogs }
  function GeoAssistDlg(aDMS: String; aAxis: TMapAxis; aControl: TControl;
    var aDecimal: Extended): Boolean; overload;
  function GeoAssistDlg(aDMS: TDMS; aAxis: TMapAxis; aControl: TControl; var aDecimal: Extended)
    : Boolean; overload;
  function GeoAssistDlg(aControl: TControl; aDataSet: TDataSet; LongitudeField, LatitudeField: String)
    : Boolean; overload;
  function GeoAssistDlg(aControl: TControl; LongitudeEdit, LatitudeEdit: TCustomEditButton)
    : Boolean; overload;
  function GeoAssistDlg(aControl: TControl; LongitudeEdit, LatitudeEdit: TModernEditButton)
    : Boolean; overload;

  { Gazetteer Autofill }
  function LoadCountriesFromJSON: TList;
  function LoadCountryFromJSON(const CountryIso: String): TCountry;
  function LoadCitiesFromJSON(CountryIso2, StateIso2: String): TList;
  procedure FreeGazetteerCache;


implementation

uses
  utils_global, utils_conversions,
  udm_main, udlg_geoassist;

function GetGazetteerJSONArray: TJSONArray;
var
  FileName, JSONStr: String;
  StringStream: TStringStream;
begin
  if GazetteerJSONArray = nil then
  begin
    FileName := ConcatPaths([AppDataDir, GAZETTEER_AUTOFILL_SOURCE_FILE]);
    StringStream := TStringStream.Create('');
    try
      StringStream.LoadFromFile(FileName);
      JSONStr := StringStream.DataString;
      GazetteerJSONData := GetJSON(JSONStr);
      GazetteerJSONArray := TJSONArray(GazetteerJSONData);
    finally
      StringStream.Free;
    end;
  end;
  Result := GazetteerJSONArray;
end;

procedure FreeGazetteerCache;
begin
  if GazetteerJSONArray <> nil then
    GazetteerJSONArray := nil;
  if GazetteerJSONData <> nil then
  begin
    GazetteerJSONData.Free;
    GazetteerJSONData := nil;
  end;
end;

function RemoveSymbolsDMS(aCoord: String): String;
begin
  Result := ReplaceRegExpr('[°º''"]\h*', aCoord, ' ');
  //Result := UTF8StringReplace(aCoord, #176, '', [rfReplaceAll]);    // Remove degrees symbol
  //Result := UTF8StringReplace(Result, #186, '', [rfReplaceAll]);    // Remove male ordinal symbol
  //Result := UTF8StringReplace(Result, #39, '', [rfReplaceAll]);     // Remove minutes symbol
  //Result := UTF8StringReplace(Result, '"', '', [rfReplaceAll]);     // Remove seconds symbol
end;

{ Conversion routines >> returns Map Points }

function DecimalToDms(aDec: TMapPoint): TDMSPoint;
var
  f, m: Extended;
  IsNegative: Boolean;
begin
  // Longitude
  f := aDec.X;
  IsNegative := Sign(f) = NegativeValue;
  if IsNegative then
    f := Abs(f);
  with Result.X do
  begin
    Hemisphere := BoolToText(IsNegative, 'W', 'E')[1];
    Degrees := Trunc(f);
    m := Frac(f) * 60;
    Minutes := Trunc(m);
    Seconds := Frac(m) * 60;
    Text := Format('%d %2.2d %s %s', [Degrees, Minutes, FormatFloat('00.00', Seconds), Hemisphere]);
  end;

  // Latitude
  f := aDec.Y;
  IsNegative := Sign(f) = NegativeValue;
  if IsNegative then
    f := Abs(f);
  with Result.Y do
  begin
    Hemisphere := BoolToText(IsNegative, 'S', 'N')[1];
    Degrees := Trunc(f);
    m := Frac(f) * 60;
    Minutes := Trunc(m);
    Seconds := Frac(m) * 60;
    Text := Format('%d %2.2d %s %s', [Degrees, Minutes, FormatFloat('00.00', Seconds), Hemisphere]);
  end;
end;

function UtmToDms(aUtm: TUTMPoint): TDMSPoint;
begin
  Result := DecimalToDms(UtmToDecimal(aUtm));
end;

function DmsToDecimal(aDms: TDMSPoint): TMapPoint;
begin
  // Longitude
  with aDms.X do
  begin
    Result.X := ((Seconds + (Minutes * 60)) / 3600) + Degrees;
    if Hemisphere = 'W' then
      Result.X := -Abs(Result.X);
  end;

  // Latitude
  with aDms.Y do
  begin
    Result.Y := ((Seconds + (Minutes * 60)) / 3600) + Degrees;
    if Hemisphere = 'S' then
      Result.Y := -Abs(Result.Y);
  end;
end;

function UtmToDecimal(aUtm: TUTMPoint): TMapPoint;
var
  X, Y, DeltaLambda, A, Xi, Eta, Ni, Zeta, A1, A2, J2, J4, J6, Alfa, Beta, Gamma, Bfi: Extended;
  MeridCentral: Integer;
  E2S, cPolar, Fi, FiRad, b, SenhXi, Tau: Extended;
  IsNegative: Boolean;
begin
  // Eccent:= (Sqrt(sqr(DATUM_A)-sqr(DATUM_B))/DATUM_A);
  // Eccent2:= (Sqrt(sqr(DATUM_A)-sqr(DATUM_B))/DATUM_B);
  E2S := Sqr(Sqrt(Sqr(DATUM_A) - Sqr(DATUM_B)) / DATUM_B); // 2a Eccentricity
  cPolar := +(Sqr(DATUM_A)) / DATUM_B;                    // Polar radius of curvature

  IsNegative := (aUtm.Hemisphere = 'S') or
    ((aUtm.Hemisphere <> 'N') and (Ord(aUtm.Band) < Ord('N')));
  X := aUtm.X;
  Y := aUtm.Y;
  MeridCentral := 6 * aUtm.Zone - 183;
  if IsNegative then
    Y := Y - N_0;

  Fi := Y / (6366197.724 * K_0);
  Ni := (cPolar / Power(1 + E2S * Sqr(cos(Fi)), 0.5)) * K_0;
  A := (X - E_0) / Ni;
  A1 := sin(2 * Fi);
  A2 := A1 * Sqr(cos(Fi));
  J2 := Fi + (A1 / 2);
  J4 := ((3 * J2) + A2) / 4;
  J6 := (5 * J4 + A2 * Sqr(cos(Fi))) / 3;
  Alfa := (3 / 4) * E2S;
  Beta := (5 / 3) * Sqr(Alfa);
  Gamma := (35 / 27) * Power(Alfa, 3);
  Bfi := K_0 * cPolar * (Fi - (Alfa * J2) + (Beta * J4) - (Gamma * J6));
  b := (Y - Bfi) / Ni;
  Zeta := ((E2S * Sqr(A)) / 2) * Sqr(cos(Fi));
  Xi := A * (1 - (Zeta / 3));
  Eta := (b * (1 - Zeta)) + Fi;
  SenhXi := (Exp(Xi) - Exp(-Xi)) / 2;
  DeltaLambda := ArcTan(SenhXi / cos(Eta));
  Tau := ArcTan(cos(DeltaLambda) * Tan(Eta));
  FiRad := Fi + (1 + E2S * Sqr(cos(Fi)) - (3 / 2) * E2S * sin(Fi) * cos(Fi) * (Tau - Fi)) *
    (Tau - Fi);

  Result.Y := +(FiRad / pi) * 180;
  Result.X := +((DeltaLambda / pi) * 180) + MeridCentral;
end;

function DecimalToUtm(aDec: TMapPoint): TUTMPoint;
var
  RadX, RadY, DeltaLambda, Xi, Eta, Ni, Zeta, A2, J2, J4, J6, Alfa, Beta, Gamma, Bfi: Extended;
  MeridHuso: Integer;
  E2S, cPolar: Extended;
  IsNegative: Boolean;
begin
  // Eccent:= (Sqrt(sqr(DATUM_A)-sqr(DATUM_B))/DATUM_A);
  // Eccent2:= (Sqrt(sqr(DATUM_A)-sqr(DATUM_B))/DATUM_B);
  E2S := Sqr(Sqrt(Sqr(DATUM_A) - Sqr(DATUM_B)) / DATUM_B); // 2a Eccentricity
  cPolar := +(Sqr(DATUM_A)) / DATUM_B;                    // Polar radius of curvature

  IsNegative := Sign(aDec.Y) = NegativeValue;
  Result.Band := UTM_BANDS[Trunc(aDec.Y / 8)];
  Result.Hemisphere := BoolToText(IsNegative, 'S', 'N')[1];
  Result.Zone := Trunc((aDec.X / 6) + 31);

  RadX := (aDec.X * pi) / 180;   // Longitude in radians
  RadY := (aDec.Y * pi) / 180;   // Latitude in radians

  MeridHuso := 6 * Result.Zone - 183;
  DeltaLambda := +(RadX) - ((MeridHuso * pi) / 180);
  Xi := (0.5) * ln((1 + (cos(RadY) * sin(DeltaLambda))) / (1 - (cos(RadY) * sin(DeltaLambda))));
  Eta := ArcTan(Tan(RadY) / cos(DeltaLambda)) - RadY;
  Ni := (cPolar / Power(1 + E2S * Sqr(cos(RadY)), 0.5)) * K_0;
  Zeta := (E2S / 2) * Sqr(Xi) * Sqr(cos(RadY));
  A2 := +(sin(2 * RadY)) * Sqr(cos(RadY));
  J2 := RadY + (sin(2 * RadY) / 2);
  J4 := ((3 * J2) + A2) / 4;
  J6 := (5 * J4 + A2 * Sqr(cos(RadY))) / 3;
  Alfa := (3 / 4) * E2S;
  Beta := (5 / 3) * Sqr(Alfa);
  Gamma := (35 / 27) * Power(Alfa, 3);
  Bfi := K_0 * cPolar * (RadY - (Alfa * J2) + (Beta * J4) - (Gamma * J6));

  Result.X := Xi * Ni * (1 + Zeta / 3) + E_0;
  Result.Y := Eta * Ni * (1 + Zeta) + Bfi;
  if IsNegative then
    Result.Y := Result.Y + N_0;
end;

function DmsToUtm(aDms: TDMSPoint): TUTMPoint;
begin
  Result := DecimalToUtm(DmsToDecimal(aDms));
end;

{ Conversion routines >> returns only Longitude or Latitude }

function AxisDecToDMS(aCoord: String; aAxis: TMapAxis; WithSymbols: Boolean): String;
var
  d: Integer;
  f, m, s: Extended;
  h: String;
  IsNegative: Boolean;
begin
  Result := '';
  h := '';

  if (Length(aCoord) = 0) then
    Exit;

  if not TryStrToFloat(aCoord, f) then
  begin
    LogError(Format('%s is not a valid coordinate', [aCoord]));
    Exit;
  end;

  IsNegative := Sign(f) = NegativeValue;
  case aAxis of
    maBoth: { nothing } ;
    maLongitude: h := BoolToText(IsNegative, 'W', 'E');
    maLatitude: h := BoolToText(IsNegative, 'S', 'N');
  end;
  if IsNegative then
    f := Abs(f);

  d := Trunc(f);
  m := Frac(f) * 60;   { Frac() returns the fractional part of a float number }
  s := Frac(m) * 60;

  if WithSymbols then
    Result := Format('%d'#176' %2.2d'' %s" %s',[d, Trunc(m), FormatFloat('00.00', s), h])
  else
    Result := Format('%d %2.2d %s %s',[d, Trunc(m), FormatFloat('00.00', s), h]);

  {$IFDEF DEBUG}
  LogDebug('Converted decimal to DMS axis: ' + aCoord + ' -> ' + Result);
  {$ENDIF}
end;

function AxisDecToDMS(aCoord: TMapPoint; aAxis: TMapAxis; WithSymbols: Boolean): String;
var
  f, m: Extended;
  IsNegative: Boolean;
  aDMS: TDMSPoint;
begin
  Result := '';

  // Longitude
  if (aAxis = maLongitude) or (aAxis = maBoth) then
  begin
    f := aCoord.X;
    IsNegative := Sign(f) = NegativeValue;
    if IsNegative then
      f := Abs(f);

    with aDMS.X do
    begin
      Hemisphere := BoolToText(IsNegative, 'W', 'E')[1];
      Degrees := Trunc(f);
      m := Frac(f) * 60;
      Minutes := Trunc(m);
      Seconds := Frac(m) * 60;
      Text := Format('%d %2.2d %s %s', [Degrees, Minutes, FormatFloat('00.00', Seconds), Hemisphere]);
    end;
  end;

  // Latitude
  if (aAxis = maLatitude) or (aAxis = maBoth) then
  begin
    f := aCoord.Y;
    IsNegative := Sign(f) = NegativeValue;
    if IsNegative then
      f := Abs(f);

    with aDMS.Y do
    begin
      Hemisphere := BoolToText(IsNegative, 'S', 'N')[1];
      Degrees := Trunc(f);
      m := Frac(f) * 60;
      Minutes := Trunc(m);
      Seconds := Frac(m) * 60;
      Text := Format('%d %2.2d %s %s', [Degrees, Minutes, FormatFloat('00.00', Seconds), Hemisphere]);
    end;
  end;

  case aAxis of
    maBoth:
      Result := aDMS.ToString(WithSymbols);
    maLongitude:
      Result := aDMS.X.ToString(WithSymbols);
    maLatitude:
      Result := aDMS.Y.ToString(WithSymbols);
  end;
  {$IFDEF DEBUG}
  LogDebug('Converted Decimal to DMS axis: ' + aCoord.ToString(8) + ' -> ' + Result);
  {$ENDIF}
end;

function AxisDMSToDec(aCoord: String; aAxis: TMapAxis): Extended; overload;
var
  Sx, DecX: Extended;
  H: String;
  Dx, Mx, Hx: Integer;
  DMSx: TStringDynArray;
  IsNegative: Boolean;
begin
  Result:= 500.0;

  DMSx := SplitString(RemoveSymbolsDMS(aCoord), ' ');
  if not TryStrToInt(DMSx[0], Dx) then
  begin
    LogError(Format('%s is not a valid coordinate', [aCoord]));
    Exit;
  end;
  if not TryStrToInt(DMSx[1], Mx) then
  begin
    LogError(Format('%s is not a valid coordinate', [aCoord]));
    Exit;
  end;

  if Length(DMSx) = 3 then
  begin
    if not TryStrToFloat(DMSx[2], Sx) then
    begin
      Sx := 0.0;
      H := DMSx[2];
    end
    else
    begin
      LogError(Format('The coordinate %s does not have a hemisphere', [aCoord]));
      Exit;
    end;
  end
  else
  begin
    if not TryStrToFloat(DMSx[2], Sx) then
    begin
      LogError(Format('%s is not a valid coordinate', [aCoord]));
      Exit;
    end;
    H := DMSx[3];
  end;

  if not CharInSet(H[1], ['N', 'S', 'E', 'W']) then
  begin
    LogError(Format('The coordinate %s does not have a valid hemisphere', [aCoord]));
    Exit;
  end;

  case aAxis of
    maBoth: { nothing } ;
    maLongitude: IsNegative := TextToBool(H, 'W', 'E');
    maLatitude: IsNegative := TextToBool(H, 'S', 'N');
  end;

  DecX := Dx + ((Sx + (Mx * 60)) / 3600);
  if IsNegative then
    DecX := -Abs(DecX);

  Result := DecX;
  {$IFDEF DEBUG}
  LogDebug('Converted DMS to Decimal axis: ' + aCoord + ' -> ' + FloatToStr(Result));
  {$ENDIF}
end;

function AxisDMSToDec(aCoord: TDMS; aAxis: TMapAxis): Extended; overload;
var
  DecX: Extended;
  IsNegative: Boolean;
begin
  case aAxis of
    maBoth: { nothing } ;
    maLongitude: IsNegative := TextToBool(aCoord.Hemisphere, 'W', 'E');
    maLatitude: IsNegative := TextToBool(aCoord.Hemisphere, 'S', 'N');
  end;

  DecX := aCoord.Degrees + ((aCoord.Seconds + (aCoord.Minutes * 60)) / 3600);
  if IsNegative then
    DecX := -Abs(DecX);

  Result := DecX;
  {$IFDEF DEBUG}
  LogDebug('Converted DMS to Decimal axis: ' + aCoord.Text + ' -> ' + FloatToStr(Result));
  {$ENDIF}
end;

procedure AddKMLPoint(Doc: TXMLDocument; RootNode: TDOMNode; aMapPoint: TMapPoint);
var
  PlacemarkNode, nameNode, descriptionNode, PointNode, CoordNode: TDOMNode;
begin
  // Create node <Placemark>
  PlacemarkNode := Doc.CreateElement('Placemark');
  RootNode.AppendChild(PlacemarkNode);
  // Create node <name> within <Placemark>
  nameNode := Doc.CreateElement('name');
  nameNode.TextContent := aMapPoint.Name;
  PlacemarkNode.AppendChild(nameNode);
  // Create node <description> within <Placemark>
  if aMapPoint.Notes <> EmptyStr then
  begin
    descriptionNode := Doc.CreateElement('description');
    descriptionNode.TextContent := aMapPoint.Notes;
    PlacemarkNode.AppendChild(descriptionNode);
  end;

  // Create node <Point> within <Placemark>
  PointNode := Doc.CreateElement('Point');
  PlacemarkNode.AppendChild(PointNode);

  // Create node <coordinates> within <Point>
  CoordNode := Doc.CreateElement('coordinates');
  CoordNode.TextContent := aMapPoint.ToString(8, spComma);
  PointNode.AppendChild(CoordNode);
end;

procedure SavePointsToKML(MapPoints: TMapPointList; aFileName: String; Compressed: Boolean);
var
  Doc: TXMLDocument;
  RootNode, DocNode, nameNode: TDOMNode;
  Zip: TZipper;
  i: Integer;
begin
  // Create a new XML document
  Doc := TXMLDocument.Create;
  try
    // Create the root node <kml>
    RootNode := Doc.CreateElement('kml');
    TDOMElement(RootNode).SetAttribute('xmlns', 'http://www.opengis.net/kml/2.2');
    Doc.AppendChild(RootNode);
    RootNode := Doc.DocumentElement;
    // Create node <Document> within the root node
    DocNode := Doc.CreateElement('Document');
    RootNode.AppendChild(DocNode);
    // Create node <name> within <Document>
    nameNode := Doc.CreateElement('name');
    nameNode.TextContent := 'Xolmis';
    DocNode.AppendChild(nameNode);

    // Add multiple points
    for i := 0 to (MapPoints.Count - 1) do
    begin
      AddKMLPoint(Doc, DocNode, MapPoints[i].Data);
    end;

    // Save the XML document to file
    WriteXMLFile(Doc, aFileName);
    LogDebug('Exported KML file: ' + aFileName);
  finally
    Doc.Free;
  end;

  if Compressed then
  begin
    // Compress the KML file to a KMZ
    Zip := TZipper.Create;
    try
      Zip.FileName := ChangeFileExt(aFileName, '.kmz');
      Zip.Entries.AddFileEntry(aFileName);
      Zip.ZipAllFiles;
    finally
      Zip.Free;
      DeleteFile(aFileName); // Remove the KML file
    end;
    LogDebug('Compressed KML file: ' + ChangeFileExt(aFileName, '.kmz'));
  end;
end;

procedure SavePointsToGPX(MapPoints: TMapPointList; aFileName: String);
var
  Doc: TXMLDocument;
  RootNode, NameNode, DescNode, WptNode: TDOMNode;
  i: Integer;
begin
  Doc := TXMLDocument.Create;
  try
    RootNode := Doc.CreateElement('gpx');
    TDOMElement(RootNode).SetAttribute('version', '1.1');
    TDOMElement(RootNode).SetAttribute('creator', 'Xolmis');
    Doc.AppendChild(RootNode);

    for i := 0 to (MapPoints.Count - 1) do
    begin
      WptNode := Doc.CreateElement('wpt');
      TDOMElement(WptNode).SetAttribute('lat', StringReplace(FloatToStr(MapPoints[i].Data.Y), FormatSettings.DecimalSeparator, '.', []));
      TDOMElement(WptNode).SetAttribute('lon', StringReplace(FloatToStr(MapPoints[i].Data.X), FormatSettings.DecimalSeparator, '.', []));

      NameNode := Doc.CreateElement('name');
      NameNode.TextContent := MapPoints[i].Data.Name;
      WptNode.AppendChild(NameNode);
      if MapPoints[i].Data.Notes <> EmptyStr then
      begin
        DescNode := Doc.CreateElement('desc');
        DescNode.TextContent := MapPoints[i].Data.Notes;
        WptNode.AppendChild(DescNode);
      end;

      RootNode.AppendChild(WptNode);
    end;

    WriteXMLFile(Doc, aFileName);
    LogDebug('Exported GPX file: ' + aFileName);
  finally
    Doc.Free;
  end;
end;

procedure SavePointsToCSV(MapPoints: TMapPointList; aFileName: String);
var
  CSV: TCSVDocument;
  i: Integer;
begin
  CSV := TCSVDocument.Create;
  try
    CSV.Delimiter := SEPARATORS[spSemicolon];
    CSV.AddRow('Name'); // Header
    CSV.AddCell(0, 'Longitude');
    CSV.AddCell(0, 'Latitude');
    CSV.AddCell(0, 'Notes');
    for i := 0 to (MapPoints.Count - 1) do
    begin
      CSV.AddRow(MapPoints[i].Data.Name);
      CSV.AddCell(i + 1, FloatToStr(MapPoints[i].Data.X));
      CSV.AddCell(i + 1, FloatToStr(MapPoints[i].Data.Y));
      CSV.AddCell(i + 1, MapPoints[i].Data.Notes);
    end;
    CSV.SaveToFile(aFileName);
    LogDebug('Exported CSV file: ' + aFileName);
  finally
    CSV.Free;
  end;
end;

procedure SavePointsToGeoJSON(MapPoints: TMapPointList; aFileName: String);
var
  JSONObject, Geometry, Properties, Feature: TJSONObject;
  Features: TJSONArray;
  JSONString: TStringStream;
  JSONPretty: String;
  i: Integer;

  function PrettyPrintJSON(const JSONStr: string): string;
  var
    Parser: TJSONParser;
    JSONData: TJSONData;
  begin
    Parser := TJSONParser.Create(JSONStr, [joUTF8]);
    try
      JSONData := Parser.Parse;
      try
        Result := JSONData.FormatJSON([], 2); // Indentation with 2 spaces
      finally
        JSONData.Free;
      end;
    finally
      Parser.Free;
    end;
  end;

begin
  JSONObject := TJSONObject.Create;
  try
    JSONObject.Add('type', 'FeatureCollection');
    Features := TJSONArray.Create;
    JSONObject.Add('features', Features);

    for i := 0 to (MapPoints.Count - 1) do
    begin
      Feature := TJSONObject.Create;
      Feature.Add('type', 'Feature');

      Geometry := TJSONObject.Create;
      Geometry.Add('type', 'Point');
      Geometry.Add('coordinates', TJSONArray.Create([MapPoints[i].Data.X, MapPoints[i].Data.Y]));
      Feature.Add('geometry', Geometry);

      Properties := TJSONObject.Create;
      Properties.Add('name', MapPoints[i].Data.Name);
      Feature.Add('properties', Properties);

      Features.Add(Feature);
    end;

    // Format JSON
    JSONPretty := PrettyPrintJSON(JSONObject.AsJSON);

    // Save GeoJSON to file using TStringStream
    JSONString := TStringStream.Create(JSONPretty);
    try
      JSONString.SaveToFile(aFileName);
      LogDebug('Exported GeoJSON file: ' + aFileName);
    finally
      JSONString.Free;
    end;
  finally
    JSONObject.Free;
  end;
end;

procedure LoadKMLPoints(const aFileName: String);
var
  Doc: TXMLDocument;
  PlacemarkNode, nameNode, descriptionNode, PointNode, CoordNode: TDOMNode;
  PlacemarkList: TDOMNodeList;
  Unzip: TUnZipper;
  aKMLFile: String;
  i: Integer;
  Zipped: Boolean;
  CoordList: TStringList;
begin
  LogEvent(leaStart, 'Load points from KML');
  Zipped := False;
  if ExtractFileExt(aFileName) = '.kmz' then
  begin
    Zipped := True;
    // Decompress KMZ file
    Unzip := TUnZipper.Create;
    try
      Unzip.FileName := aFileName;
      Unzip.OutputPath := TempDir;
      Unzip.Examine;
      aKMLFile := ConcatPaths([TempDir, Unzip.Entries[0].ArchiveFileName]); // Assuming that the first file is the KML
      Unzip.UnZipAllFiles;
      LogDebug('Decompressed KMZ file: ' + aFileName);
    finally
      Unzip.Free;
    end;
  end
  else
    aKMLFile := aFileName;

  // Load a KML file
  ReadXMLFile(Doc, aKMLFile);
  DMM.tabGeoBank.DisableControls;
  try
    // Find all <Placemark> nodes
    PlacemarkList := Doc.GetElementsByTagName('Placemark');
    for i := 0 to PlacemarkList.Count - 1 do
    begin
      PlacemarkNode := PlacemarkList[i];
      // Find the node <name> within <Placemark>
      nameNode := PlacemarkNode.FindNode('name');
      // Find the node <description> within <Placemark>
      descriptionNode := PlacemarkNode.FindNode('description');
      // Find the node <Point> within <Placemark>
      PointNode := PlacemarkNode.FindNode('Point');
      if Assigned(PointNode) then
      begin
        //PointNode := PointList[0];
        // Find the node <coordinates> within <Point>
        CoordNode := PointNode.FindNode('coordinates');
        if Assigned(CoordNode) then
        begin
          // Add record to the GeoBank table
          DMM.tabGeoBank.Append;
          if Assigned(nameNode) then
            DMM.tabGeoBank.FieldByName('coordinate_name').AsString := nameNode.TextContent;
          if Assigned(descriptionNode) then
            DMM.tabGeoBank.FieldByName('notes').AsString := descriptionNode.TextContent;
          CoordList := TStringList.Create;
          try
            CoordList.CommaText := CoordNode.TextContent;
            DMM.tabGeoBank.FieldByName('longitude').AsFloat := StrToFloat(StringReplace(CoordList[0], '.', FormatSettings.DecimalSeparator, []));
            DMM.tabGeoBank.FieldByName('latitude').AsFloat := StrToFloat(StringReplace(CoordList[1], '.', FormatSettings.DecimalSeparator, []));
            if CoordList.Count = 3 then
              DMM.tabGeoBank.FieldByName('altitude').AsFloat := StrToFloat(StringReplace(CoordList[2], '.', FormatSettings.DecimalSeparator, []));
          finally
            CoordList.Free;
          end;
          DMM.tabGeoBank.Post;
        end;
      end;
    end;
    LogDebug(Format('Loaded %d KML points to GeoAssist', [PlacemarkList.Count]));
  finally
    DMM.tabGeoBank.EnableControls;
    Doc.Free;
    LogEvent(leaFinish, 'Load points from KML');
  end;

  // Delete the extracted KML file
  if Zipped then
    DeleteFile(aKMLFile);
end;

procedure LoadGPXPoints(const aFileName: String);
var
  Doc: TXMLDocument;
  RootNode, Node: TDOMNode;
  i: Integer;
begin
  LogEvent(leaStart, 'Load points from GPX');
  ReadXMLFile(Doc, aFileName);
  DMM.tabGeoBank.DisableControls;
  try
    RootNode := Doc.DocumentElement;
    Node := RootNode.FirstChild;
    i := 0;
    while Assigned(Node) do
    begin
      Inc(i);
      if Node.NodeName = 'wpt' then
      begin
        DMM.tabGeoBank.Append;
        DMM.tabGeoBank.FieldByName('latitude').AsFloat := StrToFloat(StringReplace(Node.Attributes.GetNamedItem('lat').NodeValue, '.', FormatSettings.DecimalSeparator, []));
        DMM.tabGeoBank.FieldByName('longitude').AsFloat := StrToFloat(StringReplace(Node.Attributes.GetNamedItem('lon').NodeValue, '.', FormatSettings.DecimalSeparator, []));
        DMM.tabGeoBank.FieldByName('coordinate_name').AsString := Node.FindNode('name').TextContent;
        if Node.FindNode('desc') <> nil then
          DMM.tabGeoBank.FieldByName('notes').AsString := Node.FindNode('desc').TextContent;
        DMM.tabGeoBank.Post;
      end;
      Node := Node.NextSibling;
    end;
    LogDebug(Format('Loaded %d GPX points to GeoAssist', [i]));
  finally
    DMM.tabGeoBank.EnableControls;
    Doc.Free;
    LogEvent(leaFinish, 'Load points from GPX');
  end;
end;

procedure LoadCSVPoints(const aFileName: String);
var
  CSV: TCSVDocument;
  i: Integer;
begin
  LogEvent(leaStart, 'Load points from CSV');
  CSV := TCSVDocument.Create;
  DMM.tabGeoBank.DisableControls;
  try
    CSV.LoadFromFile(aFileName);
    for i := 1 to CSV.RowCount - 1 do
    begin
      DMM.tabGeoBank.Append;
      DMM.tabGeoBank.FieldByName('coordinate_name').AsString := CSV.Cells[0, i];
      DMM.tabGeoBank.FieldByName('longitude').AsFloat := StrToFloat(CSV.Cells[1, i]);
      DMM.tabGeoBank.FieldByName('latitude').AsFloat := StrToFloat(CSV.Cells[2, i]);
      DMM.tabGeoBank.FieldByName('notes').AsString := CSV.Cells[3, i];
      DMM.tabGeoBank.Post;
    end;
    LogDebug(Format('Loaded %d CSV points to GeoAssist', [CSV.RowCount]));
  finally
    DMM.tabGeoBank.EnableControls;
    CSV.Free;
    LogEvent(leaFinish, 'Load points from CSV');
  end;
end;

procedure LoadGeoJSONPoints(const aFileName: String);
var
  JSONData: TJSONData;
  JSONObject: TJSONObject;
  JSONArray: TJSONArray;
  Coordinates: TJSONArray;
  i: Integer;
begin
  LogEvent(leaStart, 'Load points from GeoJSON');
  JSONData := GetJSON(ReadGeoJSONToString(aFileName));
  DMM.tabGeoBank.DisableControls;
  try
    JSONObject := TJSONObject(JSONData);
    JSONArray := JSONObject.Arrays['features'];
    for i := 0 to JSONArray.Count - 1 do
    begin
      if JSONArray.Objects[i].Objects['geometry'].Get('type', '') = 'Point' then
      begin
        DMM.tabGeoBank.Append;
        Coordinates := JSONArray.Objects[i].Objects['geometry'].Arrays['coordinates'];
        DMM.tabGeoBank.FieldByName('longitude').AsFloat := Coordinates.Floats[0];
        DMM.tabGeoBank.FieldByName('latitude').AsFloat := Coordinates.Floats[1];
        DMM.tabGeoBank.FieldByName('coordinate_name').AsString := JSONArray.Objects[i].Objects['properties'].Get('name', '');
        DMM.tabGeoBank.Post;
      end;
    end;
    LogDebug(Format('Loaded %d GeoJSON points to GeoAssist', [JSONArray.Count]));
  finally
    DMM.tabGeoBank.EnableControls;
    JSONData.Free;
    LogEvent(leaFinish, 'Load points from GeoJSON');
  end;
end;

function ReadGeoJSONToString(const FileName: String): String;
var
  FileStream: TFileStream;
  StringStream: TStringStream;
begin
  FileStream := TFileStream.Create(FileName, fmOpenRead);
  StringStream := TStringStream.Create('');
  try
    StringStream.CopyFrom(FileStream, FileStream.Size);
    Result := StringStream.DataString;
  finally
    FileStream.Free;
    StringStream.Free;
  end;
end;

procedure DBToMapPoints(const aTableType: TTableType; aDataSet: TDataSet; ClearList: Boolean; var aMapPointList: TMapPointList);
var
  mapObj: TMapPointObject;
  nameField, longField, latField: String;
  BM: TBookmark;
begin
  LogEvent(leaStart, 'Convert DB coordinates to MapPoints');
  if aTableType = tbSurveys then
  begin
    longField := 'start_longitude';
    latField := 'start_latitude';
  end
  else
  begin
    longField := 'longitude';
    latField := 'latitude';
  end;

  if aTableType = tbGazetteer then
    nameField := 'site_name'
  else
    nameField := 'full_name';

  BM := aDataSet.Bookmark;
  aDataSet.DisableControls;
  try
    if ClearList then
      aMapPointList.Clear;

    aDataSet.First;
    while not aDataSet.EOF do
    begin
      if (aDataSet.FieldByName(longField).AsFloat <> 0) and (aDataSet.FieldByName(latField).AsFloat <> 0) then
      begin
        mapObj := TMapPointObject.Create(aDataSet.FieldByName(longField).AsFloat,
                                         aDataSet.FieldByName(latField).AsFloat,
                                         aDataSet.FieldByName(nameField).AsString);
        aMapPointList.Add(mapObj);
      end;

      aDataSet.Next;
    end;
    LogDebug(Format('Converted %d coordinates to MapPoints', [aMapPointList.Count]));
  finally
    aDataSet.EnableControls;
    aDataSet.Bookmark := BM;
    LogEvent(leaFinish, 'Convert DB coordinates to MapPoints');
  end;
end;

procedure ViewMapPoint(aMapPoint: TMapPoint; aZoom: Integer; aMap: TMapView);
begin

  {$IFDEF DEBUG}
  LogDebug('View map with coordinates ' + aMapPoint.ToString(8));
  {$ENDIF}

end;

function GeoAssistDlg(aDMS: String; aAxis: TMapAxis; aControl: TControl; var aDecimal: Extended): Boolean;
//var
//  PControl: TPoint;
begin
  Result := False;
  if aAxis = maLatitude then
    LogEvent(leaOpen, 'GeoAssist (Latitude)')
  else
    LogEvent(leaOpen, 'GeoAssist (Longitude)');
  dlgGeoAssist := TdlgGeoAssist.Create(nil);
  with dlgGeoAssist do
  try
    Axis := aAxis;
    Linha := aDMS;
    //PControl := aControl.ClientToScreen(Point(aControl.Left, aControl.Top));
    //SetDialogPosition(PControl.X, PControl.Y, aControl.Width, aControl.Height);
    if ShowModal = mrOK then
    begin
      aDecimal := CoordDec;
      Result := True;
    end;
  finally
    FreeAndNil(dlgGeoAssist);
    LogEvent(leaClose, 'GeoAssist');
  end;
end;

function GeoAssistDlg(aDMS: TDMS; aAxis: TMapAxis; aControl: TControl; var aDecimal: Extended): Boolean;
//var
//  PControl: TPoint;
begin
  Result := False;
  if aAxis = maLatitude then
    LogEvent(leaOpen, 'GeoAssist (Latitude)')
  else
    LogEvent(leaOpen, 'GeoAssist (Longitude)');

  dlgGeoAssist := TdlgGeoAssist.Create(nil);
  with dlgGeoAssist do
  try
    Axis := aAxis;
    Linha := '';
    CoordDMS := aDMS;
    //PControl := aControl.ClientToScreen(Point(aControl.Left, aControl.Top));
    //PControl := aControl.ClientOrigin;
    //SetDialogPosition(PControl.X, PControl.Y, aControl.Width, aControl.Height);
    if ShowModal = mrOK then
    begin
      aDecimal := CoordDec;
      Result := True;
    end;
  finally
    FreeAndNil(dlgGeoAssist);
    LogEvent(leaClose, 'GeoAssist');
  end;
end;

function GeoAssistDlg(aControl: TControl; aDataSet: TDataSet; LongitudeField, LatitudeField: String): Boolean;
//var
//  PControl: TPoint;
begin
  Result := False;
  LogEvent(leaOpen, 'GeoAssist');

  dlgGeoAssist := TdlgGeoAssist.Create(nil);
  with dlgGeoAssist do
  try
    PointStr := EmptyStr;
    DecimalPoint.FromString(aDataSet.FieldByName(LongitudeField).AsString + '; ' +
      aDataSet.FieldByName(LatitudeField).AsString);
    //if Assigned(aControl) then
    //begin
      //PControl := aControl.ClientToScreen(Point(aControl.Left, aControl.Top));
    //  PControl := aControl.ClientOrigin;
    //  SetDialogPosition(PControl.X, PControl.Y, aControl.Width, aControl.Height);
    //end
    //else
    //  Position := poScreenCenter;
    //SetDialogPosition(PControl.X, PControl.Y, aControl.Width, aControl.Height);
    if ShowModal = mrOK then
    begin
      aDataSet.FieldByName(LongitudeField).AsFloat := DecimalPoint.X;
      aDataSet.FieldByName(LatitudeField).AsFloat := DecimalPoint.Y;
      Result := True;
    end;
  finally
    FreeAndNil(dlgGeoAssist);
    LogEvent(leaClose, 'GeoAssist');
  end;
end;

function GeoAssistDlg(aControl: TControl; LongitudeEdit, LatitudeEdit: TCustomEditButton): Boolean;
begin
  Result := False;
  LogEvent(leaOpen, 'GeoAssist');

  dlgGeoAssist := TdlgGeoAssist.Create(nil);
  with dlgGeoAssist do
  try
    PointStr := EmptyStr;
    DecimalPoint.FromString(LongitudeEdit.Text + '; ' + LatitudeEdit.Text);
    //if Assigned(aControl) then
    //begin
      //PControl := aControl.ClientToScreen(Point(aControl.Left, aControl.Top));
    //  PControl := aControl.ClientOrigin;
    //  SetDialogPosition(PControl.X, PControl.Y, aControl.Width, aControl.Height);
    //end
    //else
    //  Position := poScreenCenter;
    //SetDialogPosition(PControl.X, PControl.Y, aControl.Width, aControl.Height);
    if ShowModal = mrOK then
    begin
      LongitudeEdit.Text := FormatFloat(MASK_LONGITUDE_ZERO_BLANK, DecimalPoint.X);
      LatitudeEdit.Text := FormatFloat(MASK_LATITUDE_ZERO_BLANK, DecimalPoint.Y);
      Result := True;
    end;
  finally
    FreeAndNil(dlgGeoAssist);
    LogEvent(leaClose, 'GeoAssist');
  end;
end;

function GeoAssistDlg(aControl: TControl; LongitudeEdit, LatitudeEdit: TModernEditButton): Boolean;
begin
  Result := False;
  LogEvent(leaOpen, 'GeoAssist');

  dlgGeoAssist := TdlgGeoAssist.Create(nil);
  with dlgGeoAssist do
  try
    PointStr := EmptyStr;
    DecimalPoint.FromString(LongitudeEdit.Text + '; ' + LatitudeEdit.Text);
    //if Assigned(aControl) then
    //begin
      //PControl := aControl.ClientToScreen(Point(aControl.Left, aControl.Top));
    //  PControl := aControl.ClientOrigin;
    //  SetDialogPosition(PControl.X, PControl.Y, aControl.Width, aControl.Height);
    //end
    //else
    //  Position := poScreenCenter;
    //SetDialogPosition(PControl.X, PControl.Y, aControl.Width, aControl.Height);
    if ShowModal = mrOK then
    begin
      LongitudeEdit.Text := FormatFloat(MASK_LONGITUDE_ZERO_BLANK, DecimalPoint.X);
      LatitudeEdit.Text := FormatFloat(MASK_LATITUDE_ZERO_BLANK, DecimalPoint.Y);
      Result := True;
    end;
  finally
    FreeAndNil(dlgGeoAssist);
    LogEvent(leaClose, 'GeoAssist');
  end;
end;

function DecimalToMercator(aDec: TMapPoint): TMercatorPoint;
var
  lat, lon: Extended;
begin
  lat := DegToRad(aDec.Y);
  lon := DegToRad(aDec.X);

  Result.X := DATUM_A * lon;
  Result.Y := DATUM_A * ln(tan(Pi/4 + lat/2));
end;

function MercatorToDecimal(aMerc: TMercatorPoint): TMapPoint;
begin
  Result.X := aMerc.X / DATUM_A;
  Result.Y := RadToDeg(2 * ArcTan(Exp(aMerc.Y / DATUM_A)) - Pi / 2);
end;

{ Gazetteer Autofill }

function LoadCountriesFromJSON: TList;
var
  JSONArray: TJSONArray;
  CountryObj, TranslationsObj: TJSONObject;
  i: Integer;
  Country: ^TCountry;
  CountryName: String;
begin
  LogEvent(leaStart, 'Load countries from JSON');
  Result := TList.Create;
  JSONArray := GetGazetteerJSONArray;
  for i := 0 to JSONArray.Count - 1 do
  begin
    CountryObj := JSONArray.Objects[i];
    New(Country);
    // get name translations
    if CountryObj.Find('translations') <> nil then
    begin
      TranslationsObj := CountryObj.Objects['translations'];
      CountryName := TranslationsObj.Get('pt-BR', CountryObj.Get('name', ''));
    end
    else
      CountryName := EmptyStr;
    Country^.Id := CountryObj.Get('id', 0);
    Country^.Name := CountryObj.Get('name', '');
    Country^.NamePtbr := CountryName;
    Country^.Iso2 := CountryObj.Get('iso2', '');
    Country^.Iso3 := CountryObj.Get('iso3', '');
    Country^.Capital := CountryObj.Get('capital', '');
    Country^.Region := CountryObj.Get('region', '');
    Country^.SubRegion := CountryObj.Get('subregion', '');
    Result.Add(Country);
  end;
  LogEvent(leaFinish, 'Load countries from JSON');
  LogInfo(Format('Countries loaded from JSON with %d records', [Result.Count]));
end;

function LoadCountryFromJSON(const CountryIso: String): TCountry;
var
  JSONArray: TJSONArray;
  CountryObj, TranslationsObj: TJSONObject;
  i: Integer;
  CountryPtbr: String;
begin
  LogEvent(leaStart, 'Load country from JSON');
  JSONArray := GetGazetteerJSONArray;
  for i := 0 to JSONArray.Count - 1 do
  begin
    CountryObj := JSONArray.Objects[i];
    if SameText(CountryIso, CountryObj.Get('iso3', '')) then
    begin
      // get name translations
      if CountryObj.Find('translations') <> nil then
      begin
        TranslationsObj := CountryObj.Objects['translations'];
        CountryPtbr := TranslationsObj.Get('pt-BR', CountryObj.Get('name', ''));
      end
      else
        CountryPtbr := EmptyStr;
      Result.Id := CountryObj.Get('id', 0);
      Result.Name := CountryObj.Get('name', '');
      Result.NamePtbr := CountryPtbr;
      Result.Iso2 := CountryObj.Get('iso2', '');
      Result.Iso3 := CountryObj.Get('iso3', '');
      Result.Capital := CountryObj.Get('capital', '');
      Result.Region := CountryObj.Get('region', '');
      Result.SubRegion := CountryObj.Get('subregion', '');
      LogInfo('Country found: ' + Result.Name);
      Break;
    end;
  end;
  LogEvent(leaFinish, 'Load country from JSON');
end;

function LoadCitiesFromJSON(CountryIso2, StateIso2: String): TList;
var
  JSONArray: TJSONArray;
  CountryObj, StateObj, CityObj: TJSONObject;
  i, j, k: Integer;
  StatesArray, CitiesArray: TJSONArray;
  City: ^TCity;
begin
  LogEvent(leaStart, 'Load cities from JSON');
  Result := TList.Create;
  JSONArray := GetGazetteerJSONArray;
  // iterate countries
  for i := 0 to JSONArray.Count - 1 do
  begin
    CountryObj := JSONArray.Objects[i];
    if SameText(CountryObj.Get('name', ''), CountryIso2) then
    begin
      StatesArray := CountryObj.Arrays['states'];
      // iterate states
      for j := 0 to StatesArray.Count - 1 do
      begin
        StateObj := StatesArray.Objects[j];
        if SameText(StateObj.Get('name', ''), StateIso2) then
        begin
          CitiesArray := StateObj.Arrays['cities'];
          // iterate cities
          for k := 0 to CitiesArray.Count - 1 do
          begin
            CityObj := CitiesArray.Objects[k];
            New(City);
            City^.Id := CityObj.Get('id', 0);
            City^.Name := CityObj.Get('name', '');
            City^.Latitude := CityObj.Get('latitude', '');
            City^.Longitude := CityObj.Get('longitude', '');
            City^.Timezone := CityObj.Get('timezone', '');
            Result.Add(City);
          end;
          Exit; // state found
        end;
      end;
    end;
  end;
  LogEvent(leaFinish, 'Load cities from JSON');
  LogInfo(Format('Cities loaded from JSON with %d records', [Result.Count]));
end;

function DefaultCoordinateOptions: TCoordinateFormatOptions;
begin
  Result.IncludeSymbols := True;
  Result.IncludeZone := True;
  Result.Axis := maBoth;
  Result.Precision := 8;
  Result.Separator := spSemicolon;
end;

{ TUTMPoint }

function TUTMPoint.FromString(aCoord: String; aSeparator: TSeparator): Boolean;
var
  Z: String;
  Sep: Char;
begin
  Result := False;
  Zone := 0;
  Band := #0;
  Hemisphere := #0;
  Sep := SEPARATORS[aSeparator];
  if Sep = #0 then
    raise ECoordinateParseError.Create('Invalid separator for UTM point');

  if (WordCount(aCoord, [Sep]) < 2) then
    Exit;

  try
    { Zone X Y }
    if (WordCount(aCoord, [Sep]) = 3) then
    begin
      Z := StringReplace(ExtractWord(1, aCoord, [Sep]), ' ', '', [rfReplaceAll]);
      Zone := StrToInt(Trim(Copy(Z, 1, Length(Z) - 1)));
      Band := UpCase(Z[Length(Z)]);
      if Band < 'N' then
        Hemisphere := 'S'
      else
        Hemisphere := 'N';

      X := StrToFloat(Trim(ExtractWord(2, aCoord, [Sep])));
      Y := StrToFloat(Trim(ExtractWord(3, aCoord, [Sep])));
    end
    else
    { X Y }
    begin
      X := StrToFloat(Trim(ExtractWord(1, aCoord, [Sep])));
      Y := StrToFloat(Trim(ExtractWord(2, aCoord, [Sep])));
    end;

    Result := True;
  except
    on E: Exception do
      raise ECoordinateParseError.Create('Error parsing UTM: ' + E.Message);
  end;
end;

function TUTMPoint.ToString(WithZone: Boolean; aSeparator: TSeparator): String;
var
  sX, sY, sep: String;
begin
  sep:= SEPARATORS[aSeparator];

  if aSeparator = spComma then
  begin
    sX := StringReplace(FormatFloat('#####0.000', X), ',', '.', []);
    sY := StringReplace(FormatFloat('#######0.000', Y), ',', '.', []);
  end
  else
  begin
    sX := FormatFloat('#####0.000', X);
    sY := FormatFloat('#######0.000', Y);
  end;

  if WithZone then
    Result := Format('%d %s%s %s%s %s',[Zone, Band, sep, sX, sep, sY])
  else
    Result := Format('%s%s %s', [sX, sep, sY]);
end;

{ TMapPointObject }

constructor TMapPointObject.Create(aX, aY: Extended; aName: String; aNote: String);
begin
  inherited Create;
  FData.X := aX;
  FData.Y := aY;
  FData.Name := aName;
  FData.Notes := aNote;
end;

{ TDecimalCoord }

constructor TDecimalCoord.Create(const P: TMapPoint);
begin
  inherited Create;
  FPoint := P;
end;

constructor TDecimalCoord.Create;
begin
  inherited Create;
  FPoint.X := 0;
  FPoint.Y := 0;
end;

function TDecimalCoord.FromDecimal(const P: TMapPoint): IMapCoordinate;
begin
  FPoint := P;
  Result := Self;
end;

function TDecimalCoord.FromString(const S: String): Boolean;
begin
  Result := FPoint.FromString(S, spSemicolon);
end;

function TDecimalCoord.GetCoordinateType: TMapCoordinateType;
begin
  Result := mcDecimal;
end;

function TDecimalCoord.ToDecimal: TMapPoint;
begin
  Result := FPoint;
end;

function TDecimalCoord.ToString(const Options: TCoordinateFormatOptions): String;
begin
  case Options.Axis of
    maLongitude: Result := Format('%.' + IntToStr(Options.Precision) + 'f', [FPoint.X]);
    maLatitude: Result := Format('%.' + IntToStr(Options.Precision) + 'f', [FPoint.Y]);
  else
    Result := FPoint.ToString(Options.Precision, Options.Separator);
  end;
end;

{ TDMSCoord }

constructor TDMSCoord.Create(const P: TDMSPoint);
begin
  inherited Create;
  FPoint := P;
end;

constructor TDMSCoord.Create;
begin
  inherited Create;
end;

function TDMSCoord.FromDecimal(const P: TMapPoint): IMapCoordinate;
var
  f, m: Extended;
  IsNegative: Boolean;
begin
  // Longitude
  f := P.X;
  IsNegative := Sign(f) = NegativeValue;
  if IsNegative then
    f := Abs(f);
  with FPoint.X do
  begin
    Hemisphere := BoolToText(IsNegative, 'W', 'E')[1];
    Degrees := Trunc(f);
    m := Frac(f) * 60;
    Minutes := Trunc(m);
    Seconds := Frac(m) * 60;
    Text := Format('%d %2.2d %s %s', [Degrees, Minutes, FormatFloat('00.00', Seconds), Hemisphere]);
  end;

  // Latitude
  f := P.Y;
  IsNegative := Sign(f) = NegativeValue;
  if IsNegative then
    f := Abs(f);
  with FPoint.Y do
  begin
    Hemisphere := BoolToText(IsNegative, 'S', 'N')[1];
    Degrees := Trunc(f);
    m := Frac(f) * 60;
    Minutes := Trunc(m);
    Seconds := Frac(m) * 60;
    Text := Format('%d %2.2d %s %s', [Degrees, Minutes, FormatFloat('00.00', Seconds), Hemisphere]);
  end;

  Result := Self;
end;

function TDMSCoord.FromString(const S: String): Boolean;
begin
  Result := FPoint.FromString(S, spSemicolon);
end;

function TDMSCoord.GetCoordinateType: TMapCoordinateType;
begin
  Result := mcDMS;
end;

function TDMSCoord.ToDecimal: TMapPoint;
begin
  // Longitude
  with FPoint.X do
  begin
    Result.X := ((Seconds + (Minutes * 60)) / 3600) + Degrees;
    if Hemisphere = 'W' then
      Result.X := -Abs(Result.X);
  end;

  // Latitude
  with FPoint.Y do
  begin
    Result.Y := ((Seconds + (Minutes * 60)) / 3600) + Degrees;
    if Hemisphere = 'S' then
      Result.Y := -Abs(Result.Y);
  end;
end;

function TDMSCoord.ToString(const Options: TCoordinateFormatOptions): String;
begin
  case Options.Axis of
    maLongitude: Result := FPoint.X.ToString(Options.IncludeSymbols);
    maLatitude: Result := FPoint.Y.ToString(Options.IncludeSymbols);
  else
    Result := FPoint.ToString(Options.IncludeSymbols, Options.Separator);
  end;
end;

{ TUTMCoord }

constructor TUTMCoord.Create(const P: TUTMPoint);
begin
  inherited Create;
  FPoint := P;
end;

constructor TUTMCoord.Create;
begin
  inherited Create;
end;

function TUTMCoord.FromDecimal(const P: TMapPoint): IMapCoordinate;
var
  RadX, RadY, DeltaLambda, Xi, Eta, Ni, Zeta, A2, J2, J4, J6, Alfa, Beta, Gamma, Bfi: Extended;
  MeridHuso: Integer;
  E2S, cPolar: Extended;
  IsNegative: Boolean;
begin
  // Eccent:= (Sqrt(sqr(DATUM_A)-sqr(DATUM_B))/DATUM_A);
  // Eccent2:= (Sqrt(sqr(DATUM_A)-sqr(DATUM_B))/DATUM_B);
  E2S := Sqr(Sqrt(Sqr(DATUM_A) - Sqr(DATUM_B)) / DATUM_B); // 2a Eccentricity
  cPolar := +(Sqr(DATUM_A)) / DATUM_B;                    // Polar radius of curvature

  IsNegative := Sign(P.Y) = NegativeValue;
  FPoint.Band := UTM_BANDS[Trunc(P.Y / 8)];
  FPoint.Hemisphere := BoolToText(IsNegative, 'S', 'N')[1];
  FPoint.Zone := Trunc((P.X / 6) + 31);

  RadX := (P.X * pi) / 180;   // Longitude in radians
  RadY := (P.Y * pi) / 180;   // Latitude in radians

  MeridHuso := 6 * FPoint.Zone - 183;
  DeltaLambda := +(RadX) - ((MeridHuso * pi) / 180);
  Xi := (0.5) * ln((1 + (cos(RadY) * sin(DeltaLambda))) / (1 - (cos(RadY) * sin(DeltaLambda))));
  Eta := ArcTan(Tan(RadY) / cos(DeltaLambda)) - RadY;
  Ni := (cPolar / Power(1 + E2S * Sqr(cos(RadY)), 0.5)) * K_0;
  Zeta := (E2S / 2) * Sqr(Xi) * Sqr(cos(RadY));
  A2 := +(sin(2 * RadY)) * Sqr(cos(RadY));
  J2 := RadY + (sin(2 * RadY) / 2);
  J4 := ((3 * J2) + A2) / 4;
  J6 := (5 * J4 + A2 * Sqr(cos(RadY))) / 3;
  Alfa := (3 / 4) * E2S;
  Beta := (5 / 3) * Sqr(Alfa);
  Gamma := (35 / 27) * Power(Alfa, 3);
  Bfi := K_0 * cPolar * (RadY - (Alfa * J2) + (Beta * J4) - (Gamma * J6));

  FPoint.X := Xi * Ni * (1 + Zeta / 3) + E_0;
  FPoint.Y := Eta * Ni * (1 + Zeta) + Bfi;
  if IsNegative then
    FPoint.Y := FPoint.Y + N_0;

  Result := Self;
end;

function TUTMCoord.FromString(const S: String): Boolean;
begin
  Result := FPoint.FromString(S, spSemicolon);
end;

function TUTMCoord.GetCoordinateType: TMapCoordinateType;
begin
  Result := mcUTM;
end;

function TUTMCoord.ToDecimal: TMapPoint;
var
  X, Y, DeltaLambda, A, Xi, Eta, Ni, Zeta, A1, A2, J2, J4, J6, Alfa, Beta, Gamma, Bfi: Extended;
  MeridCentral: Integer;
  E2S, cPolar, Fi, FiRad, b, SenhXi, Tau: Extended;
  IsNegative: Boolean;
begin
  // Eccent:= (Sqrt(sqr(DATUM_A)-sqr(DATUM_B))/DATUM_A);
  // Eccent2:= (Sqrt(sqr(DATUM_A)-sqr(DATUM_B))/DATUM_B);
  E2S := Sqr(Sqrt(Sqr(DATUM_A) - Sqr(DATUM_B)) / DATUM_B); // 2a Eccentricity
  cPolar := +(Sqr(DATUM_A)) / DATUM_B;                    // Polar radius of curvature

  IsNegative := (FPoint.Hemisphere = 'S') or
    ((FPoint.Hemisphere <> 'N') and (Ord(FPoint.Band) < Ord('N')));
  X := FPoint.X;
  Y := FPoint.Y;
  MeridCentral := 6 * FPoint.Zone - 183;
  if IsNegative then
    Y := Y - N_0;

  Fi := Y / (6366197.724 * K_0);
  Ni := (cPolar / Power(1 + E2S * Sqr(cos(Fi)), 0.5)) * K_0;
  A := (X - E_0) / Ni;
  A1 := sin(2 * Fi);
  A2 := A1 * Sqr(cos(Fi));
  J2 := Fi + (A1 / 2);
  J4 := ((3 * J2) + A2) / 4;
  J6 := (5 * J4 + A2 * Sqr(cos(Fi))) / 3;
  Alfa := (3 / 4) * E2S;
  Beta := (5 / 3) * Sqr(Alfa);
  Gamma := (35 / 27) * Power(Alfa, 3);
  Bfi := K_0 * cPolar * (Fi - (Alfa * J2) + (Beta * J4) - (Gamma * J6));
  b := (Y - Bfi) / Ni;
  Zeta := ((E2S * Sqr(A)) / 2) * Sqr(cos(Fi));
  Xi := A * (1 - (Zeta / 3));
  Eta := (b * (1 - Zeta)) + Fi;
  SenhXi := (Exp(Xi) - Exp(-Xi)) / 2;
  DeltaLambda := ArcTan(SenhXi / cos(Eta));
  Tau := ArcTan(cos(DeltaLambda) * Tan(Eta));
  FiRad := Fi + (1 + E2S * Sqr(cos(Fi)) - (3 / 2) * E2S * sin(Fi) * cos(Fi) * (Tau - Fi)) *
    (Tau - Fi);

  Result.Y := +(FiRad / pi) * 180;
  Result.X := +((DeltaLambda / pi) * 180) + MeridCentral;
end;

function TUTMCoord.ToString(const Options: TCoordinateFormatOptions): String;
begin
  case Options.Axis of
    maLongitude: Result := Format('%.3f', [FPoint.X]);
    maLatitude: Result := Format('%.3f', [FPoint.Y]);
  else
    Result := FPoint.ToString(Options.IncludeZone, Options.Separator);
  end;
end;

{ TCoordinateRegistry }

class function TCoordinateRegistry.CreateInstance(AType: TMapCoordinateType): IMapCoordinate;
begin
  if FFormats[AType] = nil then
    raise ECoordinateConversionError.Create('No coordinate class registered for this type');

  Result := FFormats[AType].Create as IMapCoordinate;
end;

class procedure TCoordinateRegistry.RegisterFormat(AType: TMapCoordinateType; AClass: TClass);
begin
  FFormats[AType] := AClass;
end;

{ TCoordinateConverter }

class function TCoordinateConverter.Convert(const Source: IMapCoordinate; TargetType: TMapCoordinateType
  ): IMapCoordinate;
var
  Dec: TMapPoint;
  Target: IMapCoordinate;
begin
  Dec := Source.ToDecimal;
  Target := TCoordinateRegistry.CreateInstance(TargetType);
  Result := Target.FromDecimal(Dec);
end;

{ TDMSPoint }

function TDMSPoint.FromString(aCoord: String; aSeparator: TSeparator): Boolean;
var
  Sep: Char;
begin
  Result := False;
  Sep := SEPARATORS[aSeparator];
  if Sep = #0 then
    raise ECoordinateParseError.Create('Invalid separator for DMS point');

  aCoord := RemoveSymbolsDMS(aCoord);

  if (WordCount(aCoord, [Sep]) <> 2) then
    Exit;

  Result := X.FromString(ExtractWord(1, aCoord, [Sep])) and Y.FromString(ExtractWord(2, aCoord, [Sep]));
end;

function TDMSPoint.ToString(WithSymbols: Boolean; aSeparator: TSeparator): String;
var
  sX, sY, sep: String;
begin
  sep:= SEPARATORS[aSeparator];

  if aSeparator = spComma then
  begin
    sX := StringReplace(X.ToString(WithSymbols), ',', '.', []);
    sY := StringReplace(Y.ToString(WithSymbols), ',', '.', []);
  end
  else
  begin
    sX := X.ToString(WithSymbols);
    sY := Y.ToString(WithSymbols);
  end;

  Result := Format('%s%s %s', [sX, sep, sY]);
end;

{ TDMS }

function TDMS.FromString(aCoord: String): Boolean;
begin
  Result := False;
  aCoord := RemoveSymbolsDMS(aCoord);

  if (WordCount(aCoord, [' ']) < 3) then
    Exit;

  try
    Degrees := StrToInt(ExtractWord(1, aCoord, [' ']));
    Minutes := StrToInt(ExtractWord(2, aCoord, [' ']));

    { Degrees Minutes Seconds Hemisphere }
    if (WordCount(aCoord, [' ']) = 4) then
    begin
      Seconds := StrToFloat(ExtractWord(3, aCoord, [' ']));
      if not CharInSet(ExtractWord(4, aCoord, [' '])[1], ['N', 'S', 'E', 'W']) then
        raise Exception.Create('Unrecognized hemisphere');

      Hemisphere := ExtractWord(4, aCoord, [' '])[1];
    end
    else
    { Degrees Minutes Hemisphere }
    if (WordCount(aCoord, [' ']) = 3) then
    begin
      if not CharInSet(ExtractWord(3, aCoord, [' '])[1], ['N', 'S', 'E', 'W']) then
        raise Exception.Create('Unrecognized hemisphere');

      Hemisphere := ExtractWord(3, aCoord, [' '])[1];
    end;

    Text := Format('%d %2.2d %s %s', [Degrees, Minutes, FormatFloat('00.00', Seconds), Hemisphere]);

    Result := True;
  except
    on E: Exception do
      raise ECoordinateParseError.Create('Error parsing DMS: ' + E.Message);
  end;
end;

function TDMS.ToString(WithSymbols: Boolean): String;
begin
  if WithSymbols then
    Result := Format('%d° %2.2d'' %s" %s',[Degrees, Minutes, FormatFloat('00.00', Seconds), Hemisphere])
  else
    Result := Format('%d %2.2d %s %s',[Degrees, Minutes, FormatFloat('00.00', Seconds), Hemisphere]);
end;

{ TMapPoint }

function TMapPoint.FromString(aCoord: String; aSeparator: TSeparator): Boolean;
var
  Sep: Char;
begin
  Result := False;
  Sep := SEPARATORS[aSeparator];
  if Sep = #0 then
    raise ECoordinateParseError.Create('Invalid separator for decimal coordinates');

  if (WordCount(aCoord, [Sep]) <> 2) then
    Exit;

  try
    X := StrToFloat(Trim(ExtractWord(1, aCoord, [Sep])));
    Y := StrToFloat(Trim(ExtractWord(2, aCoord, [Sep])));
    Result := True;
  except
    on E: Exception do
      raise ECoordinateParseError.Create('Error parsing decimal coordinates: ' + E.Message);
  end;
end;

function TMapPoint.ToString(aPrecision: Integer; aSeparator: TSeparator): String;
var
  sX, sY, sep, fmask: String;
begin
  sep := SEPARATORS[aSeparator];
  fmask := '###0.' + StringOfChar('0', aPrecision);

  if aSeparator = spComma then
  begin
    sX := StringReplace(FormatFloat(fmask, X), ',', '.', []);
    sY := StringReplace(FormatFloat(fmask, Y), ',', '.', []);
  end
  else
  begin
    sX := FormatFloat(fmask, X);
    sY := FormatFloat(fmask, Y);
  end;

  Result := Format('%s%s %s', [sX, sep, sY]);
end;

initialization
  // Register default formats
  TCoordinateRegistry.RegisterFormat(mcDecimal, TDecimalCoord);
  TCoordinateRegistry.RegisterFormat(mcDMS, TDMSCoord);
  TCoordinateRegistry.RegisterFormat(mcUTM, TUTMCoord);

end.

