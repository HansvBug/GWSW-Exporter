{ Copyright ©2025-2026 Hans van Buggenum
  MIT License
}
unit GWSWValidation;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, GWSWTypes, GWSWValidationConfig;

type
  TGWSWValidationResult = record
    IsValid: Boolean;
    ErrorMsg: string;
  end;

  procedure InitValidationConfig;
  function ValidatePutWidth(const Put: PGWSWPut): TGWSWValidationResult;
  function ValidatePutLength(const Put: PGWSWPut): TGWSWValidationResult;
  function ValidatePutHeight(const Put: PGWSWPut): TGWSWValidationResult;
  function ValidatePutDiameter(const Put: PGWSWPut): TGWSWValidationResult;

  function ValidateLeidingWidth(const Leiding: PGWSWLeiding): TGWSWValidationResult;
  function ValidateLeidingLength(const Leiding: PGWSWLeiding): TGWSWValidationResult;
  function ValidateLeidingHeight(const Leiding: PGWSWLeiding): TGWSWValidationResult;
  function ValidateLeidingDiameter(const Leiding: PGWSWLeiding): TGWSWValidationResult;

  function ValidatePersleidingWidth(const Persleiding: PGWSWPersleiding): TGWSWValidationResult;
  function ValidatePersleidingLength(const Persleiding: PGWSWPersleiding): TGWSWValidationResult;
  function ValidatePersleidingHeight(const Persleiding: PGWSWPersleiding): TGWSWValidationResult;
  function ValidatePersleidingDiameter(const Persleiding: PGWSWPersleiding): TGWSWValidationResult;

  function ValidateKolkWidth(const Kolk: PGWSWKolk): TGWSWValidationResult;
  function ValidateKolkLength(const Kolk: PGWSWKolk): TGWSWValidationResult;
  function ValidateKolkHeight(const Kolk: PGWSWKolk): TGWSWValidationResult;
  function ValidateKolkDiameter(const Kolk: PGWSWKolk): TGWSWValidationResult;

  function ValidatePutZCoord(const Put: PGWSWPut): TGWSWValidationResult;

implementation

var
  Cfg: TGWSWConfig;

procedure InitValidationConfig;
begin
  Cfg:= GetGWSWConfig;  // Retrieve the previously read validation values.
end;

{$Region Put}
function ValidatePutWidth(const Put: PGWSWPut): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Put^.Breedte >= Cfg.MinPutWidth) and
    (Put^.Breedte <= Cfg.MaxPutWidth);

  if not Result.IsValid then
    Result.ErrorMsg:= 'ManholeWidth' + '|' + Cfg.MinPutWidth.ToString + '|' + 'And' + '|' + Cfg.MaxPutWidth.ToString + '|' + 'Millimeters' + '|' +
    'Found' + '|' + Put^.Breedte.ToString+ '|' + '. (' + Put^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;

function ValidatePutLength(const Put: PGWSWPut): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Put^.Lengte >= Cfg.MinPutLength) and
    (Put^.Lengte <= Cfg.MaxPutLength);

  if not Result.IsValid then
    Result.ErrorMsg:= 'ManholeLength' + '|' + Cfg.MinPutLength.ToString + '|' + 'And' + '|' + Cfg.MaxPutLength.ToString + '|' + 'Millimeters' + '|' +
    'Found' + '|' + Put^.Lengte.ToString+ '|' + '. (' + Put^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;

function ValidatePutHeight(const Put: PGWSWPut): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Put^.Hoogte >= Cfg.MinPutHeight) and
    (Put^.Hoogte <= Cfg.MaxPutHeight);

  if not Result.IsValid then
    Result.ErrorMsg:= 'ManholeHeight' + '|' + Cfg.MinPutHeight.ToString + '|' + 'And' + '|' + Cfg.MaxPutHeight.ToString + '|' + 'Millimeters' + '|' +
    'Found' + '|' + Put^.Hoogte.ToString+ '|' + '. (' + Put^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;

function ValidatePutDiameter(const Put: PGWSWPut): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Put^.Diameter >= Cfg.MinPutDiameter) and
    (Put^.Diameter <= Cfg.MaxPutDiameter);

  if not Result.IsValid then
    Result.ErrorMsg:= 'ManholeDiameter' + '|' + Cfg.MinPutDiameter.ToString + '|' + 'And' + '|' + Cfg.MaxPutDiameter.ToString + '|' + 'Millimeters' + '|' +
    'Found' + '|' + Put^.Diameter.ToString+ '|' + '. (' + Put^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;
{$EndRegion Put}

{$Region Leiding}
function ValidateLeidingWidth(const Leiding: PGWSWLeiding): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Leiding^.Breedte >= Cfg.MinLeidingWidth) and
    (Leiding^.Breedte <= Cfg.MaxLeidingWidth);

  if not Result.IsValid then
    Result.ErrorMsg:= 'PipelineWidth' + '|' + Cfg.MinLeidingWidth.ToString + '|' + 'And' + '|' + Cfg.MaxLeidingWidth.ToString + '|' + 'Millimeters' + '|' +
    'Found' + '|' + Leiding^.Breedte.ToString+ '|' + '. (' + Leiding^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;

function ValidateLeidingLength(const Leiding: PGWSWLeiding): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Leiding^.Lengte >= Cfg.MinLeidingLength) and
    (Leiding^.Lengte <= Cfg.MaxLeidingLength);

  if not Result.IsValid then
    Result.ErrorMsg:= 'PipelineLength' + '|' + Cfg.MinLeidingLength.ToString + '|' + 'And' + '|' + Cfg.MaxLeidingLength.ToString + '|' + 'Meters' + '|' +
    'Found' + '|' + Leiding^.Lengte.ToString+ '|' + '. (' + Leiding^.GUID + ')'

  else
    Result.ErrorMsg:= '';
end;

function ValidateLeidingHeight(const Leiding: PGWSWLeiding): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Leiding^.Hoogte >= Cfg.MinLeidingHeight) and
    (Leiding^.Hoogte <= Cfg.MaxLeidingHeight);

  if not Result.IsValid then
    Result.ErrorMsg:= 'PipelineHeight' + '|' + Cfg.MinLeidingHeight.ToString + '|' + 'And' + '|' + Cfg.MaxLeidingHeight.ToString + '|' + 'Millimeters' + '|' +
    'Found' + '|' + Leiding^.Hoogte.ToString+ '|' + '. (' + Leiding^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;

function ValidateLeidingDiameter(const Leiding: PGWSWLeiding): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Leiding^.Diameter >= Cfg.MinLeidingDiameter) and
    (Leiding^.Diameter <= Cfg.MaxLeidingDiameter);

  if not Result.IsValid then
    Result.ErrorMsg:= 'PipelineDiameter' + '|' + Cfg.MinLeidingDiameter.ToString + '|' + 'And' + '|' + Cfg.MaxLeidingDiameter.ToString + '|' + 'Millimeters' + '|' +
    'Found' + '|' + Leiding^.Diameter.ToString+ '|' + '. (' + Leiding^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;
{$EndRegion Leiding}

{$Region Perseiding}
function ValidatePersleidingWidth(const Persleiding: PGWSWPersleiding): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Persleiding^.Breedte >= Cfg.MinPersleidingWidth) and
    (Persleiding^.Breedte <= Cfg.MaxPersleidingWidth);

  if not Result.IsValid then
    Result.ErrorMsg:= 'MechanicPipelineWidth' + '|' + Cfg.MinPersleidingWidth.ToString + '|' + 'And' + '|' + Cfg.MaxPersleidingWidth.ToString + '|' + 'Millimeters' + '|' +
    'Found' + '|' + Persleiding^.Breedte.ToString+ '|' + '. (' + Persleiding^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;

function ValidatePersleidingLength(const Persleiding: PGWSWPersleiding): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Persleiding^.Lengte >= Cfg.MinPersleidingLength) and
    (Persleiding^.Lengte <= Cfg.MaxPersleidingLength);

  if not Result.IsValid then
    Result.ErrorMsg:= 'MechanicPipelineLength' + '|' + Cfg.MinPersleidingLength.ToString + '|' + 'And' + '|' + Cfg.MaxPersleidingLength.ToString + '|' + 'Meters' + '|' +
    'Found' + '|' + Persleiding^.Lengte.ToString+ '|' + '. (' + Persleiding^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;

function ValidatePersleidingHeight(const Persleiding: PGWSWPersleiding): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Persleiding^.Hoogte >= Cfg.MinPersleidingHeight) and
    (Persleiding^.Hoogte <= Cfg.MaxPersleidingHeight);

  if not Result.IsValid then
    Result.ErrorMsg:= 'MechanicPipelineHeight' + '|' + Cfg.MinPersleidingHeight.ToString + '|' + 'And' + '|' + Cfg.MaxPersleidingHeight.ToString + '|' + 'Millimeters' + '|' +
    'Found' + '|' + Persleiding^.Hoogte.ToString+ '|' + '. (' + Persleiding^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;

function ValidatePersleidingDiameter(const Persleiding: PGWSWPersleiding): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Persleiding^.Diameter >= Cfg.MinPersleidingDiameter) and
    (Persleiding^.Diameter <= Cfg.MaxPersleidingDiameter);

  if not Result.IsValid then
    Result.ErrorMsg:= 'MechanicPipelineDiameter' + '|' + Cfg.MinPersleidingDiameter.ToString + '|' + 'And' + '|' + Cfg.MaxPersleidingDiameter.ToString + '|' + 'Millimeters' + '|' +
    'Found' + '|' + Persleiding^.Diameter.ToString+ '|' + '. (' + Persleiding^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;
{$EndRegion Perseiding}

{$Region Kolk}
function ValidateKolkWidth(const Kolk: PGWSWKolk): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Kolk^.Breedte >= Cfg.MinKolkWidth) and
    (Kolk^.Breedte <= Cfg.MaxKolkWidth);

  if not Result.IsValid then
    Result.ErrorMsg:= 'GullyWidth' + '|' + Cfg.MinKolkWidth.ToString + '|' + 'And' + '|' + Cfg.MaxKolkWidth.ToString + '|' + 'Millimeters' + '|' +
    'Found' + '|' + Kolk^.Breedte.ToString+ '|' + '. (' + Kolk^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;

function ValidateKolkLength(const Kolk: PGWSWKolk): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Kolk^.Lengte >= Cfg.MinKolkLength) and
    (Kolk^.Lengte <= Cfg.MaxKolkLength);

  if not Result.IsValid then
    Result.ErrorMsg:= 'GullyLength' + '|' + Cfg.MinKolkLength.ToString + '|' + 'And' + '|' + Cfg.MaxKolkLength.ToString + '|' + 'Millimeters' + '|' +
    'Found' + '|' + Kolk^.Lengte.ToString+ '|' + '. (' + Kolk^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;

function ValidateKolkHeight(const Kolk: PGWSWKolk): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Kolk^.Hoogte >= Cfg.MinKolkHeight) and
    (Kolk^.Hoogte <= Cfg.MaxKolkHeight);

  if not Result.IsValid then
    Result.ErrorMsg:= 'GullyHeight' + '|' + Cfg.MinKolkHeight.ToString + '|' + 'And' + '|' + Cfg.MaxKolkHeight.ToString + '|' + 'Millimeters' + '|' +
    'Found' + '|' + Kolk^.Hoogte.ToString+ '|' + '. (' + Kolk^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;

function ValidateKolkDiameter(const Kolk: PGWSWKolk): TGWSWValidationResult;
begin
  Result.IsValid:=
    (Kolk^.Diameter >= Cfg.MinPersleidingDiameter) and
    (Kolk^.Diameter <= Cfg.MaxPersleidingDiameter);

  if not Result.IsValid then
    Result.ErrorMsg:= 'GullyDiameter' + '|' + Cfg.MinKolkDiameter.ToString + '|' + 'And' + '|' + Cfg.MaxKolkDiameter.ToString + '|' + 'Millimeters' + '|' +
    'Found' + '|' + Kolk^.Diameter.ToString+ '|' + '. (' + Kolk^.GUID + ')'
  else
    Result.ErrorMsg:= '';
end;

function ValidatePutZCoord(const Put: PGWSWPut): TGWSWValidationResult;
var
  BinnenOnderkant: Double;
  MaaiveldFout, ZFout: Boolean;
  Msg: String;
begin
  // Conform RIONED/GWSW-OroX is de Z-waarde van een put de binnenonderkant:
  // Z = maaiveldhoogte (m) − puthoogte (mm → m).
  if Put^.Hoogte > 0 then
    BinnenOnderkant:= Put^.Maaiveldhoogte - (Put^.Hoogte / 1000.0)
  else
    // Geen geldige puthoogte (0/negatief): gebruik maaiveldhoogte als
    // beste benadering. ValidatePutHeight rapporteert dit geval al als fout.
    BinnenOnderkant:= Put^.Maaiveldhoogte;

  // Maaiveldhoogte zelf moet ook binnen bereik liggen (wordt als apart
  // attribuut geëxporteerd als IncludePutMaaiveldhoogte aan staat).
  MaaiveldFout:= (Put^.Maaiveldhoogte < Cfg.MinZCoord) or
                  (Put^.Maaiveldhoogte > Cfg.MaxZCoord);

  // De afgeleide Z alleen apart melden als er echt een puthoogte is;
  // anders is hij identiek aan de maaiveldhoogte en dus dubbel.
  ZFout:= (Put^.Hoogte > 0) and
          ((BinnenOnderkant < Cfg.MinZCoord) or
          (BinnenOnderkant > Cfg.MaxZCoord));

  Result.IsValid:= not (MaaiveldFout or ZFout);

  if Result.IsValid then
    Result.ErrorMsg:= ''
  else begin
    Msg:= '';
    if MaaiveldFout then
      Msg:= 'Put: Maaiveldhoogte moet tussen ' + Cfg.MinZCoord.ToString +
            ' en ' + Cfg.MaxZCoord.ToString + ' liggen. Gevonden: ' +
            FormatFloat('0.000', Put^.Maaiveldhoogte) + ' m.';

    if ZFout then begin
      if Msg <> '' then Msg:= Msg + ' | ';
      Msg:= Msg + 'Put: Z-coördinaat (binnenonderkant) moet tussen ' +
            Cfg.MinZCoord.ToString + ' en ' + Cfg.MaxZCoord.ToString +
            ' liggen. Gevonden: ' + FormatFloat('0.000', BinnenOnderkant) +
            ' m (maaiveld=' + FormatFloat('0.000', Put^.Maaiveldhoogte) +
            ' m, hoogte=' + Put^.Hoogte.ToString + ' mm).';
    end;

    Result.ErrorMsg:= Msg;
  end;
end;

{$EndRegion Kolk}


end.

