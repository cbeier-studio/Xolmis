{ Xolmis' Web Utils

  Copyright (C) 2026 Christian Beier <hello@christianbeier.studio>

  This source is free software; you can redistribute it and/or modify it under the terms of the GNU General
  Public License as published by the Free Software Foundation; either version 3 of the License, or (at your
  option) any later version.

  This code is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied
  warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
  details.

  You should have received a copy of the GNU General Public License along with this program.  If not,
  see <https://www.gnu.org/licenses/>.
}

unit utils_web;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fphttpclient, opensslsockets, RegExpr;

  function GetPageTitle(const AURL: String): String;

implementation

function GetPageTitle(const AURL: String): String;
var
  Client: TFPHTTPClient;
  HTMLContent: String;
  RegEx: TRegExpr;
begin
  Result := '';
  Client := TFPHTTPClient.Create(nil);
  try
    Client.AllowRedirect := True;
    Client.AddHeader('User-Agent', 'Mozilla/5.0 (compatible; Lazarus)');
    HTMLContent := Client.Get(AURL);

    RegEx := TRegExpr.Create;
    try
      RegEx.Expression := '\<title\>(.*?)\</title\>';
      RegEx.ModifierI := True; // Case insensitive
      if RegEx.Exec(HTMLContent) then
        Result := Trim(RegEx.Match[1]);
    finally
      RegEx.Free;
    end;
  finally
    Client.Free;
  end;
end;

end.

