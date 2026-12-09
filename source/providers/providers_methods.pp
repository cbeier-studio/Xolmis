{ Xolmis' Methods SQL Provider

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

unit providers_methods;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, data_providers, data_types;

type

  { TMethodsSQL }

  TMethodsSQL = class(TInterfacedObject, IMethodsSQL)
  private
    FBackend: TDatabaseBackend;
  public
    constructor Create(ABackend: TDatabaseBackend);

    function CreateTable: String;
    function CreateIndexes: String;
    function SelectTable(aWhere: TSQLWhereClause): String;
    function SelectAll(aWhere: TSQLWhereClause): String;
    function Insert: String;
    function Update: String;
    function Delete: String;
    function DistinctCategories: String;
    function Find(aWhere: TSQLWhereClause; aCriteria: TCriteriaType): String;
  end;

implementation

{ TMethodsSQL }

constructor TMethodsSQL.Create(ABackend: TDatabaseBackend);
begin
  inherited Create;
  FBackend := ABackend;
end;

function TMethodsSQL.CreateIndexes: String;
begin
  Result :=
    'CREATE INDEX IF NOT EXISTS idx_methods_abbreviation ON methods (abbreviation COLLATE BINARY); ' +
    'CREATE INDEX IF NOT EXISTS idx_methods_ebird_name ON methods (ebird_name COLLATE NOCASE); ';
end;

function TMethodsSQL.CreateTable: String;
begin
  Result :=
    'CREATE TABLE IF NOT EXISTS methods (' +
      'method_id        INTEGER       UNIQUE PRIMARY KEY AUTOINCREMENT NOT NULL,' +
      'method_name      VARCHAR (100) UNIQUE NOT NULL,' +
      'abbreviation     VARCHAR (20),' +
      'ebird_name       VARCHAR (60),' +
      'category         VARCHAR (30),' +
      'description      TEXT,' +
      'recommended_uses TEXT,' +
      'notes            TEXT,' +
      'can_delete       BOOLEAN       DEFAULT (1),' +
      'allows_species_repetition BOOLEAN       DEFAULT (0),' +
      'has_time_limit            BOOLEAN       DEFAULT (0),' +
      'has_species_limit         BOOLEAN       DEFAULT (0),' +
      'requires_spatial_data     BOOLEAN       DEFAULT (0),' +
      'allows_transport_mode     BOOLEAN       DEFAULT (0),' +
      'user_inserted    INTEGER,' +
      'user_updated     INTEGER,' +
      'insert_date      DATETIME,' +
      'update_date      DATETIME,' +
      'exported_status  BOOLEAN       DEFAULT (0),' +
      'marked_status    BOOLEAN       DEFAULT (0),' +
      'active_status    BOOLEAN       DEFAULT (1),' +
      'inactivated_by   VARCHAR (5)' +
    ');';
end;

function TMethodsSQL.Delete: String;
begin
  Result :=
    'DELETE FROM methods ' +
    'WHERE method_id = :aid ';
end;

function TMethodsSQL.DistinctCategories: String;
begin
  Result :=
    'SELECT DISTINCT category FROM methods ' +
    'WHERE (category != '''') AND (category NOT NULL) ' +
    'ORDER BY category ASC ';
end;

function TMethodsSQL.Find(aWhere: TSQLWhereClause; aCriteria: TCriteriaType): String;
begin
  Result := 'SELECT method_id, method_name, abbreviation FROM methods ';

  case aWhere of
    swcNone: ;
    swcFindText:
    begin
      Result := Result +
        'WHERE ((lower(method_name) ' + CRITERIA_OPERATORS[aCriteria] + ' lower(:VALPARAM)) ' +
            'OR (lower(abbreviation) ' + CRITERIA_OPERATORS[aCriteria] + ' lower(:VALPARAM))) ' +
          'AND (active_status = 1) ';
    end;
    swcActiveAll:
      Result := Result + 'WHERE (active_status = 1) ';
    swcActiveMarked:
      Result := Result + 'WHERE (marked_status = 1) AND (active_status = 1) ';
    swcInactive:
      Result := Result + 'WHERE (active_status = 0) ';
  end;
end;

function TMethodsSQL.Insert: String;
begin
  Result :=
    'INSERT INTO methods (' +
      'method_name, ' +
      'abbreviation, ' +
      'category, ' +
      'ebird_name, ' +
      'description, ' +
      'recommended_uses, ' +
      'notes, ' +
      'allows_species_repetition, ' +
      'has_time_limit, ' +
      'has_species_limit, ' +
      'requires_spatial_data, ' +
      'allows_transport_mode, ' +
      'user_inserted, ' +
      'insert_date) ' +
    'VALUES (' +
      ':method_name, ' +
      ':abbreviation, ' +
      ':category, ' +
      ':ebird_name, ' +
      ':description, ' +
      ':recommended_uses, ' +
      ':notes, ' +
      ':allows_species_repetition, ' +
      ':has_time_limit, ' +
      ':has_species_limit, ' +
      ':requires_spatial_data, ' +
      ':allows_transport_mode, ' +
      ':user_inserted, ' +
      'datetime(''now'', ''subsec''))';
end;

function TMethodsSQL.SelectAll(aWhere: TSQLWhereClause): String;
begin
  Result := 'SELECT * FROM methods ';

  case aWhere of
    swcNone: ;
    swcId:
      Result := Result + 'WHERE (method_id = :cod) ';
    swcUpdateId:
      Result := Result + 'WHERE (method_id = :method_id) ';
    swcFieldValue:
      Result := Result + 'WHERE (%afield = :avalue) ';
    swcActiveEmpty:
      Result := Result + 'WHERE (method_id = -1) AND (active_status = 1) ';
    swcActiveAll:
      Result := Result + 'WHERE (active_status = 1) ';
    swcActiveMarked:
      Result := Result + 'WHERE (active_status = 1) AND (marked_status = 1) ';
    swcInactive:
      Result := Result + 'WHERE (active_status = 0) ';
    swcActiveParent: ;
    swcFindText: ;
  end;
end;

function TMethodsSQL.SelectTable(aWhere: TSQLWhereClause): String;
begin
  Result :=
    'SELECT ' +
      'method_id, ' +
      'method_name, ' +
      'abbreviation, ' +
      'ebird_name, ' +
      'category, ' +
      'description, ' +
      'recommended_uses, ' +
      'notes, ' +
      'can_delete, ' +
      'allows_species_repetition, ' +
      'has_time_limit, ' +
      'has_species_limit, ' +
      'requires_spatial_data, ' +
      'allows_transport_mode, ' +
      'user_inserted, ' +
      'user_updated, ' +
      'datetime(insert_date, ''localtime'') AS insert_date, ' +
      'datetime(update_date, ''localtime'') AS update_date, ' +
      'exported_status, ' +
      'marked_status, ' +
      'active_status, ' +
      'inactivated_by ' +
    'FROM methods ';

  case aWhere of
    swcNone: ;
    swcId:
      Result := Result + 'WHERE (method_id = :cod) ';
    swcUpdateId:
      Result := Result + 'WHERE (method_id = :method_id) ';
    swcFieldValue:
      Result := Result + 'WHERE (%afield = :avalue) ';
    swcActiveEmpty:
      Result := Result + 'WHERE (method_id = -1) AND (active_status = 1) ';
    swcActiveAll:
      Result := Result + 'WHERE (active_status = 1) ';
    swcActiveMarked:
      Result := Result + 'WHERE (active_status = 1) AND (marked_status = 1) ';
    swcInactive:
      Result := Result + 'WHERE (active_status = 0) ';
    swcActiveParent: ;
    swcFindText: ;
  end;
end;

function TMethodsSQL.Update: String;
begin
  Result :=
    'UPDATE methods SET ' +
      'method_name = :method_name, ' +
      'abbreviation = :abbreviation, ' +
      'category = :category, ' +
      'ebird_name = :ebird_name, ' +
      'description = :description, ' +
      'recommended_uses = :recommended_uses, ' +
      'notes = :notes, ' +
      'allows_species_repetition = :allows_species_repetition, ' +
      'has_time_limit = :has_time_limit, ' +
      'has_species_limit = :has_species_limit, ' +
      'requires_spatial_data = :requires_spatial_data, ' +
      'allows_transport_mode = :allows_transport_mode, ' +
      'user_updated = :user_updated, ' +
      'update_date = datetime(''now'', ''subsec''), ' +
      'marked_status = :marked_status, ' +
      'active_status = :active_status ' +
    'WHERE (method_id = :method_id) ';
end;

end.

