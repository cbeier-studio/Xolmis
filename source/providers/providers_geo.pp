{ Xolmis' Geo SQL Provider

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

unit providers_geo;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, data_providers, data_types, models_record_types;

type

  { TGazetteerSQL }

  TGazetteerSQL = class(TInterfacedObject, IGazetteerSQL)
  private
    FBackend: TDatabaseBackend;
  public
    constructor Create(ABackend: TDatabaseBackend);

    function CreateTable: String;
    function CreateIndexes: String;
    function SelectTable(aWhere: TSQLWhereClause): String;
    function SelectAll(aWhere: TSQLWhereClause): String;
    function SelectHierarchy: String;
    function SelectTree(const aTableFilter: TTableType): String;
    function Insert: String;
    function Update: String;
    function UpdateHierarchy: String;
    function Delete: String;
    function Find(aWhere: TSQLWhereClause; aCriteria: TCriteriaType; aRankFilter: TGazetteerFilters): String;
  end;

  { TPoiLibrarySQL }

  TPoiLibrarySQL = class(TInterfacedObject, IPoiLibrarySQL)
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
  end;

implementation

{ TGazetteerSQL }

constructor TGazetteerSQL.Create(ABackend: TDatabaseBackend);
begin
  inherited Create;
  FBackend := ABackend;
end;

function TGazetteerSQL.CreateIndexes: String;
begin
  Result :=
    'CREATE INDEX IF NOT EXISTS idx_gazetteer_site_name ON gazetteer (site_name COLLATE NOCASE); ' +
    'CREATE INDEX IF NOT EXISTS idx_gazetteer_fullname ON gazetteer (full_name COLLATE NOCASE); ' +
    'CREATE INDEX IF NOT EXISTS idx_gazetteer_ebird_name ON gazetteer (ebird_name COLLATE NOCASE); ' +
    'CREATE INDEX IF NOT EXISTS idx_gazetteer_parent_site ON gazetteer (parent_site_id COLLATE BINARY); ' +
    'CREATE INDEX IF NOT EXISTS idx_gazetteer_country ON gazetteer (country_id COLLATE BINARY); ' +
    'CREATE INDEX IF NOT EXISTS idx_gazetteer_state ON gazetteer (state_id COLLATE BINARY); ' +
    'CREATE INDEX IF NOT EXISTS idx_gazetteer_municipality ON gazetteer (municipality_id COLLATE BINARY); ' +
    'CREATE INDEX IF NOT EXISTS idx_gazetteer_coordinate ON gazetteer (longitude, latitude); ';
end;

function TGazetteerSQL.CreateTable: String;
begin
  Result :=
    'CREATE TABLE IF NOT EXISTS gazetteer (' +
      'site_id         INTEGER       UNIQUE PRIMARY KEY AUTOINCREMENT NOT NULL,' +
      'site_name       VARCHAR (60)  NOT NULL,' +
      'abbreviation    VARCHAR (10),' +
      'longitude       REAL,' +
      'latitude        REAL,' +
      'altitude        REAL,' +
      'site_rank       CHAR (1),' +
      'parent_site_id  INTEGER,' +
      'country_id      INTEGER,' +
      'state_id        INTEGER,' +
      'county_id       INTEGER,' +
      'municipality_id INTEGER,' +
      'locality_id     INTEGER,' +
      'full_name       VARCHAR (180),' +
      'ebird_name      VARCHAR (150),' +
      'language        VARCHAR (10),' +
      'description     TEXT,' +
      'notes           TEXT,' +
      'user_inserted   INTEGER,' +
      'user_updated    INTEGER,' +
      'insert_date     DATETIME,' +
      'update_date     DATETIME,' +
      'exported_status BOOLEAN       DEFAULT (0),' +
      'marked_status   BOOLEAN       DEFAULT (0),' +
      'active_status   BOOLEAN       DEFAULT (1),' +
      'inactivated_by  VARCHAR (5)' +
    ');';
end;

function TGazetteerSQL.Delete: String;
begin
  Result :=
    'DELETE FROM gazetteer ' +
    'WHERE site_id = :aid';
end;

function TGazetteerSQL.Find(aWhere: TSQLWhereClause; aCriteria: TCriteriaType; aRankFilter: TGazetteerFilters
  ): String;
var
  F: TGazetteerFilter;
  strFiltro, strOr: String;
begin
  strOr := EmptyStr;
  strFiltro := EmptyStr;

  Result := 'SELECT site_id, full_name, site_name, abbreviation FROM gazetteer ';

  case aWhere of
    swcNone: ;
    swcFindText:
    begin
      Result := Result +
        'WHERE ((lower(full_name) ' + CRITERIA_OPERATORS[aCriteria] + ' lower(:VALPARAM)) ' +
          'OR (lower(site_name) ' + CRITERIA_OPERATORS[aCriteria] + ' lower(:VALPARAM)) ' +
          'OR (lower(abbreviation) ' + CRITERIA_OPERATORS[aCriteria] + ' lower(:VALPARAM))) ';
      if not (gfAll in aRankFilter) then
      begin
        Result := Result + 'AND (';
        for F in aRankFilter do
        begin
          case F of
            gfAll: ; // do nothing
            gfCountries:
              strFiltro := strOr + '(site_rank = ''C'') ';
            gfStates:
              strFiltro := strOr + '(site_rank = ''S'') ';
            gfCounties:
              strFiltro := strOr + '(site_rank = ''O'') ';
            gfCities:
              strFiltro := strOr + '(site_rank = ''M'') ';
            gfLocalities:
              strFiltro := strOr + '(site_rank = ''L'') ';
            gfProperties:
              strFiltro := strOr + '(site_rank = ''P'') ';
          end;
          Result := Result + strFiltro;
          strOr := 'OR ';
        end;
        Result := Result + ')';
      end;
      Result := Result + 'AND (active_status = 1) ';
    end;
    swcActiveAll:
      Result := Result + 'WHERE (active_status = 1) ';
    swcActiveMarked:
      Result := Result + 'WHERE (marked_status = 1) AND (active_status = 1) ';
    swcInactive:
      Result := Result + 'WHERE (active_status = 0) ';
  end;
end;

function TGazetteerSQL.Insert: String;
begin
  Result :=
    'INSERT INTO gazetteer (' +
      'site_name, ' +
      'abbreviation, ' +
      'longitude, ' +
      'latitude, ' +
      'altitude, ' +
      'site_rank, ' +
      'parent_site_id, ' +
      'country_id, ' +
      'state_id, ' +
      'county_id, ' +
      'municipality_id, ' +
      'locality_id, ' +
      'full_name, ' +
      'ebird_name, ' +
      'language, ' +
      'description, ' +
      'notes, ' +
      'user_inserted, ' +
      'insert_date) ' +
    'VALUES (' +
      ':site_name, ' +
      ':abbreviation, ' +
      ':longitude, ' +
      ':latitude, ' +
      ':altitude, ' +
      ':site_rank, ' +
      ':parent_site_id, ' +
      ':country_id, ' +
      ':state_id, ' +
      ':county_id, ' +
      ':municipality_id, ' +
      ':locality_id, ' +
      ':full_name, ' +
      ':ebird_name, ' +
      ':language, ' +
      ':description, ' +
      ':notes, ' +
      ':user_inserted, ' +
      'datetime(''now'', ''subsec''))';
end;

function TGazetteerSQL.SelectAll(aWhere: TSQLWhereClause): String;
begin
  Result :=
    'SELECT g.*, ' +
      'gp.site_name AS parent_site_name, ' +
      'gl.site_name AS locality_name, ' +
      'gm.site_name AS municipality_name, ' +
      'go.site_name AS county_name, ' +
      'gs.site_name AS state_name, ' +
      'gc.site_name AS country_name ' +
    'FROM gazetteer AS g ' +
    'LEFT JOIN gazetteer AS gp ON g.parent_site_id = gp.site_id ' +
    'LEFT JOIN gazetteer AS gl ON g.locality_id = gl.site_id ' +
    'LEFT JOIN gazetteer AS gm ON g.municipality_id = gm.site_id ' +
    'LEFT JOIN gazetteer AS go ON g.county_id = go.site_id ' +
    'LEFT JOIN gazetteer AS gs ON g.state_id = gs.site_id ' +
    'LEFT JOIN gazetteer AS gc ON g.country_id = gc.site_id ';

  case aWhere of
    swcNone: ;
    swcId:
      Result := Result + 'WHERE (g.site_id = :cod) ';
    swcUpdateId:
      Result := Result + 'WHERE (g.site_id = :site_id) ';
    swcFieldValue:
      Result := Result + 'WHERE (%afield = :avalue) ';
    swcActiveEmpty:
      Result := Result + 'WHERE (g.site_id = -1) AND (g.active_status = 1) ';
    swcActiveAll:
      Result := Result + 'WHERE (g.active_status = 1) ';
    swcActiveMarked:
      Result := Result + 'WHERE (g.active_status = 1) AND (g.marked_status = 1) ';
    swcInactive:
      Result := Result + 'WHERE (g.active_status = 0) ';
    swcActiveParent: ;
    swcFindText: ;
  end;
end;

function TGazetteerSQL.SelectHierarchy: String;
begin
  Result :=
    'SELECT country_id, state_id, county_id, municipality_id, locality_id FROM gazetteer ' +
    'WHERE site_id = :asite ';
end;

function TGazetteerSQL.SelectTable(aWhere: TSQLWhereClause): String;
begin
  Result :=
    'SELECT ' +
      'site_id, ' +
      'site_name, ' +
      'abbreviation, ' +
      'longitude, ' +
      'latitude, ' +
      'altitude, ' +
      'site_rank, ' +
      'parent_site_id, ' +
      'country_id, ' +
      'state_id, ' +
      'county_id, ' +
      'municipality_id, ' +
      'locality_id, ' +
      'full_name, ' +
      'ebird_name, ' +
      'language, ' +
      'description, ' +
      'notes, ' +
      'user_inserted, ' +
      'user_updated, ' +
      'datetime(insert_date, ''localtime'') AS insert_date, ' +
      'datetime(update_date, ''localtime'') AS update_date, ' +
      'exported_status, ' +
      'marked_status, ' +
      'active_status, ' +
      'inactivated_by ' +
    'FROM gazetteer ';

  case aWhere of
    swcNone: ;
    swcId:
      Result := Result + 'WHERE (site_id = :cod) ';
    swcUpdateId:
      Result := Result + 'WHERE (site_id = :site_id) ';
    swcFieldValue:
      Result := Result + 'WHERE (%afield = :avalue) ';
    swcActiveEmpty:
      Result := Result + 'WHERE (site_id = -1) AND (active_status = 1) ';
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

function TGazetteerSQL.SelectTree(const aTableFilter: TTableType): String;
begin
  if (aTableFilter = tbInstitutions) or (aTableFilter = tbPeople) then
  begin
    Result :=
      'WITH SiteDetails AS (' +
        'SELECT ' +
          'site_id, ' +
          'site_name, ' +
          'municipality_id, ' +
          'county_id, ' +
          'state_id, ' +
          'country_id ' +
        'FROM gazetteer' +
      ') ';
  end
  else
  begin
    Result :=
      'WITH SiteDetails AS (' +
        'SELECT ' +
          'site_id, ' +
          'site_name, ' +
          //'locality_id, ' +
          'municipality_id, ' +
          'county_id, ' +
          'state_id, ' +
          'country_id ' +
        'FROM gazetteer' +
      ') ';
  end;

  if (aTableFilter = tbGazetteer) then
    Result := Result +
      'SELECT g.municipality_id, g.county_id, g.state_id, g.country_id, ' +
        //'l.site_name AS locality_name, ' +
        'm.site_name AS municipality_name, ' +
        'o.site_name AS county_name, ' +
        's.site_name AS state_name, ' +
        'p.site_name AS country_name ' +
      'FROM gazetteer AS g ' +
      //'LEFT JOIN SiteDetails AS l ON g.locality_id = l.site_id ' +
      'LEFT JOIN SiteDetails AS m ON g.municipality_id = m.site_id ' +
      'LEFT JOIN SiteDetails AS o ON g.county_id = o.site_id ' +
      'LEFT JOIN SiteDetails AS s ON g.state_id = s.site_id ' +
      'LEFT JOIN SiteDetails AS p ON g.country_id = p.site_id ' +
      'WHERE (g.active_status = 1) ';

  if (aTableFilter = tbSurveys) or (aTableFilter = tbNone) then
    Result := Result +
      'SELECT sv.locality_id, g.municipality_id, g.county_id, g.state_id, g.country_id, ' +
        //'l.site_name AS locality_name, ' +
        'm.site_name AS municipality_name, ' +
        'o.site_name AS county_name, ' +
        's.site_name AS state_name, ' +
        'p.site_name AS country_name ' +
      'FROM surveys AS sv ' +
      'JOIN SiteDetails AS g ON sv.locality_id = g.site_id ' +
      //'LEFT JOIN SiteDetails AS l ON g.locality_id = l.site_id ' +
      'LEFT JOIN SiteDetails AS m ON g.municipality_id = m.site_id ' +
      'LEFT JOIN SiteDetails AS o ON g.county_id = o.site_id ' +
      'LEFT JOIN SiteDetails AS s ON g.state_id = s.site_id ' +
      'LEFT JOIN SiteDetails AS p ON g.country_id = p.site_id ' +
      'WHERE (sv.active_status = 1) ';
  if (aTableFilter = tbNone) then
    Result := Result + 'UNION ';
  if (aTableFilter = tbCaptures) or (aTableFilter = tbNone) then
    Result := Result +
      'SELECT c.locality_id, g.municipality_id, g.county_id, g.state_id, g.country_id, ' +
        //'l.site_name AS locality_name, ' +
        'm.site_name AS municipality_name, ' +
        'o.site_name AS county_name, ' +
        's.site_name AS state_name, ' +
        'p.site_name AS country_name ' +
      'FROM captures AS c ' +
      'LEFT JOIN SiteDetails AS g ON c.locality_id = g.site_id ' +
      //'LEFT JOIN SiteDetails AS l ON g.locality_id = l.site_id ' +
      'LEFT JOIN SiteDetails AS m ON g.municipality_id = m.site_id ' +
      'LEFT JOIN SiteDetails AS o ON g.county_id = o.site_id ' +
      'LEFT JOIN SiteDetails AS s ON g.state_id = s.site_id ' +
      'LEFT JOIN SiteDetails AS p ON g.country_id = p.site_id ' +
      'WHERE (c.active_status = 1) ';
  if (aTableFilter = tbNone) then
    Result := Result + 'UNION ';
  if (aTableFilter = tbFeathers) or (aTableFilter = tbNone) then
    Result := Result +
      'SELECT ft.locality_id, g.municipality_id, g.county_id, g.state_id, g.country_id, ' +
        //'l.site_name AS locality_name, ' +
        'm.site_name AS municipality_name, ' +
        'o.site_name AS county_name, ' +
        's.site_name AS state_name, ' +
        'p.site_name AS country_name ' +
      'FROM feathers AS ft ' +
      'LEFT JOIN SiteDetails AS g ON ft.locality_id = g.site_id ' +
      //'LEFT JOIN SiteDetails AS l ON g.locality_id = l.site_id ' +
      'LEFT JOIN SiteDetails AS m ON g.municipality_id = m.site_id ' +
      'LEFT JOIN SiteDetails AS o ON g.county_id = o.site_id ' +
      'LEFT JOIN SiteDetails AS s ON g.state_id = s.site_id ' +
      'LEFT JOIN SiteDetails AS p ON g.country_id = p.site_id ' +
      'WHERE (ft.active_status = 1) ';
  if (aTableFilter = tbNone) then
    Result := Result + 'UNION ';
  if (aTableFilter = tbSightings) or (aTableFilter = tbNone) then
    Result := Result +
      'SELECT st.locality_id, g.municipality_id, g.county_id, g.state_id, g.country_id, ' +
        //'l.site_name AS locality_name, ' +
        'm.site_name AS municipality_name, ' +
        'o.site_name AS county_name, ' +
        's.site_name AS state_name, ' +
        'p.site_name AS country_name ' +
      'FROM sightings AS st ' +
      'LEFT JOIN SiteDetails AS g ON st.locality_id = g.site_id ' +
      //'LEFT JOIN SiteDetails AS l ON g.locality_id = l.site_id ' +
      'LEFT JOIN SiteDetails AS m ON g.municipality_id = m.site_id ' +
      'LEFT JOIN SiteDetails AS o ON g.county_id = o.site_id ' +
      'LEFT JOIN SiteDetails AS s ON g.state_id = s.site_id ' +
      'LEFT JOIN SiteDetails AS p ON g.country_id = p.site_id ' +
      'WHERE (st.active_status = 1) ';
  if (aTableFilter = tbNone) then
    Result := Result + 'UNION ';
  if (aTableFilter = tbNests) or (aTableFilter = tbNone) then
    Result := Result +
      'SELECT n.locality_id, g.municipality_id, g.county_id, g.state_id, g.country_id, ' +
        //'l.site_name AS locality_name, ' +
        'm.site_name AS municipality_name, ' +
        'o.site_name AS county_name, ' +
        's.site_name AS state_name, ' +
        'p.site_name AS country_name ' +
      'FROM nests AS n ' +
      'LEFT JOIN SiteDetails AS g ON n.locality_id = g.site_id ' +
      //'LEFT JOIN SiteDetails AS l ON g.locality_id = l.site_id ' +
      'LEFT JOIN SiteDetails AS m ON g.municipality_id = m.site_id ' +
      'LEFT JOIN SiteDetails AS o ON g.county_id = o.site_id ' +
      'LEFT JOIN SiteDetails AS s ON g.state_id = s.site_id ' +
      'LEFT JOIN SiteDetails AS p ON g.country_id = p.site_id ' +
      'WHERE (n.active_status = 1) ';
  if (aTableFilter = tbNone) then
    Result := Result + 'UNION ';
  if (aTableFilter = tbInstitutions) or (aTableFilter = tbNone) then
    Result := Result +
      'SELECT it.municipality_id, it.state_id, it.country_id, ' +
        'm.site_name AS municipality_name, ' +
        'o.site_name AS county_name, ' +
        's.site_name AS state_name, ' +
        'p.site_name AS country_name ' +
      'FROM institutions AS it ' +
      'LEFT JOIN SiteDetails AS m ON it.municipality_id = m.site_id ' +
      'LEFT JOIN SiteDetails AS o ON it.county_id = o.site_id ' +
      'LEFT JOIN SiteDetails AS s ON it.state_id = s.site_id ' +
      'LEFT JOIN SiteDetails AS p ON it.country_id = p.site_id ' +
      'WHERE (it.active_status = 1) ';
  if (aTableFilter = tbNone) then
    Result := Result + 'UNION ';
  if (aTableFilter = tbPeople) or (aTableFilter = tbNone) then
    Result := Result +
      'SELECT pp.municipality_id, pp.state_id, pp.country_id, ' +
        'm.site_name AS municipality_name, ' +
        'o.site_name AS county_name, ' +
        's.site_name AS state_name, ' +
        'p.site_name AS country_name ' +
      'FROM people AS pp ' +
      'LEFT JOIN SiteDetails AS m ON pp.municipality_id = m.site_id ' +
      'LEFT JOIN SiteDetails AS o ON pp.county_id = o.site_id ' +
      'LEFT JOIN SiteDetails AS s ON pp.state_id = s.site_id ' +
      'LEFT JOIN SiteDetails AS p ON pp.country_id = p.site_id ' +
      'WHERE (pp.active_status = 1) ';
  if (aTableFilter = tbNone) then
    Result := Result + 'UNION ';
  if (aTableFilter = tbSpecimens) or (aTableFilter = tbNone) then
    Result := Result +
      'SELECT sp.locality_id, g.municipality_id, g.county_id, g.state_id, g.country_id, ' +
        //'l.site_name AS locality_name, ' +
        'm.site_name AS municipality_name, ' +
        'o.site_name AS county_name, ' +
        's.site_name AS state_name, ' +
        'p.site_name AS country_name ' +
      'FROM specimens AS sp ' +
      'LEFT JOIN SiteDetails AS g ON sp.locality_id = g.site_id ' +
      //'LEFT JOIN SiteDetails AS l ON g.locality_id = l.site_id ' +
      'LEFT JOIN SiteDetails AS m ON g.municipality_id = m.site_id ' +
      'LEFT JOIN SiteDetails AS o ON g.county_id = o.site_id ' +
      'LEFT JOIN SiteDetails AS s ON g.state_id = s.site_id ' +
      'LEFT JOIN SiteDetails AS p ON g.country_id = p.site_id ' +
      'WHERE (sp.active_status = 1) ';
  if (aTableFilter = tbNone) then
    Result := Result + 'UNION ';
  if (aTableFilter = tbSamplingPlots) or (aTableFilter = tbNone) then
    Result := Result +
      'SELECT pl.locality_id, g.municipality_id, g.county_id, g.state_id, g.country_id, ' +
        //'l.site_name AS locality_name, ' +
        'm.site_name AS municipality_name, ' +
        'o.site_name AS county_name, ' +
        's.site_name AS state_name, ' +
        'p.site_name AS country_name ' +
      'FROM sampling_plots AS pl ' +
      'LEFT JOIN SiteDetails AS g ON pl.locality_id = g.site_id ' +
      //'LEFT JOIN SiteDetails AS l ON g.locality_id = l.site_id ' +
      'LEFT JOIN SiteDetails AS m ON g.municipality_id = m.site_id ' +
      'LEFT JOIN SiteDetails AS o ON g.county_id = o.site_id ' +
      'LEFT JOIN SiteDetails AS s ON g.state_id = s.site_id ' +
      'LEFT JOIN SiteDetails AS p ON g.country_id = p.site_id ' +
      'WHERE (pl.active_status = 1) ';

  if (aTableFilter = tbInstitutions) then
  begin
    Result := Result + 'GROUP BY it.country_id, it.state_id, it.county_id, it.municipality_id ';
    Result := Result +
      'ORDER BY country_name ASC, state_name ASC, county_name ASC, municipality_name ASC ';
  end
  else
  if (aTableFilter = tbPeople) then
  begin
    Result := Result + 'GROUP BY pp.country_id, pp.state_id, pp.county_id, pp.municipality_id ';
    Result := Result +
      'ORDER BY country_name ASC, state_name ASC, county_name ASC, municipality_name ASC ';
  end
  else
  begin
    Result := Result + 'GROUP BY g.country_id, g.state_id, g.county_id, g.municipality_id ';
    Result := Result +
      'ORDER BY country_name ASC, state_name ASC, county_name ASC, municipality_name ASC ';
  end;
end;

function TGazetteerSQL.Update: String;
begin
  Result :=
    'UPDATE gazetteer SET ' +
      'site_name = :site_name, ' +
      'abbreviation = :abbreviation, ' +
      'longitude = :longitude, ' +
      'latitude = :latitude, ' +
      'altitude = :altitude, ' +
      'site_rank = :site_rank, ' +
      'parent_site_id = :parent_site_id, ' +
      'country_id = :country_id, ' +
      'state_id = :state_id, ' +
      'county_id = :county_id, ' +
      'municipality_id = :municipality_id, ' +
      'locality_id = :locality_id, ' +
      'full_name = :full_name, ' +
      'ebird_name = :ebird_name, ' +
      'language = :language, ' +
      'description = :description, ' +
      'notes = :notes, ' +
      'user_updated = :user_updated, ' +
      'update_date = datetime(''now'', ''subsec''), ' +
      'marked_status = :marked_status, ' +
      'active_status = :active_status ' +
    'WHERE (site_id = :site_id) ';
end;

function TGazetteerSQL.UpdateHierarchy: String;
begin
  Result :=
    'UPDATE gazetteer SET ' +
      'country_id = :country_id, ' +
      'state_id = :state_id, ' +
      'county_id = :county_id, ' +
      'municipality_id = :municipality_id, ' +
      'locality_id = :locality_id ' +
    'WHERE site_id = :aid';
end;

{ TPoiLibrarySQL }

constructor TPoiLibrarySQL.Create(ABackend: TDatabaseBackend);
begin
  inherited Create;
  FBackend := ABackend;
end;

function TPoiLibrarySQL.CreateIndexes: String;
begin
  Result :=
    'CREATE INDEX IF NOT EXISTS idx_poi_library_date ON poi_library (sample_date COLLATE BINARY) WHERE active_status = 1; ' +
    'CREATE INDEX IF NOT EXISTS idx_poi_library_name ON poi_library (poi_name COLLATE NOCASE); ' +
    'CREATE INDEX IF NOT EXISTS idx_poi_library_coordinate ON poi_library (longitude, latitude); ' +
    'CREATE INDEX IF NOT EXISTS idx_poi_library_individual ON poi_library (individual_id); ';
end;

function TPoiLibrarySQL.CreateTable: String;
begin
  Result :=
    'CREATE TABLE IF NOT EXISTS poi_library (' +
      'poi_id          INTEGER      PRIMARY KEY AUTOINCREMENT UNIQUE NOT NULL,' +
      'sample_date     DATE         NOT NULL,' +
      'sample_time     TIME,' +
      'poi_name        VARCHAR (60),' +
      'longitude       REAL,' +
      'latitude        REAL,' +
      'altitude        REAL,' +
      'coordinate_precision VARCHAR (3),' +
      'observer_id     INTEGER      REFERENCES people (person_id),' +
      'taxon_id        INTEGER      REFERENCES zoo_taxa (taxon_id),' +
      'individual_id   INTEGER      REFERENCES individuals (individual_id) ON DELETE CASCADE,' +
      'sighting_id     INTEGER      REFERENCES sightings (sighting_id) ON UPDATE CASCADE,' +
      'survey_id       INTEGER      REFERENCES surveys (survey_id),' +
      'notes           TEXT,' +
      'user_inserted   INTEGER,' +
      'user_updated    INTEGER,' +
      'insert_date     DATETIME,' +
      'update_date     DATETIME,' +
      'exported_status BOOLEAN      DEFAULT (0),' +
      'marked_status   BOOLEAN      DEFAULT (0),' +
      'active_status   BOOLEAN      DEFAULT (1),' +
      'inactivated_by  VARCHAR (5)' +
    ');';
end;

function TPoiLibrarySQL.Delete: String;
begin
  Result :=
    'DELETE FROM poi_library ' +
    'WHERE poi_id = :aid';
end;

function TPoiLibrarySQL.Insert: String;
begin
  Result :=
    'INSERT INTO poi_library (' +
      'sample_date, ' +
      'sample_time, ' +
      'poi_name, ' +
      'longitude, ' +
      'latitude, ' +
      'coordinate_precision, ' +
      'altitude, ' +
      'observer_id, ' +
      'taxon_id, ' +
      'individual_id, ' +
      'sighting_id, ' +
      'survey_id, ' +
      'notes, ' +
      'user_inserted, ' +
      'insert_date) ' +
    'VALUES (' +
      'date(:sample_date), ' +
      'time(:sample_time), ' +
      ':poi_name, ' +
      ':longitude, ' +
      ':latitude, ' +
      ':coordinate_precision, ' +
      ':altitude, ' +
      ':observer_id, ' +
      ':taxon_id, ' +
      ':individual_id, ' +
      ':sighting_id, ' +
      ':survey_id, ' +
      ':notes, ' +
      ':user_inserted, ' +
      'datetime(''now'', ''subsec''))';
end;

function TPoiLibrarySQL.SelectAll(aWhere: TSQLWhereClause): String;
begin
  Result :=
    'SELECT poi.*, ' +
      'p.full_name AS observer_name, ' +
      'z.scientific_name AS taxon_name, ' +
      'i.full_name AS individual_name, ' +
      's.full_name AS sighting_name, ' +
      'sv.full_name AS survey_name ' +
    'FROM poi_library AS poi ' +
    'LEFT JOIN people AS p ON poi.observer_id = p.person_id ' +
    'LEFT JOIN zoo_taxa AS z ON poi.taxon_id = z.taxon_id ' +
    'LEFT JOIN individuals AS i ON poi.individual_id = i.individual_id ' +
    'LEFT JOIN sightings AS s ON poi.sighting_id = s.sighting_id ' +
    'LEFT JOIN surveys AS sv ON poi.survey_id = sv.survey_id ';

  case aWhere of
    swcNone: ;
    swcId:
      Result := Result + 'WHERE (poi.poi_id = :cod) ';
    swcUpdateId:
      Result := Result + 'WHERE (poi.poi_id = :poi_id) ';
    swcFieldValue:
      Result := Result + 'WHERE (%afield = :avalue) ';
    swcActiveEmpty:
      Result := Result + 'WHERE (poi.poi_id = -1) AND (poi.active_status = 1) ';
    swcActiveAll:
      Result := Result + 'WHERE (poi.active_status = 1) ';
    swcActiveMarked:
      Result := Result + 'WHERE (poi.active_status = 1) AND (poi.marked_status = 1) ';
    swcInactive:
      Result := Result + 'WHERE (poi.active_status = 0) ';
    swcActiveParent: ;
    swcFindText: ;
  end;
end;

function TPoiLibrarySQL.SelectTable(aWhere: TSQLWhereClause): String;
begin
  Result :=
    'SELECT ' +
      'poi_id, ' +
      'sample_date, ' +
      'sample_time, ' +
      'poi_name, ' +
      'longitude, ' +
      'latitude, ' +
      'coordinate_precision, ' +
      'altitude, ' +
      'observer_id, ' +
      'taxon_id, ' +
      'individual_id, ' +
      'sighting_id, ' +
      'survey_id, ' +
      'notes, ' +
      'user_inserted, ' +
      'user_updated, ' +
      'datetime(insert_date, ''localtime'') AS insert_date, ' +
      'datetime(update_date, ''localtime'') AS update_date, ' +
      'exported_status, ' +
      'marked_status, ' +
      'active_status, ' +
      'inactivated_by ' +
    'FROM poi_library ';

  case aWhere of
    swcNone: ;
    swcId:
      Result := Result + 'WHERE (poi_id = :cod) ';
    swcUpdateId:
      Result := Result + 'WHERE (poi_id = :poi_id) ';
    swcFieldValue:
      Result := Result + 'WHERE (%afield = :avalue) ';
    swcActiveEmpty:
      Result := Result + 'WHERE (poi_id = -1) AND (active_status = 1) ';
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

function TPoiLibrarySQL.Update: String;
begin
  Result :=
    'UPDATE poi_library SET ' +
      'sample_date = date(:sample_date), ' +
      'sample_time = time(:sample_time), ' +
      'poi_name = :poi_name, ' +
      'longitude = :longitude, ' +
      'latitude = :latitude, ' +
      'coordinate_precision = :coordinate_precision, ' +
      'altitude = :altitude, ' +
      'observer_id = :observer_id, ' +
      'taxon_id = :taxon_id, ' +
      'individual_id = :individual_id, ' +
      'sighting_id = :sighting_id, ' +
      'survey_id = :survey_id, ' +
      'notes = :notes, ' +
      'user_updated = :user_updated, ' +
      'update_date = datetime(''now'', ''subsec''), ' +
      'marked_status = :marked_status, ' +
      'active_status = :active_status ' +
    'WHERE (poi_id = :poi_id) ';
end;

end.

