unit test_models_people;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, DB, SQLDB, SQLite3Conn, fpcunit, testregistry,
  models_people, models_users, data_providers, data_types, utils_global;

type
  TPeopleProfileImageTest = class(TTestCase)
  published
    procedure TestProfileImagePersistence;
  end;

implementation

procedure TPeopleProfileImageTest.TestProfileImagePersistence;
const
  Image1: RawByteString = #137'PNG'#0#255#1;
  Image2: RawByteString = #255#216#0#128#255;
var
  Connection: TSQLite3Connection;
  Transaction: TSQLTransaction;
  Query: TSQLQuery;
  Repo: TPersonRepository;
  Person, Loaded, CopyPerson: TPerson;
  OldProvider: ISQLProvider;
  OldUser: TUser;
begin
  OldProvider := xProvider;
  OldUser := ActiveUser;
  Connection := TSQLite3Connection.Create(nil);
  Transaction := TSQLTransaction.Create(nil);
  Query := TSQLQuery.Create(nil);
  Repo := nil;
  Person := TPerson.Create;
  Loaded := TPerson.Create;
  CopyPerson := TPerson.Create;
  ActiveUser := TUser.Create;
  xProvider := TSQLProvider.Create(dbSqlite);
  try
    Connection.DatabaseName := ':memory:';
    Connection.Transaction := Transaction;
    Transaction.DataBase := Connection;
    Query.DataBase := Connection;
    Query.Transaction := Transaction;
    Connection.Open;
    Connection.ExecuteDirect(xProvider.People.CreateTable);
    Connection.ExecuteDirect('CREATE TABLE institutions (institution_id INTEGER, full_name TEXT)');
    Repo := TPersonRepository.Create(Connection);

    Person.FullName := 'Test Person';
    Person.Abbreviation := 'TP';
    Person.Citation := 'Person';
    Person.ProfileImage := Image1;
    Repo.Insert(Person);
    Transaction.CommitRetaining;

    Query.SQL.Text := 'SELECT typeof(profile_image) FROM people WHERE person_id = :id';
    Query.ParamByName('id').AsInteger := Person.Id;
    Query.Open;
    CheckEquals('blob', Query.Fields[0].AsString);
    Query.Close;
    Repo.GetById(Person.Id, Loaded);
    CheckTrue(Loaded.ProfileImage = Image1);

    CopyPerson.Assign(Loaded);
    CheckTrue(CopyPerson.ProfileImage = Image1);
    CopyPerson.FullName := 'Updated Person';
    Repo.Update(CopyPerson);
    Loaded.Clear;
    Repo.GetById(Person.Id, Loaded);
    CheckTrue(Loaded.ProfileImage = Image1);

    Loaded.ProfileImage := Image2;
    Repo.Update(Loaded);
    Transaction.RollbackRetaining;
    Loaded.Clear;
    Repo.GetById(Person.Id, Loaded);
    CheckTrue(Loaded.ProfileImage = Image1);

    Loaded.ProfileImage := Image2;
    Repo.Update(Loaded);
    Loaded.Clear;
    Repo.GetById(Person.Id, Loaded);
    CheckTrue(Loaded.ProfileImage = Image2);

    Loaded.ProfileImage := '';
    Repo.Update(Loaded);
    Query.SQL.Text := 'SELECT profile_image IS NULL FROM people WHERE person_id = :id';
    Query.ParamByName('id').AsInteger := Person.Id;
    Query.Open;
    CheckEquals(1, Query.Fields[0].AsInteger);
    Query.Close;
    Loaded.Clear;
    Repo.GetById(Person.Id, Loaded);
    CheckTrue(Loaded.ProfileImage = '');
  finally
    xProvider := OldProvider;
    ActiveUser.Free;
    ActiveUser := OldUser;
    CopyPerson.Free;
    Loaded.Free;
    Person.Free;
    Repo.Free;
    Query.Free;
    Transaction.Free;
    Connection.Free;
  end;
end;

initialization
  RegisterTest(TPeopleProfileImageTest);

end.
