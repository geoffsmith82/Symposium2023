unit udmEmbeddings;

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  FireDAC.DApt,
  FireDAC.Stan.Intf,
  FireDAC.Stan.Option,
  FireDAC.Stan.Error,
  FireDAC.Stan.Param,
  FireDAC.Stan.Def,
  FireDAC.Stan.Pool,
  FireDAC.Stan.Async,
  FireDAC.Phys.Intf,
  FireDAC.Phys,
  FireDAC.Phys.PG,
  FireDAC.Phys.PGDef,
  FireDAC.Phys.SQLite,
  FireDAC.Phys.SQLiteDef,
  FireDAC.Phys.SQLiteWrapper.Stat,
  FireDAC.Stan.ExprFuncs,
  FireDAC.UI.Intf,
  FireDAC.VCLUI.Wait,
  FireDAC.Comp.Client,
  FireDAC.ConsoleUI.Wait,
  Data.DB,
  uEmbeddings
  ;

type
  TdmEmbeddings = class(TDataModule)
    PgEmbeddingConnection: TFDConnection;
    PhysPgDriverLink: TFDPhysPgDriverLink;
    SQLiteEmbeddingConnection: TFDConnection;
    procedure DataModuleCreate(Sender: TObject);
  private
    procedure EnsureEmbeddingSchema(ADimension: Integer);
    function TableExists(const AName: string): Boolean;
    procedure ConnectPostgreSQL;
    { Private declarations }
  public
    { Public declarations }
    procedure LoadSQLiteExtension(FDConnection: TFDConnection; const ExtensionPath: string);
    procedure AddSegment(docID: Int64; segString: String; segmentEmbedding: TEmbedding);
    procedure AddDocumentPostgreSQL(embedding: TEmbeddings ; docString: TArray<string>; docFilename: String; docMetadata: TJSONObject);
    procedure AddSegmentPostgreSQL(docID: Int64; segString: String; segmentEmbedding: TEmbedding);
    procedure AddDocument(docFilename: String; docMetadata: TJSONObject; docString: TArray<string>; embeddings: TEmbeddings);

    // The closest sections first; fewer than inCount when fewer are stored.
    function LookupSections(embedding: TEmbedding; inCount: Integer): TArray<string>;
    function LookupSectionsPostgreSQL(embedding: TEmbedding; inCount: Integer): TArray<string>;
    // Folder holding the demo data: the nearest 'Data' folder at or above the
    // executable, or the executable's own folder when there is none.
    class function DataFolder: string; static;
  end;

var
  dmEmbeddings: TdmEmbeddings;

implementation

uses
  System.IOUtils,
  ApiKeyStore;

{%CLASSGROUP 'System.Classes.TPersistent'}

{$R *.dfm}

// '[0.12,-0.03,...]', which both sqlite-vec and pgvector accept. Always with a
// '.' decimal separator, whatever the locale.
function VectorText(const AEmbedding: TEmbedding): string;
var
  LBuilder: TStringBuilder;
  I: Integer;
begin
  LBuilder := TStringBuilder.Create;
  try
    LBuilder.Append('[');
    for I := 0 to High(AEmbedding) do
    begin
      if I > 0 then
        LBuilder.Append(',');
      LBuilder.Append(FloatToStr(AEmbedding[I], TFormatSettings.Invariant));
    end;
    LBuilder.Append(']');
    Result := LBuilder.ToString;
  finally
    LBuilder.Free;
  end;
end;

class function TdmEmbeddings.DataFolder: string;
var
  LFolder, LParent: string;
begin
  LFolder := TPath.GetDirectoryName(ParamStr(0));
  repeat
    Result := TPath.Combine(LFolder, 'Data');
    if TDirectory.Exists(Result) then
      Exit;
    LParent := TPath.GetDirectoryName(LFolder);
    if (LParent = '') or (LParent = LFolder) then
      Break;
    LFolder := LParent;
  until False;
  Result := TPath.GetDirectoryName(ParamStr(0));
end;

procedure TdmEmbeddings.LoadSQLiteExtension(FDConnection: TFDConnection; const ExtensionPath: string);
var
  Query: TFDQuery;
begin
  if not Assigned(FDConnection) or not FDConnection.Connected then
    raise Exception.Create('FDConnection must be assigned and connected.');

  Query := TFDQuery.Create(nil);
  try
    Query.Connection := FDConnection;
    Query.SQL.Text := Format('SELECT load_extension(''%s'')', [ExtensionPath]);
    Query.Open;
  finally
    FreeAndNil(Query);
  end;
end;


procedure TdmEmbeddings.AddDocument(docFilename: String; docMetadata: TJSONObject; docString: TArray<string>; embeddings: TEmbeddings);
var
  sql : string;
  query, qID : TFDQuery;
  I: Integer;
  docID : Int64;
begin
  // The sqlite-vec extension must already be loaded - see LoadSQLiteExtension.
  if Length(docString) = 0 then
    Exit;
  if Length(docString) <> Length(embeddings) then
    raise Exception.CreateFmt('%d sections but %d embeddings',
      [Length(docString), Length(embeddings)]);
  EnsureEmbeddingSchema(Length(embeddings[0]));

  // Insert document row (normal SQLite table)
  sql := 'INSERT INTO documents (documentName, "meta-data") VALUES (:docName, :meta);';
  // One transaction: all of the document or none of it, and far faster.
  SQLiteEmbeddingConnection.StartTransaction;
  query := TFDQuery.Create(nil);
  try
    try
      query.Connection := SQLiteEmbeddingConnection;
      query.SQL.Text := sql;
      query.ParamByName('docName').AsString := docFilename;
      query.ParamByName('meta').AsString := docMetadata.ToJSON;
      query.ExecSQL;

      // Retrieve the new document id
      qID := TFDQuery.Create(nil);
      try
        qID.Connection := SQLiteEmbeddingConnection;
        qID.SQL.Text := 'SELECT last_insert_rowid() AS id;';
        qID.Open;
        docID := qID.FieldByName('id').AsLargeInt;
      finally
        qID.Free;
      end;

      // Insert all segments into the vec0 virtual table
      for I := 0 to High(docString) do
        AddSegment(docID, docString[I], embeddings[I]);

      SQLiteEmbeddingConnection.Commit;
    except
      SQLiteEmbeddingConnection.Rollback;
      raise;
    end;
  finally
    query.Free;
  end;
end;

procedure TdmEmbeddings.AddDocumentPostgreSQL(embedding: TEmbeddings; docString: TArray<string>; docFilename: String; docMetadata: TJSONObject);
var
  sql : string;
  query : TFDQuery;
  I: Integer;
  docID : Int64;
begin
  sql := 'INSERT INTO documents (documentName, "meta-data") VALUES (:docName, :meta);';
  query := TFDQuery.Create(nil);
  try
    ConnectPostgreSQL;
    query.Connection := PgEmbeddingConnection;
    query.SQL.Text := sql;
    query.ParamByName('docName').AsString := docFilename;
    query.ParamByName('meta').AsString := docMetadata.ToJSON;
   // query.ExecSQL;
    docID := 1;
    for I := 0 to High(docString) do
    begin
      AddSegmentPostgreSQL(docID, docString[i], embedding[i]);
    end;
  finally
    FreeAndNil(query);
  end;
end;

procedure TdmEmbeddings.AddSegment(docID: Int64; segString: String; segmentEmbedding: TEmbedding);
var
  query : TFDQuery;
begin
  query := TFDQuery.Create(nil);
  try
    query.Connection := SQLiteEmbeddingConnection;
    // vec_f32 converts the JSON text to sqlite-vec's packed float32 format
    query.SQL.Text := 'INSERT INTO "document-segment" (doc_id, text, embedding) ' +
                      'VALUES (:docID, :text, vec_f32(:embedding));';
    query.ParamByName('docID').AsLargeInt := docID;
    // Memo parameters: a string parameter is limited to 32767 characters, and
    // the text of a large vector can be longer than that.
    query.ParamByName('text').AsWideMemo := segString;
    query.ParamByName('embedding').AsWideMemo := VectorText(segmentEmbedding);
    query.ExecSQL;
  finally
    query.Free;
  end;
end;


function TdmEmbeddings.TableExists(const AName: string): Boolean;
var
  query: TFDQuery;
begin
  query := TFDQuery.Create(nil);
  try
    query.Connection := SQLiteEmbeddingConnection;
    // Works for tables and virtual tables
    query.SQL.Text := 'SELECT 1 FROM sqlite_master WHERE name = :n LIMIT 1;';
    query.ParamByName('n').AsString := AName;
    query.Open;
    Result := not query.Eof;
  finally
    query.Free;
  end;
end;

procedure TdmEmbeddings.EnsureEmbeddingSchema(ADimension: Integer);
begin
  if not TableExists('documents') then
  begin
    SQLiteEmbeddingConnection.ExecSQL(
      'CREATE TABLE documents (' +
      '  id INTEGER PRIMARY KEY AUTOINCREMENT,' +
      '  documentName TEXT NOT NULL,' +
      '  "meta-data" TEXT,' +
      '  created_at TEXT DEFAULT CURRENT_TIMESTAMP' +
      ');');
    SQLiteEmbeddingConnection.ExecSQL(
      'CREATE INDEX idx_documents_name ON documents(documentName);');
  end;

  // sqlite-vec virtual table for the segments: one vector column plus
  // auxiliary columns (prefix '+'), which are stored but not searchable.
  // SQLite cannot index a virtual table, so there is no index on doc_id.
  if not TableExists('document-segment') then
    SQLiteEmbeddingConnection.ExecSQL(
      Format('CREATE VIRTUAL TABLE "document-segment" USING vec0(' +
             '  embedding FLOAT[%d],' +
             '  +doc_id INTEGER,' + // vec0 does not accept quoted column names
             '  +text TEXT' +
             ');', [ADimension]));
end;

// The password comes from the encrypted key store, never from the DFM.
procedure TdmEmbeddings.ConnectPostgreSQL;
begin
  if PgEmbeddingConnection.Connected then
    Exit;
  PgEmbeddingConnection.Params.Password :=
    TApiKeyStore.GetInstance.LoadApiKey('Embeddings_PG_Password');
  PgEmbeddingConnection.Connected := True;
end;

procedure TdmEmbeddings.AddSegmentPostgreSQL(docID: Int64; segString: String; segmentEmbedding: TEmbedding);
var
  sql : string;
  embeddingVector : string;
  query : TFDQuery;
begin
  embeddingVector := VectorText(segmentEmbedding);

  sql := 'INSERT INTO "document-segment" ("doc-id", text, embedding) VALUES (:docID, :text, cast(:embedding as VECTOR));';

  query := TFDQuery.Create(nil);
  try
    query.Connection := PgEmbeddingConnection;
    query.SQL.Text := sql;
    query.ParamByName('docID').AsLargeInt := docID;
    query.ParamByName('text').AsString := segString;
    query.ParamByName('embedding').Size := 40000;
    query.ParamByName('embedding').AsString := embeddingVector;
    query.ExecSQL;
  finally
    FreeAndNil(query);
  end;
end;

procedure TdmEmbeddings.DataModuleCreate(Sender: TObject);
begin
  // PostgreSQL connects on first use; see ConnectPostgreSQL
  SQLiteEmbeddingConnection.Params.Database := TPath.Combine(DataFolder, 'embeddings.sqlite');
  SQLiteEmbeddingConnection.Connected := True;
end;

function TdmEmbeddings.LookupSections(embedding: TEmbedding; inCount: Integer): TArray<string>;
var
  query : TFDQuery;
begin
  Result := nil;
  if not TableExists('document-segment') then
    Exit; // nothing has been stored yet
  query := TFDQuery.Create(nil);
  try
    query.Connection := SQLiteEmbeddingConnection;
    // "::NTEXT" tells FireDAC the column type; as a plain string it would be
    // limited to 32767 characters.
    query.SQL.Text := 'SELECT text AS "text::NTEXT", distance FROM "document-segment" ' +
                      'WHERE embedding MATCH vec_f32(:embed) AND k = :count ORDER BY distance;';
    query.ParamByName('embed').AsWideMemo := VectorText(embedding);
    query.ParamByName('count').AsInteger := inCount;
    query.Open;
    while not query.Eof do
    begin
      Result := Result + [query.FieldByName('text').AsString];
      query.Next;
    end;
  finally
    query.Free;
  end;
end;

function TdmEmbeddings.LookupSectionsPostgreSQL(embedding: TEmbedding; inCount: Integer): TArray<string>;
var
  query : TFDQuery;
begin
  Result := nil;
  ConnectPostgreSQL;
  query := TFDQuery.Create(nil);
  try
    query.Connection := PgEmbeddingConnection;
    query.SQL.Text := 'SELECT *, embedding <-> CAST(:embed as VECTOR) as Distance FROM "document-segment" ORDER BY Distance LIMIT :count;';
    query.ParamByName('count').AsInteger := inCount;
    query.ParamByName('embed').Size := 30000;
    query.ParamByName('embed').AsString := VectorText(embedding);
    query.Open;
    while not query.Eof do
    begin
      Result := Result + [query.FieldByName('text').AsString];
      query.Next;
    end;
  finally
    query.Free;
  end;
end;

end.
