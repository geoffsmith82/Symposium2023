object dmEmbeddings: TdmEmbeddings
  OnCreate = DataModuleCreate
  Height = 723
  Width = 809
  PixelsPerInch = 240
  object PgEmbeddingConnection: TFDConnection
    Params.Strings = (
      'Server=172.20.74.30'
      'Database=embeddings'
      'User_Name=geoff'
      'CharacterSet=UTF8'
      'DriverID=PG')
    LoginPrompt = False
    Left = 192
    Top = 40
  end
  object PhysPgDriverLink: TFDPhysPgDriverLink
    VendorLib = 'C:\Program Files\PostgreSQL\psqlODBC\bin\libpq.dll'
    Left = 120
    Top = 260
  end
  object SQLiteEmbeddingConnection: TFDConnection
    Params.Strings = (
      
        'Database=C:\Programming\ADUG\Symposium2023\Data\embeddings.sqlit' +
        'e'
      'Extensions=True'
      'DriverID=SQLite')
    LoginPrompt = False
    Left = 472
    Top = 248
  end
end
