module Delimited.Specs.TableSpec

open System.IO
open System.Text
open System.Threading

open FSharp.Control
open NUnit.Framework
open Swensen.Unquote

open Delimited

[<Test>]
let ``tests run against the intended library build`` () =
  let framework =
    typeof<Source>.Assembly.GetCustomAttributes(typeof<System.Runtime.Versioning.TargetFrameworkAttribute>, false)
    |> Array.exactlyOne
    :?> System.Runtime.Versioning.TargetFrameworkAttribute

#if LIBRARY_NETSTANDARD
  test <@ framework.FrameworkName = ".NETStandard,Version=v2.1" @>
#else
  test <@ framework.FrameworkName = ".NETCoreApp,Version=v6.0" @>
#endif

type Note = { Id: int; Text: string }

let noteCodec: RowCodec<Note> =
  codec {
    let! id = Codec.field "id" Codec.int _.Id
    and! text = Codec.field "text" Codec.string _.Text
    return { Id = id; Text = text }
  }

let tricky =
  [
    { Id = 1; Text = "plain" }
    { Id = 2; Text = "has, comma | pipe\ttab" }
    { Id = 3; Text = "has \"quotes\"" }
    { Id = 4; Text = "multi\nline" }
    { Id = 5; Text = "" }
  ]

let readOrFailList source =
  (Table.readOrFailAsync noteCodec.Decode source |> TaskSeq.toListAsync).Result

let readOrFailListWithOptions options source =
  (Table.readOrFailAsyncWithOptions options noteCodec.Decode source
   |> TaskSeq.toListAsync)
    .Result

[<Test>]
let ``writeString then read round-trips quoting`` () =
  let text = Table.writeString noteCodec.Encode tricky
  test <@ readOrFailList (Source.Text text) = tricky @>

[<TestCase('|')>]
[<TestCase('\t')>]
[<TestCase(';')>]
let ``custom delimiter round-trips`` (delimiter: char) =
  let options = TableOptions.withDelimiter delimiter TableOptions.defaults
  let text = Table.writeStringWithOptions options noteCodec.Encode tricky
  test <@ text.StartsWith $"id%c{delimiter}text" @>
  test <@ readOrFailListWithOptions options (Source.Text text) = tricky @>

[<Test>]
let ``auto-detects the delimiter when reading`` () =
  test
    <@
      readOrFailListWithOptions
        (TableOptions.withAutoDetectDelimiter TableOptions.defaults)
        (Source.Text "id|text\n1|a\n2|b\n")
        =
        [ { Id = 1; Text = "a" }; { Id = 2; Text = "b" } ]
    @>

let lineEndings = [ Lf, "\n"; CrLf, "\r\n"; Cr, "\r" ]

[<Test>]
let ``writes LF line endings by default`` () =
  let text = Table.writeString noteCodec.Encode [ { Id = 1; Text = "a" } ]
  test <@ text = "id,text\n1,a\n" @>

[<Test>]
let ``writes the chosen line ending`` () =
  for lineEnding, newLine in lineEndings do
    let options = TableOptions.withLineEnding lineEnding TableOptions.defaults
    let text = Table.writeStringWithOptions options noteCodec.Encode [ { Id = 1; Text = "a" } ]
    test <@ text = $"id,text%s{newLine}1,a%s{newLine}" @>

[<Test>]
let ``every line ending round-trips`` () =
  for lineEnding, _ in lineEndings do
    let options = TableOptions.withLineEnding lineEnding TableOptions.defaults
    let text = Table.writeStringWithOptions options noteCodec.Encode tricky
    test <@ readOrFailListWithOptions options (Source.Text text) = tricky @>

[<Test>]
let ``ConfigureWriter can still override the line ending`` () =
  let crLf = TableOptions.withLineEnding CrLf TableOptions.defaults
  let options = { crLf with ConfigureWriter = fun o -> o.NewLine <- "\n" }

  let text = Table.writeStringWithOptions options noteCodec.Encode [ { Id = 1; Text = "a" } ]
  test <@ text = "id,text\n1,a\n" @>

[<Test>]
let ``reads a caller's stream as IAsyncEnumerable and leaves it open`` () =
  use stream = new MemoryStream(Encoding.UTF8.GetBytes "id,text\n1,a\n2,b\n")

  let e =
    (Table.readOrFailAsync noteCodec.Decode (Source.Stream stream)).GetAsyncEnumerator(CancellationToken.None)

  let rec drain acc =
    if e.MoveNextAsync().AsTask().Result then
      drain (e.Current :: acc)
    else
      List.rev acc

  let actual = drain []
  e.DisposeAsync().AsTask().Wait()
  test <@ actual = [ { Id = 1; Text = "a" }; { Id = 2; Text = "b" } ] @>
  test <@ stream.CanRead @>

[<Test>]
let ``read returns decode errors per row`` () =
  let actual =
    Table.read noteCodec.Decode (Source.Text "id,text\n1,a\nx,b\n") |> List.ofSeq

  test <@ actual.Length = 2 @>
  test <@ actual[0] = Ok { Id = 1; Text = "a" } @>
  test <@ actual[1] |> Result.mapError (List.map _.Row) = Error [ 2L ] @>

[<Test>]
let ``readOrFailAsync throws on a bad row`` () =
  let ex =
    Assert.Throws<System.AggregateException>(fun () -> readOrFailList (Source.Text "id,text\nx,a\n") |> ignore)

  test <@ (ex.InnerException :? DecodeException) @>

let mixedRows = Source.Text "id,text\n1,a\nx,b\n3,c\ny,d\n"

[<Test>]
let ``readAll returns every row when all decode`` () =
  test
    <@
      Table.readAll noteCodec.Decode (Source.Text "id,text\n1,a\n2,b\n") =
        ([ { Id = 1; Text = "a" }; { Id = 2; Text = "b" } ], [])
    @>

[<Test>]
let ``readAll returns the passing rows and the errors from every failing row in order`` () =
  let values, errors = Table.readAll noteCodec.Decode mixedRows
  test <@ values = [ { Id = 1; Text = "a" }; { Id = 3; Text = "c" } ] @>
  test <@ errors |> List.map _.Row = [ 2L; 4L ] @>

let withMissingColumn: RowDecoder<Note * int> =
  decoder {
    let! note = noteCodec.Decode
    and! extra = Decode.field "missing" Decode.int
    return note, extra
  }

[<Test>]
let ``a row failing only on the headers is the last one read`` () =
  let notFound = [ { Row = 1L; Problem = ColumnNotFound "missing" } ]
  let source = Source.Text "id,text\n1,a\n2,b\n3,c\n"

  test <@ Table.readAll withMissingColumn source = ([], notFound) @>
  test <@ (Table.readAllAsync withMissingColumn source CancellationToken.None).Result = ([], notFound) @>

  let lines = [ [ "id"; "text" ]; [ "1"; "a" ]; [ "2"; "b" ] ] |> Seq.map Seq.ofList
  test <@ Table.decodeRows withMissingColumn lines |> List.ofSeq = [ Error notFound ] @>

[<Test>]
let ``a row failing on the headers and a value keeps the read going`` () =
  let bothFail = Table.readAll withMissingColumn (Source.Text "id,text\nx,a\nx,b\n")
  let errorRows = snd bothFail |> List.map _.Row |> List.distinct
  test <@ errorRows = [ 1L; 2L ] @>

let silentFailure: RowDecoder<Note> = fun _ -> Error []

[<Test>]
let ``decodeRows reports a row whose decoder fails with no errors`` () =
  let rowsOf options rows =
    Table.decodeRowsWithOptions options silentFailure rows
    |> Seq.map (Result.mapError (List.map _.Row))
    |> List.ofSeq

  let fields = [ [ "1"; "a" ]; [ "2"; "b" ] ] |> List.map Seq.ofList
  let withHeaders = Seq.ofList (Seq.ofList [ "id"; "text" ] :: fields)
  let noHeaders = { TableOptions.defaults with HasHeaders = false }

  test <@ rowsOf TableOptions.defaults withHeaders = [ Error [ 1L ]; Error [ 2L ] ] @>
  test <@ rowsOf noHeaders (Seq.ofList fields) = [ Error [ 1L ]; Error [ 2L ] ] @>

[<Test>]
let ``readAll reports a row whose decoder fails with no errors`` () =
  let values, errors = Table.readAll silentFailure mixedRows
  test <@ values = [] @>
  test <@ errors |> List.map _.Row = [ 1L; 2L; 3L; 4L ] @>

[<Test>]
let ``readAllAsync reports a row whose decoder fails with no errors`` () =
  let values, errors =
    (Table.readAllAsync silentFailure mixedRows CancellationToken.None).Result

  test <@ values = [] @>
  test <@ errors |> List.map _.Row = [ 1L; 2L; 3L; 4L ] @>

[<Test>]
let ``readOrFail gives a message when the decoder fails with no errors`` () =
  let ex =
    Assert.Throws<DecodeException>(fun () -> Table.readOrFail silentFailure mixedRows |> Seq.iter ignore)

  test <@ ex.Message <> "" @>

[<Test>]
let ``readAll of an empty table is empty`` () =
  test <@ Table.readAll noteCodec.Decode (Source.Text "id,text\n") = ([], []) @>

[<Test>]
let ``readAllAsync returns every row when all decode`` () =
  let actual =
    (Table.readAllAsync noteCodec.Decode (Source.Text "id,text\n1,a\n2,b\n") CancellationToken.None).Result

  test <@ actual = ([ { Id = 1; Text = "a" }; { Id = 2; Text = "b" } ], []) @>

[<Test>]
let ``readAllAsync returns the passing rows and the errors from every failing row in order`` () =
  let values, errors =
    (Table.readAllAsync noteCodec.Decode mixedRows CancellationToken.None).Result

  test <@ values = [ { Id = 1; Text = "a" }; { Id = 3; Text = "c" } ] @>
  test <@ errors |> List.map _.Row = [ 2L; 4L ] @>

[<Test>]
let ``writeAsync streams a taskSeq to a file`` () =
  let path = Path.GetTempFileName()

  try
    let source = taskSeq { for n in tricky -> n }
    (Table.writeAsync noteCodec.Encode (Sink.File path) source CancellationToken.None).Wait()
    test <@ readOrFailList (Source.File path) = tricky @>
  finally
    File.Delete path

[<Test>]
let ``writing to a caller's stream leaves it open`` () =
  use stream = new MemoryStream()

  Table.write noteCodec.Encode (Sink.Stream stream) [ { Id = 1; Text = "a" } ]
  |> ignore

  test <@ stream.CanWrite @>
  stream.Position <- 0L
  test <@ readOrFailList (Source.Stream stream) = [ { Id = 1; Text = "a" } ] @>

[<Test>]
let ``reads a caller's reader and leaves it open`` () =
  use reader = new StringReader("id,text\n1,a\n")

  let actual = Table.readOrFail noteCodec.Decode (Source.Reader reader) |> List.ofSeq

  test <@ actual = [ { Id = 1; Text = "a" } ] @>
  // A DISPOSED StringReader THROWS HERE INSTEAD OF RETURNING -1.
  test <@ reader.Peek() = -1 @>

[<Test>]
let ``writing to a caller's writer leaves it open`` () =
  use w = new StringWriter()

  Table.write noteCodec.Encode (Sink.Writer w) [ { Id = 1; Text = "a" } ]
  |> ignore

  w.Write "more"
  test <@ w.ToString().EndsWith "more" @>

[<Test>]
let ``dynamic rows round-trip through files`` () =
  let headers = [ "x"; "y" ]

  let text = Table.writeString (Encode.fields headers) [ [| "1"; "2" |]; [| "3" |] ]

  let actual =
    (Table.readAsync Decode.fields (Source.Text text) |> TaskSeq.toListAsync).Result

  test <@ actual = [ Ok [| "1"; "2" |]; Ok [| "3"; "" |] ] @>

let noteTable () =
  let table = new System.Data.DataTable()
  table.Columns.Add("id", typeof<int>) |> ignore
  table.Columns.Add("text", typeof<string>) |> ignore
  tricky |> List.iter (fun n -> table.Rows.Add(n.Id, n.Text) |> ignore)
  table

[<Test>]
let ``writeDataReader round-trips a DbDataReader`` () =
  use table = noteTable ()
  use w = new StringWriter()

  Table.writeDataReader (Sink.Writer w) (table.CreateDataReader()) |> ignore

  test <@ readOrFailList (Source.Text(string w)) = tricky @>

[<Test>]
let ``writeDataReaderAsync round-trips a DbDataReader`` () =
  use table = noteTable ()
  use w = new StringWriter()

  (Table.writeDataReaderAsync (Sink.Writer w) (table.CreateDataReader()) CancellationToken.None).Wait()

  test <@ readOrFailList (Source.Text(string w)) = tricky @>

[<Test>]
let ``withReaderAsync exposes Sylvan`` () =
  let count =
    (Table.withReaderAsync (Source.Text "a,b,c\n1,2,3\n") CancellationToken.None (fun r ->
      System.Threading.Tasks.Task.FromResult r.FieldCount))
      .Result

  test <@ count = 3 @>

let withFile (contents: string option) (f: string -> 'a) : 'a =
  let path = Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())
  contents |> Option.iter (fun c -> File.WriteAllText(path, c))

  try
    f path
  finally
    File.Delete path

let appendProblem (f: unit -> 'a) : AppendProblem option =
  try
    f () |> ignore
    None
  with :? AppendException as e ->
    Some e.Problem

let appendNotes path notes =
  Table.write noteCodec.Encode (Sink.Append path) notes |> ignore

[<Test>]
let ``appending to a missing file writes it whole`` () =
  withFile None (fun path ->
    appendNotes path [ { Id = 1; Text = "a" } ]
    test <@ File.ReadAllText path = "id,text\n1,a\n" @>)

[<Test>]
let ``appending to an empty file writes it whole`` () =
  withFile (Some "") (fun path ->
    appendNotes path [ { Id = 1; Text = "a" } ]
    test <@ File.ReadAllText path = "id,text\n1,a\n" @>)

[<Test>]
let ``appending follows the file's column order and doesn't repeat the header`` () =
  withFile (Some "text,id\na,1\n") (fun path ->
    appendNotes path [ { Id = 2; Text = "b" } ]
    test <@ File.ReadAllText path = "text,id\na,1\nb,2\n" @>)

[<Test>]
let ``appending starts a new line when the file doesn't end with one`` () =
  withFile (Some "id,text\n1,a") (fun path ->
    appendNotes path [ { Id = 2; Text = "b" } ]
    test <@ File.ReadAllText path = "id,text\n1,a\n2,b\n" @>)

[<Test>]
let ``appending uses the chosen line ending, including before the first appended row`` () =
  for lineEnding, newLine in lineEndings do
    withFile (Some $"id,text%s{newLine}1,a") (fun path ->
      Table.writeWithOptions
        (TableOptions.withLineEnding lineEnding TableOptions.defaults)
        noteCodec.Encode
        (Sink.Append path)
        [ { Id = 2; Text = "b" } ]
      |> ignore

      test <@ File.ReadAllText path = $"id,text%s{newLine}1,a%s{newLine}2,b%s{newLine}" @>)

[<Test>]
let ``appended rows round-trip with quoting`` () =
  withFile None (fun path ->
    appendNotes path (List.take 2 tricky)
    appendNotes path (List.skip 2 tricky)
    test <@ readOrFailList (Source.File path) = tricky @>)

[<Test>]
let ``appending matches headers with the options' comparer`` () =
  withFile (Some "TEXT,ID\na,1\n") (fun path ->
    Table.writeWithOptions
      (TableOptions.withCaseInsensitiveHeaders TableOptions.defaults)
      noteCodec.Encode
      (Sink.Append path)
      [ { Id = 2; Text = "b" } ]
    |> ignore

    test <@ File.ReadAllText path = "TEXT,ID\na,1\nb,2\n" @>)

[<Test>]
let ``appending a repeated header fills its columns in order`` () =
  let encoder: RowEncoder<int * int> =
    Encode.columns
      [
        Encode.field "x" Encode.int fst
        Encode.field "y" Encode.int (fun _ -> 0)
        Encode.field "x" Encode.int snd
      ]

  withFile (Some "y,x,x\n") (fun path ->
    Table.write encoder (Sink.Append path) [ 1, 2 ] |> ignore
    test <@ File.ReadAllText path = "y,x,x\n0,1,2\n" @>)

[<Test>]
let ``appending with mismatched headers throws`` () =
  withFile (Some "id,note\n1,a\n") (fun path ->
    let problem = appendProblem (fun () -> appendNotes path [ { Id = 2; Text = "b" } ])
    test <@ problem = Some(HeaderMismatch([ "id"; "note" ], [ "id"; "text" ])) @>
    test <@ File.ReadAllText path = "id,note\n1,a\n" @>)

[<Test>]
let ``appending to a file with an extra column throws`` () =
  withFile (Some "id,text,extra\n") (fun path ->
    let problem = appendProblem (fun () -> appendNotes path [ { Id = 2; Text = "b" } ])
    test <@ problem = Some(HeaderMismatch([ "id"; "text"; "extra" ], [ "id"; "text" ])) @>)

[<Test>]
let ``appending with AutoDetect throws even for a missing file`` () =
  withFile None (fun path ->
    let options = TableOptions.withAutoDetectDelimiter TableOptions.defaults

    let problem =
      appendProblem (fun () ->
        Table.writeWithOptions options noteCodec.Encode (Sink.Append path) [ { Id = 1; Text = "a" } ])

    test <@ problem = Some AutoDetectDelimiter @>
    test <@ not (File.Exists path) @>)

[<Test>]
let ``appending to a file whose header can't be parsed throws`` () =
  withFile (Some "\"id\"x,text\n") (fun path ->
    let problem = appendProblem (fun () -> appendNotes path [ { Id = 2; Text = "b" } ])

    test
      <@
        problem
        |> Option.exists (function
          | UnreadableHeader _ -> true
          | _ -> false)
      @>)

[<Test>]
let ``appending without headers writes rows as encoded`` () =
  withFile (Some "1,a\n") (fun path ->
    Table.writeWithOptions
      (TableOptions.withoutHeaders TableOptions.defaults)
      noteCodec.Encode
      (Sink.Append path)
      [ { Id = 2; Text = "b" } ]
    |> ignore

    test <@ File.ReadAllText path = "1,a\n2,b\n" @>)

[<Test>]
let ``writeAsync appends in the file's column order`` () =
  withFile (Some "text,id\na,1\n") (fun path ->
    (Table.writeAsync
      noteCodec.Encode
      (Sink.Append path)
      (TaskSeq.singleton { Id = 2; Text = "b" })
      CancellationToken.None)
      .Wait()

    test <@ File.ReadAllText path = "text,id\na,1\nb,2\n" @>)

[<Test>]
let ``writeDataReader appends in the file's column order`` () =
  use table = noteTable ()

  withFile (Some "text,id\n") (fun path ->
    Table.writeDataReader (Sink.Append path) (table.CreateDataReader()) |> ignore
    test <@ readOrFailList (Source.File path) = tricky @>)

[<Test>]
let ``writeDataReaderAsync appends in the file's column order`` () =
  use table = noteTable ()

  withFile (Some "text,id\n") (fun path ->
    (Table.writeDataReaderAsync (Sink.Append path) (table.CreateDataReader()) CancellationToken.None).Wait()
    test <@ readOrFailList (Source.File path) = tricky @>)
