namespace Delimited

open System
open System.Collections.Generic
open System.Data.Common
open System.IO
open System.Text
open System.Threading
open System.Threading.Tasks

open FSharp.Control
open Sylvan.Data
open Sylvan.Data.Csv

/// Where to read from. A Stream or TextReader you pass in stays open; you own it.
[<RequireQualifiedAccess>]
type Source =
  | File of path: string
  | Stream of Stream
  | Reader of TextReader
  | Text of string

/// Where to write to. A Stream or TextWriter you pass in stays open; you own it.
[<RequireQualifiedAccess>]
type Sink =
  | File of path: string
  /// Adds rows to the end of the file, in the order of its header row. A missing or empty file is written whole.
  | Append of path: string
  | Stream of Stream
  | Writer of TextWriter

type AppendProblem =
  /// Appended rows must use the file's delimiter, and AutoDetect doesn't say which one that is.
  | AutoDetectDelimiter
  | UnreadableHeader of message: string
  /// The file's columns and the written columns aren't the same set of headers.
  | HeaderMismatch of fileHeaders: string list * writtenHeaders: string list

module AppendProblem =
  let describe (problem: AppendProblem) : string =
    let quoted headers =
      headers |> List.map (fun h -> $"\"%s{h}\"") |> String.concat ", "

    match problem with
    | AutoDetectDelimiter -> "appending needs a specific delimiter, not AutoDetect"
    | UnreadableHeader message -> $"the header row couldn't be read: %s{message}"
    | HeaderMismatch(fileHeaders, writtenHeaders) ->
      $"the file's columns [%s{quoted fileHeaders}] don't match the written columns [%s{quoted writtenHeaders}]"

type AppendException(path: string, problem: AppendProblem) =
  inherit Exception($"Can't append to \"%s{path}\": %s{AppendProblem.describe problem}")
  member _.Path = path
  member _.Problem = problem

/// Disposing flushes but never closes the inner writer.
type internal KeepOpenWriter(inner: TextWriter) =
  inherit TextWriter(inner.FormatProvider)
  override _.Encoding = inner.Encoding

  override _.NewLine
    with get () = inner.NewLine
    and set v = inner.NewLine <- v

  override _.Write(c: char) = inner.Write c
  override _.Write(buffer: char[], index: int, count: int) = inner.Write(buffer, index, count)
  override _.Write(s: string) = inner.Write s
  override _.WriteAsync(buffer: char[], index: int, count: int) = inner.WriteAsync(buffer, index, count)
  override _.WriteAsync(buffer: ReadOnlyMemory<char>, ct: CancellationToken) = inner.WriteAsync(buffer, ct)
  override _.Flush() = inner.Flush()
  override _.FlushAsync() = inner.FlushAsync()
  override _.Dispose(_: bool) = inner.Flush()

module Table =
  let private noop =
    { new IDisposable with
        member _.Dispose() = ()
    }

  /// The reader, plus what to dispose when done (a no-op for caller-owned readers).
  let private openReader (source: Source) : struct (TextReader * IDisposable) =
    match source with
    | Source.File path ->
      let r = new StreamReader(path)
      struct (r, r)
    | Source.Stream s ->
      let r = new StreamReader(s, Encoding.UTF8, true, 4096, true)
      struct (r, r)
    | Source.Reader r -> struct (r, noop)
    | Source.Text text ->
      let r = new StringReader(text)
      struct (r, r)

  let private endsWithLineBreak (stream: Stream) =
    stream.Seek(-1L, SeekOrigin.End) |> ignore
    let last = stream.ReadByte()
    last = int '\n' || last = int '\r'

  let private openWriter (options: TableOptions) (sink: Sink) : struct (TextWriter * IDisposable) =
    match sink with
    | Sink.File path ->
      let w = new StreamWriter(path)
      struct (w, w)
    | Sink.Append path ->
      let stream = new FileStream(path, FileMode.OpenOrCreate, FileAccess.ReadWrite)
      let needsLineBreak = stream.Length > 0L && not (endsWithLineBreak stream)
      stream.Seek(0L, SeekOrigin.End) |> ignore
      // NO BOM: IT WOULD LAND MID-FILE.
      let w = new StreamWriter(stream, UTF8Encoding false)

      if needsLineBreak then
        w.Write (TableOptions.toWriterOptions options).NewLine

      struct (w, w)
    | Sink.Stream s ->
      let w = new StreamWriter(s, UTF8Encoding false, 4096, true)
      struct (w, w)
    | Sink.Writer w -> struct (w, noop)

  let private headersOf (options: TableOptions) (csv: CsvDataReader) =
    if options.HasHeaders then
      Some(Array.init csv.FieldCount csv.GetName)
    else
      None

  let private rowOf (options: TableOptions) (number: int64) headers ordinals (csv: CsvDataReader) : Row =
    {
      Number = number
      Headers = headers
      HeaderComparer = options.HeaderComparer
      Ordinals = ordinals
      FieldCount = csv.RowFieldCount
      GetString = csv.GetString
    }

  // RowDecoder IS A PLAIN FUNCTION, SO NOTHING STOPS ONE RETURNING Error []; WITHOUT THIS THE ROW WOULD VANISH.
  let private decodeRow (decoder: RowDecoder<'a>) (row: Row) : Result<'a, DecodeError list> =
    match decoder row with
    | Error [] ->
      Error
        [
          {
            Row = row.Number
            Problem = RowFailed "The decoder failed without reporting an error"
          }
        ]
    | result -> result

  let private isHeaderProblem =
    function
    | ColumnNotFound _
    | NoHeaderRow
    | AmbiguousHeader _
    | OccurrenceNotFound _ -> true
    | MissingField _
    | InvalidValue _
    | RowFailed _ -> false

  // "ALL", NOT "ANY": Decode.Row.either (field "new") (field "old") REPORTS "old" AS NOT FOUND ON ROWS WHERE "new"
  // IS MERELY INVALID.
  let private endsRead (result: Result<'a, DecodeError list>) =
    match result with
    | Error errors -> errors |> List.forall (fun e -> isHeaderProblem e.Problem)
    | Ok _ -> false

  /// A row failing only on the headers means every later row would fail the same way, so it's the last one read.
  let private untilHeaderProblem (results: Result<'a, DecodeError list> seq) =
    seq {
      use e = results.GetEnumerator()
      let more = ref true

      while more.Value && e.MoveNext() do
        yield e.Current
        more.Value <- not (endsRead e.Current)
    }

  let private orFail (result: Result<'a, DecodeError list>) : 'a =
    match result with
    | Ok v -> v
    | Error errors -> raise (DecodeException errors)

  // TASKSEQ DOESN'T EXPOSE THE ENUMERATOR'S TOKEN TO ITS BODY, SO ONLY TASK-RETURNING CALLERS CAN PASS ONE.
  let private readRows
    (options: TableOptions)
    (decoder: RowDecoder<'a>)
    (source: Source)
    (cancellationToken: CancellationToken)
    : TaskSeq<Result<'a, DecodeError list>> =
    taskSeq {
      let struct (textReader, owner) = openReader source
      use _ = owner

      let! csv =
        CsvDataReader.CreateAsync(textReader, TableOptions.toReaderOptions options, cancellationToken)

      use _ = csv
      let headers = headersOf options csv
      let ordinals = Row.ordinalsOf options.HeaderComparer headers
      let mutable number = 0L
      let mutable more = true

      while more do
        let! hasRow = csv.ReadAsync cancellationToken

        if hasRow then
          number <- number + 1L
          let result = decodeRow decoder (rowOf options number headers ordinals csv)
          yield result
          more <- not (endsRead result)
        else
          more <- false
    }

  /// Streams decoded rows. The source is opened when enumeration starts and closed when it ends.
  /// A row that fails only because of the headers (a column missing, repeated, or unnamed) is the last one read.
  let readAsyncWithOptions (options: TableOptions) (decoder: RowDecoder<'a>) (source: Source) =
    readRows options decoder source CancellationToken.None

  /// `readAsyncWithOptions` with `TableOptions.defaults`.
  let readAsync (decoder: RowDecoder<'a>) (source: Source) =
    readAsyncWithOptions TableOptions.defaults decoder source

  /// Like `readAsync`, but throws a DecodeException at the first row that fails.
  let readOrFailAsyncWithOptions (options: TableOptions) (decoder: RowDecoder<'a>) (source: Source) : TaskSeq<'a> =
    readAsyncWithOptions options decoder source |> TaskSeq.map orFail

  /// `readOrFailAsyncWithOptions` with `TableOptions.defaults`.
  let readOrFailAsync (decoder: RowDecoder<'a>) (source: Source) =
    readOrFailAsyncWithOptions TableOptions.defaults decoder source

  /// The synchronous version of `readAsync`.
  let readWithOptions
    (options: TableOptions)
    (decoder: RowDecoder<'a>)
    (source: Source)
    : Result<'a, DecodeError list> seq =
    seq {
      let struct (textReader, owner) = openReader source
      use _ = owner
      use csv = CsvDataReader.Create(textReader, TableOptions.toReaderOptions options)
      let headers = headersOf options csv
      let ordinals = Row.ordinalsOf options.HeaderComparer headers

      yield!
        Seq.unfold (fun i -> Some(i, i + 1L)) 1L
        |> Seq.takeWhile (fun _ -> csv.Read())
        |> Seq.map (fun number -> decodeRow decoder (rowOf options number headers ordinals csv))
        |> untilHeaderProblem
    }

  /// `readWithOptions` with `TableOptions.defaults`.
  let read (decoder: RowDecoder<'a>) (source: Source) =
    readWithOptions TableOptions.defaults decoder source

  /// Like `read`, but throws a DecodeException at the first row that fails.
  let readOrFailWithOptions (options: TableOptions) (decoder: RowDecoder<'a>) (source: Source) : 'a seq =
    readWithOptions options decoder source |> Seq.map orFail

  /// `readOrFailWithOptions` with `TableOptions.defaults`.
  let readOrFail (decoder: RowDecoder<'a>) (source: Source) =
    readOrFailWithOptions TableOptions.defaults decoder source

  /// Reads every row eagerly, giving the values of the rows that decode and the errors from those that don't.
  let readAllAsyncWithOptions
    (options: TableOptions)
    (decoder: RowDecoder<'a>)
    (source: Source)
    (cancellationToken: CancellationToken)
    : Task<'a list * DecodeError list> =
    task {
      let! state =
        readRows options decoder source cancellationToken
        |> TaskSeq.fold Results.collect ([], [])

      return Results.finish state
    }

  /// `readAllAsyncWithOptions` with `TableOptions.defaults`.
  let readAllAsync (decoder: RowDecoder<'a>) (source: Source) (cancellationToken: CancellationToken) =
    readAllAsyncWithOptions TableOptions.defaults decoder source cancellationToken

  /// The synchronous version of `readAllAsync`.
  let readAllWithOptions
    (options: TableOptions)
    (decoder: RowDecoder<'a>)
    (source: Source)
    : 'a list * DecodeError list =
    readWithOptions options decoder source |> Results.partition

  /// `readAllWithOptions` with `TableOptions.defaults`.
  let readAll (decoder: RowDecoder<'a>) (source: Source) =
    readAllWithOptions TableOptions.defaults decoder source

  /// Full access to Sylvan's reader, for anything the codecs don't cover.
  let withReaderAsyncWithOptions
    (options: TableOptions)
    (source: Source)
    (cancellationToken: CancellationToken)
    (f: CsvDataReader -> Task<'a>)
    : Task<'a> =
    task {
      let struct (textReader, owner) = openReader source
      use _ = owner

      use! csv =
        CsvDataReader.CreateAsync(textReader, TableOptions.toReaderOptions options, cancellationToken)

      return! f csv
    }

  /// `withReaderAsyncWithOptions` with `TableOptions.defaults`.
  let withReaderAsync (source: Source) (cancellationToken: CancellationToken) (f: CsvDataReader -> Task<'a>) =
    withReaderAsyncWithOptions TableOptions.defaults source cancellationToken f

  let private builder (encoder: RowEncoder<'a>) : ObjectDataReader.Builder<'a> =
    (ObjectDataReader.Builder<'a>(), encoder)
    ||> List.fold (fun b (header, get) -> b.AddColumn<string>(header, Func<'a, string> get))


  // SYLVAN CLOSES THE TEXTWRITER WHEN THE CSVDATAWRITER IS DISPOSED; WE OWN THAT LIFETIME INSTEAD.
  let private csvWriter options textWriter =
    CsvDataWriter.Create(new KeepOpenWriter(textWriter), TableOptions.toWriterOptions options)

  let private isMissingOrEmpty (path: string) =
    not (File.Exists path) || FileInfo(path).Length = 0L

  let private headersInFile (options: TableOptions) (path: string) : Result<string[], AppendProblem> =
    try
      use reader = new StreamReader(path)
      use csv = CsvDataReader.Create(reader, TableOptions.toReaderOptions options)
      Ok(Array.init csv.FieldCount csv.GetName)
    with :? CsvFormatException as e ->
      Error(UnreadableHeader e.Message)

  /// `columns` in the file's order. A repeated header's nth column in the file takes its nth written column.
  let private inFileOrder
    (comparer: StringComparer)
    (fileHeaders: string[])
    (headerOf: 'column -> string)
    (columns: 'column list)
    : Result<'column list, AppendProblem> =
    let available = Array.ofList columns
    let ordinals = Row.ordinalsOf comparer (Some(Array.map headerOf available))

    let occurrence i header =
      fileHeaders
      |> Array.take i
      |> Array.filter (fun h -> comparer.Equals(h, header))
      |> Array.length

    let matched =
      fileHeaders
      |> Array.mapi (fun i header ->
        match ordinals.TryGetValue header with
        | true, indexes ->
          indexes
          |> Array.tryItem (occurrence i header)
          |> Option.bind (fun index -> Array.tryItem index available)
        | false, _ -> None)

    if available.Length = fileHeaders.Length && Array.forall Option.isSome matched then
      Ok(matched |> Array.choose id |> List.ofArray)
    else
      Error(HeaderMismatch(List.ofArray fileHeaders, columns |> List.map headerOf))

  /// The options and column order to write with. Appending to a file that has a header row follows that row and
  /// doesn't repeat it.
  let private planWrite
    (options: TableOptions)
    (sink: Sink)
    (headerOf: 'column -> string)
    (columns: 'column list)
    : struct (TableOptions * 'column list) =
    match sink, options.Delimiter with
    | Sink.Append path, AutoDetect -> raise (AppendException(path, AutoDetectDelimiter))
    | Sink.Append path, Specific _ when options.HasHeaders && not (isMissingOrEmpty path) ->
      match
        headersInFile options path
        |> Result.bind (fun h -> inFileOrder options.HeaderComparer h headerOf columns)
      with
      | Ok ordered -> struct ({ options with HasHeaders = false }, ordered)
      | Error problem -> raise (AppendException(path, problem))
    | _ -> struct (options, columns)

  let private planReader (options: TableOptions) (sink: Sink) (reader: DbDataReader) =
    let ordinals = List.init reader.FieldCount id
    let struct (options, ordered) = planWrite options sink reader.GetName ordinals

    if ordered = ordinals then
      struct (options, reader)
    else
      struct (options, reader.Select(Array.ofList ordered))

  let private writeReader (options: TableOptions) (sink: Sink) (reader: DbDataReader) =
    let struct (textWriter, owner) = openWriter options sink
    use _ = owner
    use csv = csvWriter options textWriter
    csv.Write reader

  let private writeReaderAsync
    (options: TableOptions)
    (sink: Sink)
    (reader: DbDataReader)
    (cancellationToken: CancellationToken)
    =
    task {
      let struct (textWriter, owner) = openWriter options sink
      use _ = owner
      use csv = csvWriter options textWriter
      return! csv.WriteAsync(reader, cancellationToken)
    }

  /// Writes any DbDataReader, e.g. query results, without an encoder.
  let writeDataReaderWithOptions (options: TableOptions) (sink: Sink) (reader: DbDataReader) =
    let struct (options, reader) = planReader options sink reader
    writeReader options sink reader

  /// `writeDataReaderWithOptions` with `TableOptions.defaults`.
  let writeDataReader (sink: Sink) (reader: DbDataReader) =
    writeDataReaderWithOptions TableOptions.defaults sink reader

  /// The asynchronous version of `writeDataReader`.
  let writeDataReaderAsyncWithOptions
    (options: TableOptions)
    (sink: Sink)
    (reader: DbDataReader)
    (cancellationToken: CancellationToken)
    =
    task {
      let struct (options, reader) = planReader options sink reader
      return! writeReaderAsync options sink reader cancellationToken
    }

  /// `writeDataReaderAsyncWithOptions` with `TableOptions.defaults`.
  let writeDataReaderAsync (sink: Sink) (reader: DbDataReader) (cancellationToken: CancellationToken) =
    writeDataReaderAsyncWithOptions TableOptions.defaults sink reader cancellationToken

  let writeWithOptions (options: TableOptions) (encoder: RowEncoder<'a>) (sink: Sink) (rows: 'a seq) =
    let struct (options, encoder) = planWrite options sink fst encoder
    writeReader options sink ((builder encoder).Build rows)

  /// `writeWithOptions` with `TableOptions.defaults`.
  let write (encoder: RowEncoder<'a>) (sink: Sink) (rows: 'a seq) =
    writeWithOptions TableOptions.defaults encoder sink rows

  let writeAsyncWithOptions
    (options: TableOptions)
    (encoder: RowEncoder<'a>)
    (sink: Sink)
    (rows: TaskSeq<'a>)
    (cancellationToken: CancellationToken)
    =
    task {
      // REORDER THE ENCODER, NOT THE READER: Select'S WRAPPER MAY NOT PASS ReadAsync THROUGH.
      let struct (options, encoder) = planWrite options sink fst encoder
      return! writeReaderAsync options sink ((builder encoder).Build(rows, cancellationToken)) cancellationToken
    }

  /// `writeAsyncWithOptions` with `TableOptions.defaults`.
  let writeAsync (encoder: RowEncoder<'a>) (sink: Sink) (rows: TaskSeq<'a>) (cancellationToken: CancellationToken) =
    writeAsyncWithOptions TableOptions.defaults encoder sink rows cancellationToken

  let writeStringWithOptions (options: TableOptions) (encoder: RowEncoder<'a>) (rows: 'a seq) : string =
    use w = new StringWriter()
    writeWithOptions options encoder (Sink.Writer w) rows |> ignore
    string w

  /// `writeStringWithOptions` with `TableOptions.defaults`.
  let writeString (encoder: RowEncoder<'a>) (rows: 'a seq) =
    writeStringWithOptions TableOptions.defaults encoder rows

  let private remaining (e: IEnumerator<'a>) =
    seq {
      while e.MoveNext() do
        yield e.Current
    }

  /// Decodes rows that are already split into fields. With headers, the first row is the header row.
  /// Like `read`, a row that fails only because of the headers is the last one decoded.
  let decodeRowsWithOptions
    (options: TableOptions)
    (decoder: RowDecoder<'a>)
    (rows: string seq seq)
    : Result<'a, DecodeError list> seq =
    // ONE ENUMERATOR FOR HEADER AND BODY, SO ONE-SHOT SOURCES ARE READ ONCE.
    seq {
      use e = rows.GetEnumerator()

      if not options.HasHeaders || e.MoveNext() then
        let headers =
          if options.HasHeaders then
            Some(Seq.toArray e.Current)
          else
            None

        let ordinals = Row.ordinalsOf options.HeaderComparer headers

        yield!
          remaining e
          |> Seq.mapi (fun i values ->
            decodeRow
              decoder
              (Row.ofArray (int64 (i + 1)) headers options.HeaderComparer ordinals (Seq.toArray values)))
          |> untilHeaderProblem
    }

  /// `decodeRowsWithOptions` with `TableOptions.defaults`.
  let decodeRows (decoder: RowDecoder<'a>) (rows: string seq seq) =
    decodeRowsWithOptions TableOptions.defaults decoder rows

  /// Encodes to rows of fields, with a header row first when `options.HasHeaders`.
  let encodeRowsWithOptions (options: TableOptions) (encoder: RowEncoder<'a>) (rows: 'a seq) : string seq seq =
    let headers =
      if options.HasHeaders then
        Seq.singleton (encoder |> List.map fst :> string seq)
      else
        Seq.empty

    let encodeRow x =
      encoder |> List.map (fun (_, get) -> get x) :> string seq

    Seq.append headers (Seq.map encodeRow rows)

  /// `encodeRowsWithOptions` with `TableOptions.defaults`.
  let encodeRows (encoder: RowEncoder<'a>) (rows: 'a seq) =
    encodeRowsWithOptions TableOptions.defaults encoder rows
