namespace Delimited

open System

open Sylvan.Data.Csv

type Delimiter =
  | AutoDetect
  | Specific of char

/// The line break written after each row. These are the only ones Sylvan's writer accepts.
type LineEnding =
  /// "\n", the default on every OS
  | Lf
  /// "\r\n"
  | CrLf
  /// "\r"
  | Cr

module LineEnding =
  let toString (lineEnding: LineEnding) =
    match lineEnding with
    | Lf -> "\n"
    | CrLf -> "\r\n"
    | Cr -> "\r"

type TableOptions =
  {
    /// AutoDetect writes commas
    Delimiter: Delimiter
    HasHeaders: bool
    Quote: char
    /// How decoders match column names to headers.
    HeaderComparer: StringComparer
    /// Written after each row, and before appended rows when the file doesn't end in a line break.
    LineEnding: LineEnding
    /// Runs last, so it can override anything above.
    ConfigureReader: CsvDataReaderOptions -> unit
    ConfigureWriter: CsvDataWriterOptions -> unit
  }

module TableOptions =
  let defaults =
    {
      Delimiter = Delimiter.Specific ','
      HasHeaders = true
      Quote = '"'
      HeaderComparer = StringComparer.Ordinal
      LineEnding = Lf
      ConfigureReader = ignore
      ConfigureWriter = ignore
    }

  let withDelimiter (delimiter: char) (options: TableOptions) =
    { options with Delimiter = Delimiter.Specific delimiter }

  let withAutoDetectDelimiter (options: TableOptions) = { options with Delimiter = AutoDetect }

  let withoutHeaders (options: TableOptions) = { options with HasHeaders = false }

  let withCaseInsensitiveHeaders (options: TableOptions) =
    { options with HeaderComparer = StringComparer.OrdinalIgnoreCase }

  let withLineEnding (lineEnding: LineEnding) (options: TableOptions) = { options with LineEnding = lineEnding }

  let internal toReaderOptions (options: TableOptions) : CsvDataReaderOptions =
    // WE MANAGE THE TEXTREADER'S LIFETIME OURSELVES, SO A CALLER'S READER ISN'T CLOSED UNDER THEM.
    let o =
      CsvDataReaderOptions(
        HasHeaders = options.HasHeaders,
        Quote = options.Quote,
        HeaderComparer = options.HeaderComparer,
        OwnsReader = false
      )

    match options.Delimiter with
    | Delimiter.Specific d -> o.Delimiter <- d
    | AutoDetect -> ()

    options.ConfigureReader o
    o

  let internal toWriterOptions (options: TableOptions) : CsvDataWriterOptions =
    let o =
      CsvDataWriterOptions(
        WriteHeaders = options.HasHeaders,
        Quote = options.Quote,
        NewLine = LineEnding.toString options.LineEnding,
        Delimiter =
          match options.Delimiter with
          | Specific c -> c
          | AutoDetect -> ','
      )

    options.ConfigureWriter o
    o
