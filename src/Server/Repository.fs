module Repository

open System
open System.IO
open System.Text.Json
open System.Text.Json.Serialization
open Microsoft.Data.Sqlite
open Shared
open FsToolkit.ErrorHandling

let private options =
    let settings = JsonSerializerOptions()
    settings.Converters.Add(JsonFSharpConverter())
    settings

/// Serializes a persisted domain record.
let private encode (value: 'a) =
    JsonSerializer.Serialize(value, options)

/// Deserializes a persisted domain record.
let private decode<'a> (value: string) =
    JsonSerializer.Deserialize<'a>(value, options)

/// Generates a stable identifier at the I/O boundary.
let newId () = Guid.NewGuid().ToString("N")

/// Represents a SQLite-backed local repository.
type Store(database: string) =
    let gate = obj ()
    let directory = Path.GetDirectoryName(Path.GetFullPath database)
    let builder = SqliteConnectionStringBuilder(DataSource = database)

    /// Opens an isolated database connection with foreign keys.
    let connect () =
        let conn = new SqliteConnection(builder.ToString())
        conn.Open()
        use cmd = conn.CreateCommand()
        cmd.CommandText <- "PRAGMA foreign_keys=ON; PRAGMA busy_timeout=10000;"
        cmd.ExecuteNonQuery() |> ignore
        conn

    /// Builds a parameterized SQLite command.
    let command (conn: SqliteConnection) (tx: SqliteTransaction option) sql (parameters: (string * obj) list) =
        let cmd = conn.CreateCommand()
        cmd.CommandText <- sql
        tx |> Option.iter (fun t -> cmd.Transaction <- t)

        for key, value in parameters do
            cmd.Parameters.AddWithValue(key, value) |> ignore

        cmd

    /// Reads a sequence of typed JSON records.
    let query decoder conn tx sql parameters =
        use cmd = command conn tx sql parameters
        use reader = cmd.ExecuteReader()

        [|
            while reader.Read() do
                yield decoder (reader.GetString(0))
        |]

    /// Executes one parameterized database mutation.
    let execute conn tx sql parameters =
        use cmd = command conn tx sql parameters
        cmd.ExecuteNonQuery()

    do
        Directory.CreateDirectory(directory) |> ignore
        use conn = connect ()
        use cmd = conn.CreateCommand()

        cmd.CommandText <-
            """
            PRAGMA journal_mode=WAL;
            CREATE TABLE IF NOT EXISTS machines(id TEXT PRIMARY KEY, payload TEXT NOT NULL);
            CREATE TABLE IF NOT EXISTS scans(id TEXT PRIMARY KEY, draft TEXT NOT NULL, raw BLOB NOT NULL, approved INTEGER NOT NULL DEFAULT 0);
            CREATE TABLE IF NOT EXISTS reference_films(scan_id TEXT PRIMARY KEY REFERENCES scans(id) ON DELETE CASCADE, raw BLOB NOT NULL);
            CREATE TABLE IF NOT EXISTS fields(id TEXT PRIMARY KEY, scan_id TEXT NOT NULL REFERENCES scans(id), payload TEXT NOT NULL);
            CREATE TABLE IF NOT EXISTS baselines(field_id TEXT PRIMARY KEY REFERENCES fields(id), payload TEXT NOT NULL);
        """

        cmd.ExecuteNonQuery() |> ignore

    /// Reads the registered machine catalog.
    member _.Machines() =
        lock gate (fun () ->
            use conn = connect ()
            query decode<Machine> conn None "SELECT payload FROM machines ORDER BY rowid" [])

    /// Creates or extends a machine without changing existing beam identifiers.
    member _.PutMachine(machine: Machine) =
        lock gate (fun () ->
            use conn = connect ()

            execute
                conn
                None
                "INSERT INTO machines VALUES($id,$p) ON CONFLICT(id) DO UPDATE SET payload=excluded.payload"
                [ "$id", box machine.Id; "$p", box (encode machine) ]
            |> ignore)

    /// Retains the original TIFF and review metadata as an unapproved draft.
    member _.CreateDraft(draft: Draft, raw: byte array) =
        lock gate (fun () ->
            use conn = connect ()

            execute conn None "INSERT INTO scans(id,draft,raw) VALUES($id,$p,$raw)" [
                "$id", box draft.Id
                "$p", box (encode draft)
                "$raw", box raw
            ]
            |> ignore)

    /// Updates the metadata of a pending scan without changing its original bytes.
    member _.UpdateDraft(draft: Draft) =
        lock gate (fun () ->
            use conn = connect ()

            execute conn None "UPDATE scans SET draft=$p WHERE id=$id AND approved=0" [
                "$id", box draft.Id
                "$p", box (encode draft)
            ] = 1)

    /// Atomically retains a dedicated unirradiated TIFF and revises pending metadata.
    member _.PutReferenceFilm(draft: Draft, raw: byte array) =
        lock gate (fun () ->
            use conn = connect ()
            use tx = conn.BeginTransaction()

            if
                execute conn (Some tx) "UPDATE scans SET draft=$p WHERE id=$id AND approved=0" [
                    "$id", box draft.Id
                    "$p", box (encode draft)
                ]
                <> 1
            then
                false
            else
                execute
                    conn
                    (Some tx)
                    "INSERT INTO reference_films VALUES($id,$raw) ON CONFLICT(scan_id) DO UPDATE SET raw=excluded.raw"
                    [ "$id", box draft.Id; "$raw", box raw ]
                |> ignore

                tx.Commit()
                true)

    /// Reads the original dedicated unirradiated TIFF.
    member _.ReferenceBytes(id: string) =
        lock gate (fun () ->
            use conn = connect ()

            use cmd =
                command conn None "SELECT raw FROM reference_films WHERE scan_id=$id" [ "$id", box id ]

            match cmd.ExecuteScalar() with
            | :? (byte array) as bytes -> Some bytes
            | _ -> None)

    /// Loads a scan and its original TIFF for review or evaluation.
    member _.GetDraft(id: string) =
        lock gate (fun () ->
            use conn = connect ()

            use cmd =
                command conn None "SELECT draft,raw,approved FROM scans WHERE id=$id" [ "$id", box id ]

            use reader = cmd.ExecuteReader()

            if reader.Read() then
                Some(decode<Draft> (reader.GetString 0), reader.GetValue(1) :?> byte array, reader.GetInt32(2) = 1)
            else
                None)

    /// Reads only the metadata and display preview of a scan.
    member _.GetScan(id: string) =
        lock gate (fun () ->
            use conn = connect ()

            query decode<Draft> conn None "SELECT draft FROM scans WHERE id=$id AND approved=1" [ "$id", box id ]
            |> Array.tryHead)

    /// Deletes an unapproved scan without affecting measurement history.
    member _.Discard(id: string) =
        lock gate (fun () ->
            use conn = connect ()
            execute conn None "DELETE FROM scans WHERE id=$id AND approved=0" [ "$id", box id ] = 1)

    /// Atomically commits reviewed scan metadata and every field result.
    member _.Commit(draft: Draft, fields: FieldResult array) =
        lock gate (fun () ->
            use conn = connect ()
            use tx = conn.BeginTransaction()

            let count =
                execute conn (Some tx) "UPDATE scans SET draft=$p,approved=1 WHERE id=$id AND approved=0" [
                    "$id", box draft.Id
                    "$p", box (encode draft)
                ]

            if count <> 1 then
                Error "Draft already saved or discarded."
            else
                for field in fields do
                    execute conn (Some tx) "INSERT INTO fields VALUES($id,$scan,$p)" [
                        "$id", box field.Id
                        "$scan", box draft.Id
                        "$p", box (encode field)
                    ]
                    |> ignore

                tx.Commit()
                Ok())

    /// Returns the saved field results.
    member _.Fields() =
        lock gate (fun () ->
            use conn = connect ()
            query decode<FieldResult> conn None "SELECT payload FROM fields ORDER BY rowid" [])

    /// Returns the current baseline designations.
    member _.Baselines() =
        lock gate (fun () ->
            use conn = connect ()
            query decode<Baseline> conn None "SELECT payload FROM baselines ORDER BY rowid" [])

    /// Records a baseline approval without altering the measured result.
    member _.Approve(baseline: Baseline) =
        lock gate (fun () ->
            use conn = connect ()

            execute conn None "INSERT OR IGNORE INTO baselines VALUES($id,$p)" [
                "$id", box baseline.FieldId
                "$p", box (encode baseline)
            ] = 1)

    /// Clears a baseline designation without changing its measured result.
    member _.ClearBaseline(fieldId: string) =
        lock gate (fun () ->
            use conn = connect ()
            execute conn None "DELETE FROM baselines WHERE field_id=$id" [ "$id", box fieldId ] = 1)

    /// Deletes one approved field, its designation and the scan only when no fields remain.
    member _.DeleteField(fieldId: string) =
        lock gate (fun () -> result {
            use conn = connect ()
            use tx = conn.BeginTransaction()
            let fieldParameter = [ "$id", box fieldId ]

            let! field =
                query
                    decode<FieldResult>
                    conn
                    (Some tx)
                    "SELECT fields.payload FROM fields JOIN scans ON scans.id=fields.scan_id WHERE fields.id=$id AND scans.approved=1"
                    fieldParameter
                |> Array.tryHead
                |> Result.requireSome "Measurement not found."

            let scanParameter = [ "$scan", box field.ScanId ]

            execute conn (Some tx) "DELETE FROM baselines WHERE field_id=$id" fieldParameter
            |> ignore

            execute conn (Some tx) "DELETE FROM fields WHERE id=$id" fieldParameter
            |> ignore

            let remaining =
                query decode<FieldResult> conn (Some tx) "SELECT payload FROM fields WHERE scan_id=$scan" scanParameter

            if Array.isEmpty remaining then
                // The reference TIFF is removed by the existing foreign-key cascade.
                execute conn (Some tx) "DELETE FROM scans WHERE id=$scan" scanParameter
                |> ignore
            else
                let! draft =
                    query decode<Draft> conn (Some tx) "SELECT draft FROM scans WHERE id=$scan" scanParameter
                    |> Array.tryHead
                    |> Result.requireSome "Scan not found."

                let revised = {
                    draft with
                        Selections =
                            draft.Selections
                            |> Array.filter (fun selection ->
                                remaining |> Array.exists (fun f -> f.Applicator.Id = selection.ApplicatorId))
                }

                execute
                    conn
                    (Some tx)
                    "UPDATE scans SET draft=$p WHERE id=$scan"
                    (("$p", box (encode revised)) :: scanParameter)
                |> ignore

            tx.Commit()
            return ()
        })