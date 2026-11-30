open Core
module D = Duckdb

let equal_value = D.equal_value
let is (expected : D.value) (actual : D.value) : bool = equal_value expected actual
let failures = ref 0

let check (name : string) (ok : bool) : unit =
  if not ok
  then (
    incr failures;
    eprintf "FAIL %s\n%!" name)
;;

let expect_error (name : string) (f : unit -> 'a) (substring : string) : unit =
  match f () with
  | exception D.Error msg ->
    check (name ^ " raises Error") (String.is_substring msg ~substring)
  | exception e ->
    incr failures;
    eprintf "FAIL %s (unexpected exception %s)\n%!" name (Exn.to_string e);
    raise e
  | _ ->
    incr failures;
    eprintf "FAIL %s (no exception raised)\n%!" name
;;

let expect_raise (name : string) (f : unit -> 'a) : unit =
  match f () with
  | exception _ -> check name true
  | _ ->
    incr failures;
    eprintf "FAIL %s (no exception raised)\n%!" name
;;

let with_memory_db (f : D.connection -> unit) : unit =
  let db = D.create_database () in
  let con = D.connect db in
  f con;
  D.disconnect con;
  D.close_database db
;;

let value_checks () =
  with_memory_db (fun con ->
    let r = D.query con ~sql:"SELECT 1 AS x" in
    check "columns" (String.equal r.columns.(0) "x");
    check "column_count" (Int.equal (D.column_count r) 1);
    check "row_count" (Int.equal (D.row_count r) 1);
    check "int value" (is (D.Int 1) (D.get r ~row:0 ~col:0));
    let r =
      D.query con ~sql:"SELECT CAST(1.5 AS DOUBLE) AS f, 'hi' AS s, true AS b, NULL AS n"
    in
    check "float value" (is (D.Float 1.5) (D.get r ~row:0 ~col:0));
    check "text value" (is (D.Text "hi") (D.get r ~row:0 ~col:1));
    check "bool value" (is (D.Bool true) (D.get r ~row:0 ~col:2));
    check "null value" (is D.Null (D.get r ~row:0 ~col:3));
    let r =
      D.query con ~sql:"SELECT CAST(42 AS TINYINT) AS t, CAST(100000 AS BIGINT) AS b"
    in
    check "tinyint value" (is (D.Int 42) (D.get r ~row:0 ~col:0));
    check "bigint value" (is (D.Int 100000) (D.get r ~row:0 ~col:1));
    let r = D.query con ~sql:"SELECT 'a' || 'b' AS ab" in
    check "concat text" (is (D.Text "ab") (D.get r ~row:0 ~col:0));
    ())
;;

let prepared_checks () =
  with_memory_db (fun con ->
    ignore
      (D.query
         con
         ~sql:
           "CREATE TABLE t (id INTEGER, name VARCHAR, score DOUBLE, flag BOOLEAN, data \
            BLOB, created TIMESTAMP)");
    let ins =
      D.prepare
        con
        ~sql:"INSERT INTO t VALUES (?, ?, ?, ?, ?, TIMESTAMP '2026-01-02 03:04:05')"
    in
    check "param_count" (Int.equal (D.param_count ins) 5);
    D.bind
      ins
      ~params:[ D.Int 1; D.Text "alice"; D.Float 9.5; D.Bool true; D.Blob "\000\001\255" ];
    let r = D.execute ins in
    check "insert rows_changed" (Int.equal r.rows_changed 1);
    check "insert count column" (String.equal r.columns.(0) "Count");
    check "insert count value" (is (D.Int 1) (D.get r ~row:0 ~col:0));
    D.clear_bindings ins;
    D.bind ins ~params:[ D.Int 2; D.Null; D.Float (-0.5); D.Bool false; D.Blob "" ];
    ignore (D.execute ins);
    D.close_statement ins;
    let r = D.query con ~sql:"SELECT * FROM t ORDER BY id" in
    check "select row_count" (Int.equal (D.row_count r) 2);
    check "get_row length" (Int.equal (Array.length (D.get_row r ~row:0)) 6);
    check "id" (is (D.Int 1) (D.get r ~row:0 ~col:0));
    check "name" (is (D.Text "alice") (D.get r ~row:0 ~col:1));
    check "score" (is (D.Float 9.5) (D.get r ~row:0 ~col:2));
    check "flag" (is (D.Bool true) (D.get r ~row:0 ~col:3));
    check "blob with nul" (is (D.Blob "\000\001\255") (D.get r ~row:0 ~col:4));
    check "timestamp as text" (is (D.Text "2026-01-02 03:04:05") (D.get r ~row:0 ~col:5));
    check "null in row 2" (is D.Null (D.get r ~row:1 ~col:1));
    check "negative score" (is (D.Float (-0.5)) (D.get r ~row:1 ~col:2));
    check "empty blob" (is (D.Blob "") (D.get r ~row:1 ~col:4));
    let upd = D.prepare con ~sql:"UPDATE t SET score = ? WHERE id = ?" in
    D.bind upd ~params:[ D.Float 42.0; D.Int 1 ];
    let r = D.execute upd in
    check "update rows_changed" (Int.equal r.rows_changed 1);
    D.close_statement upd;
    let del = D.prepare con ~sql:"DELETE FROM t WHERE flag = ?" in
    D.bind del ~params:[ D.Bool false ];
    let r = D.execute del in
    check "delete rows_changed" (Int.equal r.rows_changed 1);
    D.close_statement del;
    expect_error
      "execute with unbound param"
      (fun () ->
         let s = D.prepare con ~sql:"SELECT ? AS x" in
         D.execute s)
      "";
    ())
;;

let error_checks () =
  with_memory_db (fun con ->
    expect_error "bad sql" (fun () -> D.query con ~sql:"SELEC 1") "";
    expect_error
      "missing table"
      (fun () -> D.query con ~sql:"SELECT * FROM missing_table_xyz")
      "";
    expect_error
      "prepare missing table"
      (fun () ->
         ignore (D.prepare con ~sql:"SELECT * FROM missing_table_xyz");
         ())
      "";
    ())
;;

let type_fallback_checks () =
  with_memory_db (fun con ->
    ignore (D.query con ~sql:"CREATE TYPE mood AS ENUM ('sad', 'ok', 'happy')");
    ignore (D.query con ~sql:"CREATE TABLE d (v DECIMAL(10,2), m mood, dt DATE)");
    ignore (D.query con ~sql:"INSERT INTO d VALUES (1.5, 'ok', DATE '2026-01-02')");
    let r = D.query con ~sql:"SELECT v, m, dt FROM d" in
    check "decimal as text" (is (D.Text "1.50") (D.get r ~row:0 ~col:0));
    check "enum as text" (is (D.Text "ok") (D.get r ~row:0 ~col:1));
    check "date as text" (is (D.Text "2026-01-02") (D.get r ~row:0 ~col:2));
    let r = D.query con ~sql:"SELECT CAST(v AS VARCHAR) AS s FROM d" in
    check "cast decimal" (is (D.Text "1.50") (D.get r ~row:0 ~col:0));
    ignore (D.query con ~sql:"CREATE TABLE l (xs INT[])");
    ignore (D.query con ~sql:"INSERT INTO l VALUES ([1, 2, 3])");
    expect_error
      "unsupported list column"
      (fun () -> D.query con ~sql:"SELECT xs FROM l")
      "unsupported";
    check
      "list via cast"
      (is
         (D.Text "[1, 2, 3]")
         (D.get (D.query con ~sql:"SELECT CAST(xs AS VARCHAR) AS s FROM l") ~row:0 ~col:0));
    ())
;;

let file_db_checks () =
  let path = Filename.temp_dir_name ^ "/pi_duckdb_native_test.db" in
  (let db = D.create_database ~path () in
   let con = D.connect db in
   ignore (D.query con ~sql:"CREATE TABLE f (x INTEGER)");
   let ins = D.prepare con ~sql:"INSERT INTO f VALUES (?)" in
   D.bind ins ~params:[ D.Int 99 ];
   ignore (D.execute ins);
   D.close_statement ins;
   D.disconnect con;
   D.close_database db);
  (let db = D.create_database ~path () in
   let con = D.connect db in
   let r = D.query con ~sql:"SELECT x FROM f" in
   check "file db persists" (is (D.Int 99) (D.get r ~row:0 ~col:0));
   D.disconnect con;
   D.close_database db);
  Stdlib.Sys.remove path;
  check
    "close_database idempotent"
    (let db = D.create_database () in
     D.close_database db;
     D.close_database db;
     true)
;;

let lifecycle_checks () =
  let db = D.create_database () in
  let con = D.connect db in
  D.disconnect con;
  D.disconnect con;
  expect_error
    "query on closed connection"
    (fun () -> D.query con ~sql:"SELECT 1")
    "closed";
  expect_error
    "connect on closed database"
    (fun () ->
       D.close_database db;
       ignore (D.connect db);
       ())
    "closed";
  expect_raise "get row out of bounds" (fun () ->
    with_memory_db (fun c ->
      ignore (D.get (D.query c ~sql:"SELECT 1 AS x") ~row:5 ~col:0)));
  expect_raise "get col out of bounds" (fun () ->
    with_memory_db (fun c ->
      ignore (D.get (D.query c ~sql:"SELECT 1 AS x") ~row:0 ~col:5)))
;;

let () =
  value_checks ();
  prepared_checks ();
  error_checks ();
  type_fallback_checks ();
  file_db_checks ();
  lifecycle_checks ();
  if !failures > 0 then exit 1 else print_endline "duckdb: all tests passed"
;;
