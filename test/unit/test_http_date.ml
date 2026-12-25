(* Http_date. *)
open Http_date

let%test "format RFC example"   = format 784_111_777.0 = "Sun, 06 Nov 1994 08:49:37 GMT"
let%test "format_cached matches format (same second)" = format_cached 1_700_000_001.4 = format 1_700_000_001.4
let%test "format_cached truncates to the second" = format_cached 1_700_000_042.0 = format 1_700_000_042.9
let%test "format epoch 0"       = format 0.0 = "Thu, 01 Jan 1970 00:00:00 GMT"
let%test "format length 29"     = String.length (format 1_700_000_000.0) = 29

let%test "parse IMF"            = parse "Sun, 06 Nov 1994 08:49:37 GMT" = Some 784_111_777.0
let%test "parse asctime"        = parse "Sun Nov  6 08:49:37 1994" = Some 784_111_777.0
let%test "parse rfc850"         = parse "Sunday, 06-Nov-94 08:49:37 GMT" = Some 784_111_777.0
let%test "parse epoch"          = parse "Thu, 01 Jan 1970 00:00:00 GMT" = Some 0.0
let%test "parse garbage"        = parse "not a date" = None
let%test "parse empty"          = parse "" = None
let%test "parse partial"        = parse "Sun, 06 Nov" = None
let%test "parse bad month"      = parse "Sun, 06 Xyz 1994 08:49:37 GMT" = None
let%test "parse ws tolerant"    = parse "  Sun, 06 Nov 1994 08:49:37 GMT  " = Some 784_111_777.0

let%test "rt 0"                 = parse (format 0.0) = Some 0.0
let%test "rt 1"                 = parse (format 1.0) = Some 1.0
let%test "rt 784111777"         = parse (format 784_111_777.0) = Some 784_111_777.0
let%test "rt 1700000000"        = parse (format 1_700_000_000.0) = Some 1_700_000_000.0
let%test "rt 2000000000"        = parse (format 2_000_000_000.0) = Some 2_000_000_000.0
let%test "fractional truncates" = parse (format 100.9) = Some 100.0
