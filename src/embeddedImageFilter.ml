type mode =
  | Normal
  | LineStart
  | InlineBang
  | InlineAlt
  | InlineAltClose
  | InlineDest
  | InlineSkip
  | InlineCopy
  | RefLabel
  | RefAfterLabel
  | RefBeforeDest
  | RefDest
  | RefSkipLine
  | RefCopyLine

type t = {
  mutable mode : mode;
  pending : Buffer.t;
  alt : Buffer.t;
  dest : Buffer.t;
  out : Buffer.t;
}

let data_prefix = "data:image/"
let base64_marker = ";base64,"

let starts_with s prefix =
  let prefix_length = String.length prefix in
  String.length s >= prefix_length && String.sub s 0 prefix_length = prefix

let is_prefix_of prefix s =
  let length = String.length s in
  length <= String.length prefix && String.sub prefix 0 length = s

let contains_substring s sub =
  let s_length = String.length s in
  let sub_length = String.length sub in
  let rec loop index =
    if index + sub_length > s_length then false
    else if String.sub s index sub_length = sub then true
    else loop (index + 1)
  in
  loop 0

let clear_buffer buffer = Buffer.clear buffer

let emit_pending filter =
  Buffer.add_buffer filter.out filter.pending;
  clear_buffer filter.pending

let emit_alt filter =
  Buffer.add_buffer filter.out filter.alt;
  clear_buffer filter.alt

let process_normal filter c =
  match c with
  | '!' ->
      Buffer.add_char filter.pending '!';
      filter.mode <- InlineBang
  | '\n' ->
      Buffer.add_char filter.out '\n';
      filter.mode <- LineStart
  | _ ->
      Buffer.add_char filter.out c;
      filter.mode <- Normal

let process_inline_dest filter c =
  if Buffer.length filter.dest = 0 && (c = ' ' || c = '\t' || c = '<') then
    Buffer.add_char filter.pending c
  else (
    Buffer.add_char filter.pending c;
    if c = ')' then (
      emit_pending filter;
      clear_buffer filter.dest;
      filter.mode <- Normal)
    else (
      Buffer.add_char filter.dest c;
      let dest = Buffer.contents filter.dest in
      if starts_with dest data_prefix then
        if contains_substring dest base64_marker then (
          emit_alt filter;
          clear_buffer filter.alt;
          clear_buffer filter.pending;
          clear_buffer filter.dest;
          filter.mode <- InlineSkip)
        else filter.mode <- InlineDest
      else if is_prefix_of data_prefix dest then filter.mode <- InlineDest
      else (
        emit_pending filter;
        clear_buffer filter.dest;
        filter.mode <- InlineCopy)))

let process_ref_dest filter c =
  Buffer.add_char filter.pending c;
  Buffer.add_char filter.dest c;
  if c = '\n' then (
    emit_pending filter;
    clear_buffer filter.dest;
    filter.mode <- LineStart)
  else
    let dest = Buffer.contents filter.dest in
    if starts_with dest data_prefix then
      if contains_substring dest base64_marker then (
        clear_buffer filter.pending;
        clear_buffer filter.dest;
        filter.mode <- RefSkipLine)
      else filter.mode <- RefDest
    else if is_prefix_of data_prefix dest then filter.mode <- RefDest
    else (
      emit_pending filter;
      clear_buffer filter.dest;
      filter.mode <- RefCopyLine)

let process_char filter c =
  match filter.mode with
  | Normal -> process_normal filter c
  | LineStart ->
      if c = ' ' && Buffer.length filter.pending < 3 then
        Buffer.add_char filter.pending c
      else if c = '[' then (
        Buffer.add_char filter.pending c;
        clear_buffer filter.alt;
        filter.mode <- RefLabel)
      else (
        emit_pending filter;
        filter.mode <- Normal;
        process_normal filter c)
  | InlineBang ->
      if c = '[' then (
        Buffer.add_char filter.pending c;
        clear_buffer filter.alt;
        filter.mode <- InlineAlt)
      else (
        emit_pending filter;
        filter.mode <- Normal;
        process_normal filter c)
  | InlineAlt ->
      if c = ']' then (
        Buffer.add_char filter.pending c;
        filter.mode <- InlineAltClose)
      else (
        Buffer.add_char filter.pending c;
        Buffer.add_char filter.alt c)
  | InlineAltClose ->
      if c = '(' then (
        Buffer.add_char filter.pending c;
        clear_buffer filter.dest;
        filter.mode <- InlineDest)
      else (
        emit_pending filter;
        filter.mode <- Normal;
        process_normal filter c)
  | InlineDest -> process_inline_dest filter c
  | InlineSkip -> if c = ')' then filter.mode <- Normal
  | InlineCopy ->
      Buffer.add_char filter.out c;
      if c = ')' then filter.mode <- Normal
  | RefLabel ->
      if c = '\n' then (
        Buffer.add_char filter.pending c;
        emit_pending filter;
        clear_buffer filter.alt;
        filter.mode <- LineStart)
      else if c = ']' then (
        Buffer.add_char filter.pending c;
        filter.mode <- RefAfterLabel)
      else (
        Buffer.add_char filter.pending c;
        Buffer.add_char filter.alt c)
  | RefAfterLabel ->
      if c = ':' then (
        Buffer.add_char filter.pending c;
        clear_buffer filter.dest;
        filter.mode <- RefBeforeDest)
      else (
        emit_pending filter;
        clear_buffer filter.alt;
        filter.mode <- Normal;
        process_normal filter c)
  | RefBeforeDest ->
      if c = ' ' || c = '\t' || c = '<' then Buffer.add_char filter.pending c
      else if c = '\n' then (
        Buffer.add_char filter.pending c;
        emit_pending filter;
        filter.mode <- LineStart)
      else (
        clear_buffer filter.dest;
        process_ref_dest filter c)
  | RefDest -> process_ref_dest filter c
  | RefSkipLine ->
      if c = '\n' || c = '\r' then Buffer.add_char filter.out c;
      if c = '\n' then filter.mode <- LineStart
  | RefCopyLine ->
      Buffer.add_char filter.out c;
      if c = '\n' then filter.mode <- LineStart

let create () =
  {
    mode = LineStart;
    pending = Buffer.create 256;
    alt = Buffer.create 128;
    dest = Buffer.create 128;
    out = Buffer.create 4096;
  }

let feed filter input =
  for index = 0 to String.length input - 1 do
    process_char filter input.[index]
  done;
  let output = Buffer.contents filter.out in
  clear_buffer filter.out;
  output

let finish filter =
  (match filter.mode with
  | InlineSkip | RefSkipLine -> ()
  | _ -> emit_pending filter);
  let output = Buffer.contents filter.out in
  clear_buffer filter.out;
  output
