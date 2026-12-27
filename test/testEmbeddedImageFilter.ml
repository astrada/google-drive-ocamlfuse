open OUnit

let filter_string input =
  let filter = EmbeddedImageFilter.create () in
  EmbeddedImageFilter.feed filter input ^ EmbeddedImageFilter.finish filter

let filter_chunks chunks =
  let filter = EmbeddedImageFilter.create () in
  let output =
    List.map (fun chunk -> EmbeddedImageFilter.feed filter chunk) chunks
  in
  String.concat "" output ^ EmbeddedImageFilter.finish filter

let test_strips_inline_image_keeping_alt_text () =
  assert_equal "before Diagram after"
    (filter_string "before ![Diagram](data:image/png;base64,AAAA) after")

let test_strips_inline_image_with_empty_alt_text () =
  assert_equal "before  after"
    (filter_string "before ![](data:image/png;base64,AAAA) after")

let test_strips_angle_bracket_inline_image () =
  assert_equal "Diagram"
    (filter_string "![Diagram](<data:image/png;base64,AAAA>)")

let test_strips_multiple_inline_images () =
  assert_equal "one and two"
    (filter_string
       "![one](data:image/png;base64,AAAA) and \
        ![two](data:image/jpeg;base64,BBBB)")

let test_preserves_ordinary_images_and_non_image_data_uris () =
  let input =
    "![alt](https://example.com/image.png) and \
     [link](data:text/plain;base64,AAAA)"
  in
  assert_equal input (filter_string input)

let test_strips_reference_definition_keeping_body_alt_text () =
  let input =
    "Intro\n\n\
     ![Figure 1][fig-1]\n\n\
     [fig-1]: <data:image/png;base64,AAAA>\n\
     Outro\n"
  in
  let expected = "Intro\n\n![Figure 1][fig-1]\n\n\nOutro\n" in
  assert_equal expected (filter_string input)

let test_strips_reference_definition_without_angle_brackets () =
  let input = "![Figure 1][fig-1]\n[fig-1]: data:image/png;base64,AAAA\n" in
  assert_equal "![Figure 1][fig-1]\n\n" (filter_string input)

let test_preserves_ordinary_reference_definition () =
  let input = "[doc]: https://example.com/doc\n" in
  assert_equal input (filter_string input)

let test_preserves_non_image_data_uri_reference () =
  let input = "[data]: <data:text/plain;base64,AAAA>\n" in
  assert_equal input (filter_string input)

let test_chunk_boundaries_do_not_change_output () =
  let input =
    "Intro ![Diagram](data:image/png;base64,AAAA) tail\n\
     [fig-1]: <data:image/png;base64,BBBB>\n"
  in
  let expected = "Intro Diagram tail\n\n" in
  assert_equal expected (filter_string input);
  let chunks =
    List.init (String.length input) (fun i -> String.make 1 input.[i])
  in
  assert_equal expected (filter_chunks chunks);
  let half = String.length input / 2 in
  assert_equal expected
    (filter_chunks
       [
         String.sub input 0 half;
         String.sub input half (String.length input - half);
       ])

let test_strips_large_payload_fed_in_chunks () =
  let payload = String.make 200_000 'A' in
  let input = "![Big](data:image/png;base64," ^ payload ^ ")" in
  let input_length = String.length input in
  let chunk_size = 1024 in
  let chunks =
    List.init
      ((input_length + chunk_size - 1) / chunk_size)
      (fun i ->
        let offset = i * chunk_size in
        String.sub input offset (min chunk_size (input_length - offset)))
  in
  assert_equal "Big" (filter_chunks chunks)

let suite =
  "EmbeddedImageFilter test"
  >::: [
         "strips inline image keeping alt text"
         >:: test_strips_inline_image_keeping_alt_text;
         "strips inline image with empty alt text"
         >:: test_strips_inline_image_with_empty_alt_text;
         "strips angle bracket inline image"
         >:: test_strips_angle_bracket_inline_image;
         "strips multiple inline images" >:: test_strips_multiple_inline_images;
         "preserves ordinary images and non-image data URIs"
         >:: test_preserves_ordinary_images_and_non_image_data_uris;
         "strips reference definition keeping body alt text"
         >:: test_strips_reference_definition_keeping_body_alt_text;
         "strips reference definition without angle brackets"
         >:: test_strips_reference_definition_without_angle_brackets;
         "preserves ordinary reference definition"
         >:: test_preserves_ordinary_reference_definition;
         "preserves non-image data URI reference"
         >:: test_preserves_non_image_data_uri_reference;
         "chunk boundaries do not change output"
         >:: test_chunk_boundaries_do_not_change_output;
         "strips large payload fed in chunks"
         >:: test_strips_large_payload_fed_in_chunks;
       ]
