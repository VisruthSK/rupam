let () =
  let channel = open_in "../examples/shop.rp" in
  let program = Rupam.Frontend.read (In_channel.input_all channel) in
  close_in channel;
  assert (List.length program = 8)
;;

let () =
  In_channel.with_open_text "../examples/shop.rp" (fun ch ->
    let format source = Rupam.Format.program (Rupam.Frontend.read source) in
    let once = format (In_channel.input_all ch) in
    assert (format once = once))
;;
