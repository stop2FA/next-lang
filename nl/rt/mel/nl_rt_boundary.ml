(* TextEncoder/TextDecoder over a Uint8Array, built lazily: nothing is converted at module init. *)

type encoder
type decoder
type decoder_opts
type uint8array

external text_encoder : unit -> encoder = "TextEncoder" [@@mel.new]
external decoder_opts : ignoreBOM:bool -> unit -> decoder_opts = "" [@@mel.obj]
external text_decoder : string -> decoder_opts -> decoder = "TextDecoder" [@@mel.new]
external encode : encoder -> string -> uint8array = "encode" [@@mel.send]
external decode : decoder -> uint8array -> string = "decode" [@@mel.send]
external length : uint8array -> int = "length" [@@mel.get]
external uint8array : int -> uint8array = "Uint8Array" [@@mel.new]
external get : uint8array -> int -> int = "" [@@mel.get_index]
external set : uint8array -> int -> int -> unit = "" [@@mel.set_index]

let encoder = lazy (text_encoder ())

(* ignoreBOM: a leading U+FEFF is part of the text, not stripped *)
let decoder = lazy (text_decoder "utf-8" (decoder_opts ~ignoreBOM:true ()))

let of_js (s : string) : string =
  let a = encode (Lazy.force encoder) s in
  let n = length a in
  let b = Bytes.create n in
  for i = 0 to n - 1 do
    Bytes.unsafe_set b i (Char.unsafe_chr (get a i))
  done;
  Bytes.unsafe_to_string b

let to_js (s : string) : string =
  let n = String.length s in
  let a = uint8array n in
  for i = 0 to n - 1 do
    set a i (Char.code (String.unsafe_get s i))
  done;
  decode (Lazy.force decoder) a
