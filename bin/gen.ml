let pipe = Pla.(string "|")

let int_as_string =
  Jsont.map
    ~kind:"number in a string"
    ~dec:(function
      | "" -> 0
      | x -> int_of_string x)
    ~enc:Int.to_string
    Jsont.string
;;

let entry =
  Jsont.Object.(
    map
      ~kind:"country"
      (fun name alpha2 alpha3 cc iso r sr ir rc src irc ->
         (name, alpha2, alpha3, cc, iso), (r, sr, ir, rc, src, irc))
    |> mem "name" Jsont.string ~enc:(fun ((x, _, _, _, _), _) -> x)
    |> mem "alpha-2" Jsont.string ~enc:(fun ((_, x, _, _, _), _) -> x)
    |> mem "alpha-3" Jsont.string ~enc:(fun ((_, _, x, _, _), _) -> x)
    |> mem "country-code" int_as_string ~enc:(fun ((_, _, _, x, _), _) -> x)
    |> mem "iso_3166-2" Jsont.string ~enc:(fun ((_, _, _, _, x), _) -> x)
    |> mem "region" Jsont.string ~enc:(fun (_, (x, _, _, _, _, _)) -> x)
    |> mem "sub-region" Jsont.string ~enc:(fun (_, (_, x, _, _, _, _)) -> x)
    |> mem "intermediate-region" Jsont.string ~enc:(fun (_, (_, _, x, _, _, _)) -> x)
    |> mem "region-code" int_as_string ~enc:(fun (_, (_, _, _, x, _, _)) -> x)
    |> mem "sub-region-code" int_as_string ~enc:(fun (_, (_, _, _, _, x, _)) -> x)
    |> mem "intermediate-region-code" int_as_string ~enc:(fun (_, (_, _, _, _, _, x)) -> x)
    |> skip_unknown
    |> finish)
;;

let info_record =
  {|type info = {name: string; alpha2: string; alpha3: string;
  country_code: int; iso_3166_2: string; region: string;
  sub_region: string; intermediate_region: string; region_code: int;
  sub_region_code: int; intermediate_region_code: int} [@@deriving sexp_of]|}
;;


let genRecord
      ( (name, alpha2, alpha3, cc, iso)
      , (region, sregion, iregion, regionc, sregionc, iregionc) )
  =
  [%pla
    {|{name="<#name#s>"; alpha2="<#alpha2#s>"; alpha3="<#alpha3#s>"; country_code=<#cc#i>;
    iso_3166_2="<#iso#s>"; region="<#region#s>"; sub_region="<#sregion#s>";
    intermediate_region="<#iregion#s>"; region_code=<#regionc#i>;
    sub_region_code=<#sregionc#i>; intermediate_region_code=<#iregionc#i>}|}]
;;

let withJSON ic oc =
  let json = In_channel.input_all ic in
  let records =
    match Jsont_bytesrw.decode_string (Jsont.array entry) json with
    | Ok records -> records
    | Error e -> failwith e
  in
  Array.sort (fun ((_, x, _, _, _), _) ((_, y, _, _, _), _) -> String.compare x y) records;
  let records = Array.to_list records in
  let alpha2 ((_, x, _, _, _), _) = Pla.string x in
  let open Pla in
  let typeT =
    string "type t = " ++ map_sep pipe alpha2 records ++ string "[@@deriving sexp]"
  in
  let infos =
    string "let infos = " ++ string "[|" ++ map_sep semi genRecord records ++ string "|]"
  in
  write
    oc
    (string "open Sexplib.Std"
     ++ newline
     ++ typeT
     ++ newline
     ++ string info_record
     ++ newline
     ++ infos
     ++ newline)
;;

let () =
  let ic = open_in Sys.argv.(1) in
  let oc = Sys.argv.(2) in
  Fun.protect ~finally:(fun () -> close_in ic) (fun () -> withJSON ic oc)
;;
