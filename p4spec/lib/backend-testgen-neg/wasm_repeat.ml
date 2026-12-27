open Domain.Lib

type entry = {
  seeds : string list;
  first_fuel : int;
  mutable kept : int;
  digests : (string, unit) Hashtbl.t;
}

type t = { hits : int; mutable entries : entry IIdMap.t }

let create ~hits = { hits; entries = IIdMap.empty }
let hits t = t.hits
let enabled t = t.hits > 0

let record_first_hit t ~iid ~fuel ~seeds ~digest =
  if enabled t && seeds <> [] && not (IIdMap.mem iid t.entries) then (
    let digests = Hashtbl.create 8 in
    Option.iter (fun digest -> Hashtbl.replace digests digest ()) digest;
    t.entries <-
      IIdMap.add iid { seeds; first_fuel = fuel; kept = 0; digests } t.entries)

let tracked t ~iid = IIdMap.mem iid t.entries

let wants t ~iid =
  match IIdMap.find_opt iid t.entries with
  | Some entry -> entry.kept < t.hits
  | None -> false

(* In the fuel of its first hit the visit that hit the premise goes on, so a
   revisit only starts from the next fuel and no premise is visited twice in
   one fuel *)
let targets t ~fuel =
  if not (enabled t) then []
  else
    IIdMap.fold
      (fun iid entry targets ->
        if entry.first_fuel <> fuel && entry.kept < t.hits then
          (iid, entry.seeds) :: targets
        else targets)
      t.entries []
    |> List.rev

type admission = Admit | Duplicate | Quota | Untracked

let admission t ~iid ~digest =
  match IIdMap.find_opt iid t.entries with
  | None -> Untracked
  | Some entry ->
      if entry.kept >= t.hits then Quota
      else if Hashtbl.mem entry.digests digest then Duplicate
      else Admit

let commit t ~iid ~digest =
  match IIdMap.find_opt iid t.entries with
  | None -> 0
  | Some entry ->
      Hashtbl.replace entry.digests digest ();
      entry.kept <- entry.kept + 1;
      entry.kept

let saved t ~iid =
  match IIdMap.find_opt iid t.entries with
  | Some entry -> entry.kept
  | None -> 0

let total_saved t = IIdMap.fold (fun _ entry sum -> sum + entry.kept) t.entries 0

let digest_of_module value =
  Lang.Il.Print.string_of_value value |> Digest.string |> Digest.to_hex
