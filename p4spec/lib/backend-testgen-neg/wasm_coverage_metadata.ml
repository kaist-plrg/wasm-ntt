module Phase = Wasm_phase

(* Branch ids in a coverage file number the premises of one specification, so
   a coverage file is only meaningful with the specification it was made with. *)
type spec_identity = { spec_digest : string; reference_commit : string }

(* Schemas 1 to 3 had no specification identity. *)
let schema = 4
let validation_oracle = "phase-direct"
let instantiation_oracle = "phase-direct-roots"
let invocation_oracle = "phase-direct"

let metadata_path coverage = coverage ^ ".meta.json"
let temporary_path coverage = metadata_path coverage ^ ".tmp"

let error format =
  Format.kasprintf (fun message -> Phase.CoverageMetadataError message) format

let read_file path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let spec_identity_of_files paths =
  let buffer = Buffer.create 65536 in
  List.iter
    (fun path ->
      let contents = read_file path in
      Buffer.add_string buffer (Filename.basename path);
      Buffer.add_char buffer '\000';
      Buffer.add_string buffer (string_of_int (String.length contents));
      Buffer.add_char buffer '\000';
      Buffer.add_string buffer contents)
    paths;
  { spec_digest = "md5:" ^ Digest.to_hex (Digest.string (Buffer.contents buffer));
    reference_commit = Wasm_interface.Upstream.commit }

let validate_relations phase relations =
  let relation = Config.coverage_relation phase in
  if relations = [ relation ] then Ok ()
  else
    Error
      (error "coverage metadata relation mismatch: expected %s but found %s"
         relation
         (String.concat ", " relations))

let oracle_of_phase = function
  | Config.Validation -> validation_oracle
  | Config.Instantiation -> instantiation_oracle
  | Config.Invocation -> invocation_oracle

let json_of_metadata ~spec phase =
  let relation = `String (Config.coverage_relation phase) in
  let relations =
    match phase with
    | Config.Validation -> ("coverage_relation", relation)
    | Config.Instantiation | Config.Invocation ->
        ("coverage_relations", `List [ relation ])
  in
  `Assoc
    [ ("schema", `Int schema);
      ("phase", `String (Config.string_of_wasm_phase phase));
      relations;
      ("oracle", `String (oracle_of_phase phase));
      ("spec_digest", `String spec.spec_digest);
      ("reference_commit", `String spec.reference_commit) ]

let remove_if_present path =
  try
    if Sys.file_exists path && not (Sys.is_directory path) then Sys.remove path
  with Sys_error _ -> ()

let write ~spec ~phase coverage =
  let path = metadata_path coverage in
  let temporary = temporary_path coverage in
  let completed = ref false in
  Fun.protect
    ~finally:(fun () -> if not !completed then remove_if_present temporary)
    (fun () ->
      try
        let channel = open_out_bin temporary in
        Fun.protect
          ~finally:(fun () -> close_out_noerr channel)
          (fun () ->
            Yojson.Safe.pretty_to_channel channel
              (json_of_metadata ~spec phase));
        Sys.rename temporary path;
        completed := true;
        Ok ()
      with
      | Sys_error message ->
          Error (error "cannot write coverage metadata %s: %s" path message)
      | Unix.Unix_error (code, _, _) ->
          Error
            (error "cannot write coverage metadata %s: %s" path
               (Unix.error_message code))
      | exception_ ->
          Error
            (error "cannot write coverage metadata %s: %s" path
               (Printexc.to_string exception_)))

let field name fields =
  match List.assoc_opt name fields with
  | Some value -> Ok value
  | None -> Error (error "coverage metadata is missing field %S" name)

let string_field name fields =
  match field name fields with
  | Ok (`String value) -> Ok value
  | Ok _ -> Error (error "coverage metadata field %S must be a string" name)
  | Error error -> Error error

let int_field name fields =
  match field name fields with
  | Ok (`Int value) -> Ok value
  | Ok _ -> Error (error "coverage metadata field %S must be an integer" name)
  | Error error -> Error error

let string_list_field name fields =
  match field name fields with
  | Ok (`List values) ->
      let rec collect reversed = function
        | [] -> Ok (List.rev reversed)
        | `String value :: rest -> collect (value :: reversed) rest
        | _ ->
            Error
              (error
                 "coverage metadata field %S must be an array of strings" name)
      in
      collect [] values
  | Ok _ ->
      Error
        (error "coverage metadata field %S must be an array of strings" name)
  | Error error -> Error error

let exact_fields expected fields =
  let names = List.map fst fields |> List.sort String.compare in
  if names = List.sort String.compare expected then Ok ()
  else
    Error
      (error "coverage metadata must contain exactly %s"
         (String.concat ", " expected))

let parse_phase fields =
  Result.bind (string_field "phase" fields) (fun phase_text ->
      match Config.wasm_phase_of_string phase_text with
      | Ok phase -> Ok phase
      | Error message -> Error (error "coverage metadata has %s" message))

let identity_fields = [ "spec_digest"; "reference_commit" ]

let validate_schema fields =
  Result.bind (int_field "schema" fields) (fun found ->
      if found = schema then Ok ()
      else
        Error (error "coverage metadata schema must be %d (found %d)" schema found))

let validate_spec ~spec fields =
  Result.bind (string_field "spec_digest" fields) (fun spec_digest ->
      Result.bind (string_field "reference_commit" fields)
        (fun reference_commit ->
          if not (String.equal spec_digest spec.spec_digest) then
            Error
              (error
                 "coverage metadata specification mismatch: the coverage file \
                  was made with specification %s but this specification is %s"
                 spec_digest spec.spec_digest)
          else if not (String.equal reference_commit spec.reference_commit) then
            Error
              (error
                 "coverage metadata reference interpreter mismatch: the \
                  coverage file was made with %s but this build has %s"
                 reference_commit spec.reference_commit)
          else Ok ()))

let validate_oracle phase fields =
  Result.bind (string_field "oracle" fields) (fun oracle ->
      let expected = oracle_of_phase phase in
      if String.equal oracle expected then Ok ()
      else
        Error
          (error "coverage metadata oracle mismatch: expected %s but found %s"
             expected oracle))

let validate_fields phase fields =
  let relation_field =
    match phase with
    | Config.Validation -> "coverage_relation"
    | Config.Instantiation | Config.Invocation -> "coverage_relations"
  in
  let relations () =
    match phase with
    | Config.Validation ->
        Result.map
          (fun relation -> [ relation ])
          (string_field relation_field fields)
    | Config.Instantiation | Config.Invocation ->
        string_list_field relation_field fields
  in
  Result.bind
    (exact_fields
       ([ "schema"; "phase"; relation_field; "oracle" ] @ identity_fields)
       fields)
    (fun () ->
      Result.bind (relations ()) (fun relations ->
          Result.bind (validate_relations phase relations) (fun () ->
              validate_oracle phase fields)))

let validate ~spec ~phase coverage =
  let path = metadata_path coverage in
  let parsed =
    try Ok (Yojson.Safe.from_file path) with
    | Sys_error message ->
        Error
          (error "coverage metadata is missing or unreadable at %s: %s" path
             message)
    | Yojson.Json_error message ->
        Error
          (error "coverage metadata at %s is malformed JSON: %s" path message)
    | exception_ ->
        Error
          (error "cannot read coverage metadata %s: %s" path
             (Printexc.to_string exception_))
  in
  Result.bind parsed (function
    | `Assoc fields ->
        Result.bind (parse_phase fields) (fun actual_phase ->
            if actual_phase <> phase then
              Error
                (error
                   "coverage metadata phase mismatch: requested %s but found %s"
                   (Config.string_of_wasm_phase phase)
                   (Config.string_of_wasm_phase actual_phase))
            else
              (* The schema comes first so that a file written before the
                 specification identity existed is reported as an old file. *)
              Result.bind (validate_schema fields) (fun () ->
                  Result.bind (validate_fields phase fields) (fun () ->
                      validate_spec ~spec fields)))
    | _ -> Error (error "coverage metadata must be a JSON object"))
