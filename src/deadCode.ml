(***************************************************************************)
(*                                                                         *)
(*   Copyright (c) 2014-2025 LexiFi SAS. All rights reserved.              *)
(*                                                                         *)
(*   This source code is licensed under the MIT License                    *)
(*   found in the LICENSE file at the root of this source tree             *)
(*                                                                         *)
(***************************************************************************)

(** Dead code anlyzing tool. It only reports unused exported values, constructors/record fields
  and methods by default.
  Options can enable reporting of optional arguments always/never used as bad style of code.
  In addition to selecting which reports are to be displayed, the limit of authorized
  occurences needed to be reported can be selected (default is 0).
  It assumes .mli/.mfi are compiled with -keep-locs and .ml/.mf are compiled with -bin-annot.
 *)


open Types
open Typedtree

open DeadCommon


                (********   ATTRIBUTES   ********)

let bad_files_counter = ref 0                 (* unreadable cmti/cmt files *)

let main_files = Hashtbl.create 256   (* names -> paths *)

(* Locations of the variables bound by the value bindings that are currently
   being traversed. A use of such a variable from within the binding that
   defines it is a recursive use. It does not make the variable used. *)
let enclosing_bindings : Lexing.position list ref = ref []


                (********   PROCESSING   ********)


let rec treat_exp exp args =
  match exp.exp_desc with
  | Texp_apply (exp, in_args) ->
      let in_args = Utils.Compat.options_of_args in_args in
      treat_exp exp (in_args @ args)

  | Texp_ident (_, _, {Types.val_loc = {Location.loc_start = loc; _}; _})
  | Texp_field (_, _, {lbl_loc = {Location.loc_start = loc; _}; _}) ->
      DeadArg.register_uses loc args

  | Texp_match _ as exp_desc ->
      let (_, comp_l, val_l, _) = Utils.Compat.get_match_data_exn exp_desc in
      let process_cases l =
        List.iter (fun {c_rhs = exp; _} -> treat_exp exp args) l
      in
      process_cases comp_l;
      process_cases val_l

  | Texp_ifthenelse (_, exp_then, exp_else) ->
      treat_exp exp_then args;
      begin match exp_else with
      | Some exp -> treat_exp exp args
      | _ -> ()
      end

  | _ -> ()


let value_binding super self x =
  let at_eof_saved = !DeadArg.at_eof in
  DeadArg.at_eof := [];
  incr depth;
  let enclosing_bindings_saved = !enclosing_bindings in
  begin match Utils.Compat.get_var_data x.vb_pat.pat_desc with
  | Ok (_, {loc=pat_loc; _}, _) when not pat_loc.Location.loc_ghost ->
      let pat_loc = pat_loc.Location.loc_start in
      enclosing_bindings := pat_loc :: enclosing_bindings_saved;
      begin match x.vb_expr.exp_desc with
      | Texp_ident (_, _, {val_loc; _}) when not val_loc.Location.loc_ghost ->
          let val_loc = val_loc.Location.loc_start in
          VdNode.merge_locs pat_loc val_loc;
          State.get_current ()
          |> DeadObj.add_equal pat_loc val_loc
          |> State.update
      | _ ->
          let exp = x.vb_expr in
          DeadArg.bind pat_loc exp;
          DeadObj.add_var pat_loc exp
      end
  | _ -> ()
  end;

  let r = super.Tast_mapper.value_binding self x in
  enclosing_bindings := enclosing_bindings_saved;
  List.iter (fun f -> f()) !DeadArg.at_eof;
  DeadArg.at_eof := at_eof_saved;
  decr depth;
  r


let structure_item super self i =
  let state = State.get_current () in
  let sections = state.config.sections in
  let open Asttypes in
  begin match i.str_desc with
  | Tstr_type  (_, l) when Config.must_report_section sections.types ->
      List.iter DeadType.tstr l
  | Tstr_module  ({mb_name = {txt = Some txt; _}; _} as mb) ->
      mods := txt :: !mods;
      let modname = State.File_infos.get_modname state.file_infos in
      let path = !mods @ [modname] in
      DeadSign.collect_eq_from_module_alias ~path mb
  | Tstr_class l when Config.must_report_section sections.methods ->
      List.iter DeadObj.tstr l
  | Tstr_include incl_decl ->
      let prev_last_loc = !last_loc in
      DeadSign.collect_from_include incl_decl;
      last_loc := prev_last_loc
  | _ -> ()
  end;
  let r = super.Tast_mapper.structure_item self i in
  begin match i.str_desc with
  | Tstr_module {mb_name = {txt = Some _; _}; _} -> mods := List.tl !mods
  | _ -> ()
  end;
  r


let id_of_var pat_desc =
  (* helper function to extract the var's id in  tpat_var and
     tpat_alias(tpat_any) patterns for all OCaml versions *)
  Utils.Compat.get_var_data pat_desc
  |> Result.to_option
  |> Option.map (fun (id, _, _) -> id)


let pat: type k. Tast_mapper.mapper -> Tast_mapper.mapper -> k general_pattern -> k general_pattern =
 fun super self p ->
  let state = State.get_current () in
  let sections = state.config.sections in
  let pat_loc = p.pat_loc.Location.loc_start in
  let u s =
    register_style pat_loc (Printf.sprintf "unit pattern %s" s)
  in
  if DeadType.is_unit p.pat_type && sections.style.unit_pat then begin
    match p.pat_desc with
      | Tpat_construct _ -> ()
      | Tpat_any -> if state.config.underscore then u "_"
      | Tpat_value tpat_arg ->
        begin match (tpat_arg :> value general_pattern) with
        | {pat_desc=(Tpat_construct _ | Tpat_var _ | Tpat_any); _} -> ()
        | _ -> u "!!pattern!!"
        end
      | var ->
        match id_of_var var with
          | Some id ->
              let txt = Ident.name id in
              if txt = "eta" && p.pat_loc = Location.none then ()
              else if check_underscore txt then u txt
          | None -> u "!!pattern!!"
  end;
  begin match p.pat_desc with
  | Tpat_record (l, _) ->
      List.iter
        (fun (_, lab, _) ->
          #if OCAML_VERSION >= (5, 4, 0)
          (* The type of lab moved in OCaml 5.4 *)
          let lab : Data_types.label_description = lab in
          #else
          let lab : Types.label_description = lab in
          #endif
          let lab_loc = lab.lbl_loc.Location.loc_start in
          DeadType.collect_references lab_loc pat_loc
        )
        l
  | _ -> ()
  end;
  super.Tast_mapper.pat self p


let expr super self e =
  let state = State.get_current () in
  let sections = state.config.sections in
  let rec extra = function
    | [] -> ()
    | (Texp_coerce (_, typ), _, _)::l -> DeadObj.coerce e typ.ctyp_type; extra l
    | _::l -> extra l
  in
  extra e.exp_extra;
  let exp_loc = e.exp_loc.Location.loc_start in
  begin match e.exp_desc with

  | Texp_ident (path, _, _) when Path.name path = "Mlfi_types.internal_ttype_of" ->
      !DeadLexiFi.ttype_of e

  | Texp_ident (_, _, {Types.val_loc; _}) when not val_loc.Location.loc_ghost ->
      let elt_loc = val_loc.Location.loc_start in
      (* A value cannot be referenced from within its own binding unless it is
         recursive. Such a use is not an actual use, as the value can be removed
         along with its recursive calls. *)
      if not (List.mem elt_loc !enclosing_bindings) then
        State.add_use ~elt_kind:`Value ~elt_loc ~use_loc:exp_loc state
        |> State.update

  | (Texp_field (_, _, {lbl_loc = loc; _})
     | Texp_construct (_, {cstr_loc = loc; _}, _))
    when not loc.Location.loc_ghost ->
      let cf_loc = loc.Location.loc_start in
      DeadType.collect_references cf_loc exp_loc

  | Texp_send (e2, Tmeth_name meth) ->
      DeadObj.collect_references ~meth ~call_site:e.exp_loc.Location.loc_start e2
  | Texp_send (e2, Tmeth_val id)
  | Texp_send (e2, Tmeth_ancestor (id, _)) ->
      DeadObj.collect_references ~meth:(Ident.name id) ~call_site:e.exp_loc.Location.loc_start e2


  | Texp_apply (exp, args) ->
      let args = Utils.Compat.options_of_args args in
      if Config.must_report_opt_args state.config then
        treat_exp exp args;
      begin match exp.exp_desc with
      | Texp_ident (_, _, {Types.val_loc; _})
        when val_loc.Location.loc_ghost -> (* The node is due to lookup preparation
            * anticipated in the typedtree, wich is a case we do not want to treat
            * otherwise all object's content would be marked as used at this point... *)
          ()
      | Texp_ident (_, _, {val_type; _}) ->
          DeadObj.arg val_type args
      | _ ->
          DeadObj.arg exp.exp_type args
      end

  | Texp_let (_, [{vb_pat; _}], _)
    when DeadType.is_unit vb_pat.pat_type && sections.style.seq ->
      begin match id_of_var vb_pat.pat_desc with
      | Some id when not (check_underscore (Ident.name id)) -> ()
      | _ ->
          register_style
            vb_pat.pat_loc.Location.loc_start
            "let () = ... in ... (=> use sequence)"
      end

  | Texp_match _ as exp_desc when sections.style.seq ->
      let (_, comp_l, val_l, _) = Utils.Compat.get_match_data_exn exp_desc in
      begin match comp_l, val_l with
      | {c_lhs={pat_desc=Tpat_value v_pat; _} as c_lhs; _}::[], []
        when DeadType.is_unit c_lhs.pat_type ->
          (* split pattern matching for type checking *)
          begin match (v_pat :> value general_pattern) with
          | {pat_desc=Tpat_construct _; _} ->
              register_style
                c_lhs.pat_loc.Location.loc_start
                "let () = ... in ... (=> use sequence)"
          | _ -> ()
          end
      | _ -> ()
      end

  | Texp_let (Asttypes.Nonrecursive,
              [{vb_pat; _}],
              {exp_desc; exp_extra = []; _})
    ->
      let pat_id = id_of_var vb_pat.pat_desc in
      begin match pat_id, exp_desc with
      | Some pat_id, Texp_ident (Path.Pident exp_id, _, _)
          (* let x = ... in y *)
        when pat_id = exp_id (* x = y *)
             && sections.style.binding
             && check_underscore (Ident.name pat_id)
        ->
          let loc = vb_pat.pat_loc.loc_start in
          register_style loc "let x = ... in x (=> useless binding)"
      | _ -> ()
      end

  | Texp_pack mod_expr -> DeadMod.apply_by_requirement mod_expr

  | _ -> ()
  end;
  super.Tast_mapper.expr self e


(* Parse the AST *)
let collect_references =                          (* Tast_mapper *)
  let super = Tast_mapper.default in
  let wrap f loc self x =
    let l = !last_loc in
    let ll = (loc x).Location.loc_start in
    if ll <> Lexing.dummy_pos then last_loc := ll;
    let prev_last_class = !DeadObj.last_class in
    let r = f self x in
    DeadObj.last_class := prev_last_class;
    last_loc := l;
    r
  in

  let expr = wrap (expr super) (fun x -> x.exp_loc) in
  let pat: 'k. Tast_mapper.mapper -> 'k general_pattern -> 'k general_pattern =
    fun m p -> wrap (pat super) (fun x -> x.pat_loc) m p
  in
  let structure_item = wrap (structure_item super) (fun x -> x.str_loc) in
  let value_binding = wrap (value_binding super) (fun x -> x.vb_expr.exp_loc) in
  let module_expr =
    wrap
      (fun self x -> DeadMod.expr x; super.Tast_mapper.module_expr self x)
      (fun x -> x.mod_loc)
  in
  let module_type =
    wrap
      (fun self x -> DeadMod.type_ x; super.Tast_mapper.module_type self x)
      (fun x -> x.mty_loc)
  in
  let class_structure =
    (fun self x ->
     DeadObj.class_structure x; super.Tast_mapper.class_structure self x)
  in
  let class_field =
    (fun self x ->
     DeadObj.class_field x;
     super.Tast_mapper.class_field self x)
  in
  let class_field = wrap class_field (fun x -> x.cf_loc) in
  let typ =
    (fun self x ->
     !DeadLexiFi.type_ext x; super.Tast_mapper.typ self x)
  in
  let type_declaration self x =
    !DeadLexiFi.type_decl x;
    super.Tast_mapper.type_declaration self x
  in
  Tast_mapper.{ super with
                structure_item;
                expr; pat; value_binding;
                module_expr; module_type;
                class_structure; class_field;
                typ; type_declaration
              }


let regabs state =
  let fn = State.File_infos.get_sourcepath state.State.file_infos in
  hashtbl_add_unique_to_list abspath (Utils.Filepath.unit fn) fn;
  if !DeadCommon.declarations then
    hashtbl_add_unique_to_list main_files (Utils.Filepath.unit fn) ()


let read_interface export_collector state =
  regabs state;
  if Config.must_report_main state.config then
    let module_id =
      State.File_infos.get_modname state.file_infos
    in
    let path = [module_id] in
    export_collector ~path;
    last_loc := Lexing.dummy_pos


(* Merge a location's references to another one's *)
let assoc elt_kind loc1 loc2 (state : State.t) =
  let fn1 = loc1.Lexing.pos_fname
  and fn2 = loc2.Lexing.pos_fname in
  let sourceunit = State.File_infos.get_sourceunit state.file_infos in
  let is_implem fn = fn.[String.length fn - 1] <> 'i' in
  let is_exported loc =
    (* An exported location is either:
          1. already encountered and stored as exported,
          2. coming from a .mli,
          3. coming from another compilation unit
       There exists cases where elements found in the current unit's .mli
       are not stored as exported (e.g. types with an explicit equation).
    *)
    let fn = loc.Lexing.pos_fname in
    State.is_exported_declaration ~elt_kind ~elt_loc:loc state
    || not (is_implem fn)
    || Utils.Filepath.unit fn <> sourceunit
  in
  let merge_internal_uses (state : State.t) =
    if state.config.internal && is_implem fn1 && String.equal fn1 fn2 then
      (* loc1 is an alias for loc2 *)
      State.add_alias ~elt_kind ~orig_loc:loc2 ~alias_loc:loc1 state
    else state
  in
  let propagate_exported_uses state =
    let loc1_is_exported = is_exported loc1 in
    let loc2_is_exported = is_exported loc2 in
    if loc1_is_exported && loc2_is_exported then
      (* loc1 is used by requirement at loc2 *)
      State.add_use ~elt_kind ~elt_loc:loc1 ~use_loc:loc2 state
    else if loc1_is_exported then
      (* loc1 is an exported version of loc2 *)
      State.add_alias ~elt_kind ~orig_loc:loc1 ~alias_loc:loc2 state
    else if loc2_is_exported then
      (* loc2 is an exported version of loc1 *)
      State.add_alias ~elt_kind ~orig_loc:loc2 ~alias_loc:loc1 state
    else state
  in
  if fn1 <> _none && fn2 <> _none && loc1 <> loc2 then
    merge_internal_uses state
    |> propagate_exported_uses
  else state


let clean elt_kind elt_loc (state : State.t) =
  let sourceunit = State.File_infos.get_sourceunit state.file_infos in
  let fn = elt_loc.Lexing.pos_fname in
  if (fn.[String.length fn - 1] <> 'i' && Utils.Filepath.unit fn = sourceunit) then
    State.remove_uses ~elt_kind ~elt_loc state
  else state

let process_dependencies elt_kind loc_dep state =
  let state =
    List.fold_left
      (fun state (loc1, loc2) -> assoc elt_kind loc1 loc2 state)
      state
      loc_dep
  in
  let has_interface =
    match state.file_infos.cm_infos with
    | Cmti _ | Cmt {sign = Some _; _} -> true
    | _ -> false
  in
  if has_interface then
    List.fold_left
      (fun state (loc1, loc2) ->
        clean elt_kind loc1 state
        |> clean elt_kind loc2
      )
      state
      loc_dep
  else state

let eof loc_dep state =
  DeadArg.eof ();
  let state =
    state
    |> process_dependencies `Value loc_dep
    |> process_dependencies `Ctor_field !DeadType.dependencies
    |> State.reset_local_path_aliases
    |> DeadCommon.VdNode.eof
  in
  DeadObj.eof ();
  DeadSign.eof ();
  DeadType.dependencies := [];
  state


(* Starting point *)
let load_file fn state =
  let report_error err =
    if state.State.config.verbose then
      Printf.eprintf "ERROR: %s\n%!" err;
    incr bad_files_counter
  in
  let init_and_continue state fn f =
    match State.change_file state fn with
    | Error msg ->
      report_error msg;
      state
    | Ok state ->
        State.update state;
        f state;
        (* TODO: stateful computations should take and return the state when possible *)
        State.get_current ()
  in
  let process_interface fn state =
    last_loc := Lexing.dummy_pos;
    if state.State.config.verbose then
      Printf.eprintf "Scanning interface from %s\n%!" fn;
    init_and_continue state fn (fun state ->
    match state.file_infos.cm_infos with
    | Neither -> report_error (fn ^ ": missing signature")
    | Cmti {sign; _} | Cmt {sign = Some sign; _} ->
        let export_collector = DeadSign.collect_export_from_signature sign in
        read_interface export_collector state
    | Cmt {strc; _} ->
        let export_collector = DeadSign.collect_export_from_structure strc in
        read_interface export_collector state
    )
  in
  let process_implementation fn state =
    last_loc := Lexing.dummy_pos;
    if state.State.config.verbose then
      Printf.eprintf "Scanning implementation from %s\n%!" fn;
    init_and_continue state fn (fun state ->
    match state.file_infos.cm_infos with
    | Neither | Cmti _ -> report_error (fn ^ ": missing structure")
    | Cmt {strc; location_dependencies; _} ->
        regabs state;
        let prepare (loc1, loc2) (state : State.t) =
          VdNode.merge_locs ~force:true loc2 loc1;
          let orig_loc, alias_loc =
            (* For objects, the orig_loc is the 1st declaration. If a location
               is outside and the other inside the current file, then the one
               outside is the original. If both come from the same file, then
               the earliest one is the original.
            *)
            let in_same_file = String.equal loc1.pos_fname loc2.pos_fname in
            let is_curr_file fn =
              let curr = State.File_infos.get_sourcepath state.file_infos in
              String.ends_with ~suffix:fn curr
            in
            if not in_same_file && is_curr_file loc2.pos_fname
              || in_same_file && loc2 > loc1
            then loc1, loc2
            else loc2, loc1
          in
          DeadObj.add_equal alias_loc orig_loc state
        in
        let state =
          List.fold_left (fun state locs -> prepare locs state)
            state
            location_dependencies
        in
        State.update state;
        collect_references.Tast_mapper.structure collect_references strc
        |> ignore;
        let state = State.get_current () in
        let loc_dep =
          if Config.must_report_section state.config.sections.exported_values then
            let sourceunit =
              State.File_infos.get_sourceunit state.file_infos
            in
            let in_sourceunit (pos : Lexing.position) =
              String.equal (Utils.Filepath.unit pos.pos_fname) sourceunit
            in
            List.filter_map
              (fun (loc1, loc2) ->
                 if in_sourceunit loc1 || in_sourceunit loc2 then
                   Some (loc1, loc2)
                 else None
              )
              location_dependencies
          else []
        in
        eof loc_dep state
        |> State.update
    )
  in
  let exclude filepath = Config.is_excluded filepath state.State.config in
  match Utils.Filepath.kind ~exclude fn with
  | Cmti when !DeadCommon.declarations -> process_interface fn state
  | Cmt_with_mli -> process_implementation fn state
  | Cmt_without_mli ->
      process_interface fn state
      |> process_implementation fn
  | Dir ->
      (* TODO : better error handling *)
      failwith ("Internal error : Unexpected directory "
                ^ fn ^ ". Only .cmti and .cmt are expected")
  | _ -> state


                (********   REPORTING   ********)

(* Prepare the list of opt_args for report *)
let analyze_opt_args () =
  DeadArg.eocb ();
  let dec_loc loc =
    (* Is the location among the analyzed code and not part of a module type *)
    Hashtbl.mem main_files (Utils.Filepath.unit loc.Lexing.pos_fname)
    && not (Hashtbl.mem DeadCommon.implicit_decs loc)
  in
  let all = ref [] in
  let opt_args_tbl = Hashtbl.create 256 in

  let analyze = fun opt_arg_use ->
    let builddir = opt_arg_use.builddir in
    let loc = opt_arg_use.decl_loc in
    let lab = opt_arg_use.label in
    let slot =
      try Hashtbl.find opt_args_tbl (builddir, loc, lab)
      with Not_found ->
        let r = {with_val = []; without_val = []} in
        if dec_loc loc then begin
          all := (builddir, loc, lab, r) :: !all;
          Hashtbl.add opt_args_tbl (builddir, loc, lab) r
        end;
        r
    in
    let call_site = opt_arg_use.use_loc in
    if opt_arg_use.has_val then slot.with_val <- call_site :: slot.with_val
    else slot.without_val <- call_site :: slot.without_val
  in

  List.iter analyze !opt_args;
  List.iter                   (* Remove call sites accounted more than once for the same element *)
    (fun (_, _, _, slot) ->
      slot.with_val     <- List.sort_uniq compare slot.with_val;
      slot.without_val  <- List.sort_uniq compare slot.without_val)
    !all;
  !all


let report_opt_args s l =
  let state = State.get_current () in
  let opt =
    if s = "NEVER" then state.config.sections.optn
    else state.config.sections.opta
  in
  let rec report_opt_args nb_call =
    let l = List.filter
        (fun (_, _, _, slot, ratio, _) -> let ratio = 1. -. ratio in
          match  opt with
          | Off ->
              (* TODO: better error handling *)
              failwith "Trying to report a deactivated opt args section"
          | On -> ratio >= 1. && nb_call = 0
          | Threshold {threshold = Both (_, percentage); _} ->
              ratio >= percentage && check_length nb_call slot
          | Threshold {threshold = Percent percentage as threshold; _} ->
              let percent = percent threshold in

              ratio >= percent nb_call
              && (percentage >= 1. || ratio < (percent (nb_call - 1))))
      @@ List.map
        (fun (builddir, loc, lab, slot) ->
          let l = if s = "NEVER" then slot.with_val else slot.without_val in
          let total = List.length slot.with_val + List.length slot.without_val in
          let ratio = float_of_int (List.length l) /. float_of_int total
          in (builddir, loc, lab, l, ratio, total))
        l
      |> List.fast_sort (fun (builddir1, loc1, lab1, slot1, _, _) (builddir2, loc2, lab2, slot2, _, _) ->
          let fn1 = Utils.Filepath.concat builddir1 loc1.Lexing.pos_fname in
          let fn2 = Utils.Filepath.concat builddir2 loc2.Lexing.pos_fname in
          compare (fn1, loc1, lab1, slot1) (fn2, loc2, lab2, slot2))
    in

    let change =
      let loc =
        match l with
        | (_, loc, _, _, _, _)::_ -> loc
        | _ -> !last_loc
      in
      dir (DeadCommon.abs loc)
    in

    let pretty_print = fun (builddir, loc, lab, slot, ratio, total) ->
      if change (DeadCommon.abs loc) then print_newline ();
      let fn = Utils.Filepath.concat builddir loc.Lexing.pos_fname in
      prloc ~fn loc; print_string ("?" ^ lab);
      if ratio <> 0. then begin
        Printf.printf "   (%d/%d calls)" (total - List.length slot) total;
        if Config.must_report_call_sites opt then print_string "  Exceptions:"
      end;
      print_newline ();
      if Config.must_report_call_sites opt then begin
        List.iter (pretty_print_call ()) slot;
        if nb_call <> 0 then print_newline ()
      end
    in

    let continue nb_call =
      match opt with
      | Off | On -> false
      | Threshold {threshold = Both (exceptions, _); _} ->
          nb_call < exceptions
      | Threshold {threshold = Percent percentage as threshold; _} ->
          percent threshold nb_call > percentage
    in
    let s =
      (if nb_call > 0 then "OPTIONAL ARGUMENTS: ALMOST "
      else "OPTIONAL ARGUMENTS: ") ^ s
    in
    report s ~opt l continue nb_call pretty_print report_opt_args;

  in report_opt_args 0


let report_style () =
  section "CODING STYLE";
  if !style <> [] then begin
    style := List.fast_sort compare !style;
    let change =
      let (fn, _, _) = List.hd !style in
      dir fn
    in
    List.iter (fun (fn, l, s) ->
      if change fn then print_newline ();
      prloc ~fn l;
      print_endline s)
    !style;
  end;
  print_newline ()
  |> separator


(* Option parsing and processing *)
let run_analysis state =
  let process_file state filename =
    let state = load_file filename state in
    State.update state;
    state
  in
  Printf.eprintf "Scanning files...\n%!";
  Utils.StringSet.elements state.State.config.paths_to_analyze
  |> List.rev
  |> List.fold_left
    process_file
    state

let () =
try
    let config = Config.parse_cli () in
    let state = State.init config in
    if config.lexifi then DeadLexiFi.set_hooks ();
    let state = run_analysis state in
    let run_on_references_only state =
      DeadCommon.declarations := false;
      let no_style_config = Config.update_style "-all" state.State.config in
      let state = State.update_config no_style_config state in
      let state =
        Utils.StringSet.fold
          load_file
          state.config.references_paths
          state
      in
      State.update_config config state
    in
    let state = run_on_references_only state in

    Printf.eprintf " [DONE]\n\n%!";

    let _report_bad_files =
      let bad_files_count = !bad_files_counter in
      if bad_files_count > 0 && not state.State.config.verbose then
        let file_string = if bad_files_count = 1 then "file" else "files" in
        Printf.eprintf
          "*** WARNING: %d %s cannot be read. Run with `--verbose` for more details.\n\n%!"
          bad_files_count
          file_string;
    in

    DeadObj.eocb ();
    let state =
      !DeadLexiFi.prepare_report state
      |> State.prepare_report
    in
    Report.report_main_sections state;
    let sections = state.config.sections in
    if Config.must_report_opt_args state.config then begin
      let tmp = analyze_opt_args () in
      if Config.must_report_section sections.opta then report_opt_args "ALWAYS" tmp;
      if Config.must_report_section sections.optn then report_opt_args "NEVER" tmp
    end;
    let style = sections.style in
    if style.opt_arg || style.unit_pat || style.seq || style.binding then
      report_style ();
  with exn ->
    Location.report_exception Format.err_formatter exn;
    exit 2
