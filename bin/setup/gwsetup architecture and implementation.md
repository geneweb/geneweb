# gwsetup architecture and implementation

22 déc. 2026 · @Henri

gwsetup now describes every operation as a *plan* of steps, shows that plan on a confirmation page protected by a single-use token, runs it as a background *job* in its own process, and reports the outcome on one of two generic result pages. This document describes that design as implemented on top of geneweb/master (`24309df`).

## Overview

The refactor is a series of nine commits on `bin/setup` plus one commit in `lib/util`: 66 files changed, +2 360 / −1 459 lines.

| Commit | Branch | Content |
| --- | --- | --- |
| `4b30719` | setup-fixes | stale form options removed, request values escaped, delete and cleanup guarded |
| `43f6994` | setup-forms | forms aligned with the tools’ options, English fallback in the lexicon, `check_forms.sh` |
| `efbb18f` | setup-cmd | `SetupCmd` plans, option whitelist, `%X` confirmation |
| `f07fbab` | setup-results | `result_ok` / `result_err`, shared head, rename confirmation, 30 templates removed |
| `455cf00` | setup-jobs | background jobs, job page, stop, rescue, per-base lock |
| `e6922f1` | setup-menu | single menu, richer list of bases, next steps |
| `23902ec` | setup-extras | `GW_PROGRESS` in `ProgrBar` and `Console` (lib/util) |
| `ccb7ac0` | setup-extras | run token, gwc `-bnotes` and `-reindex`, progress on the job page |
| `4d10520` | setup-extras | reindex button label |

After the refactor, `setup.ml` has 2 274 lines, the new `setupCmd.ml` 466, and `statics/lang/` 38 `.htm` templates (61 before).

## Request flow

Every operation takes the same path: form, check, confirmation, run request, background job, result page.

*Diagram: The confirmation page shows the plan that the job runs (request flow · from the form to the result page)*

+ Form · \<tool>.htm, opt=check
+ Check · \<tool>\_check
+ Confirmation · %X plan, %T token
+ Run request · POST, with\_token
+ launch · base lock, Job.create
+ Runner · gwsetup -job \<dir>
+ Job page · job?id=\<id>
+ Result page · result\_ok / result\_err
+ once done exists · reads gwsetup\_jobs/\<id>/ every 3 s
+ plan conf, shown
+ same plan, run
+ Form → Check
+ Check → Confirmation
+ Confirmation → Run request
+ Run request → launch: valid token
+ launch → Runner
+ Runner → Job page
+ Job page → Result page

The check and the confirmation answer the same GET (`opt=check`); errors found there go to `result_err.htm` before anything runs. The run request is the POST of the confirmation form, accepted only with its unused token. From there, the request process only creates the job and starts the runner: the job page and the result page are later requests that read the job’s files. Delete and rename skip the job: they run inside the run request and show their result directly.

## Components

The split is deliberate: `SetupCmd` knows nothing of HTTP, templates or the request, so it compiles and runs on its own and can be tested in isolation; `setup.ml` turns requests into plans and plans into pages.

| Part | Role |
| --- | --- |
| `bin/setup/setupCmd.ml` | `Command` (a tool invocation, printable as a shell line), `step` and `plan`, `execute`, `form_fields`, and `Job` (background jobs on disk) |
| `bin/setup/setup.ml` | HTTP entry (`setup`, `setup_comm_ok`), template engine (`copy_from_stream`, macros), checks of each operation, `plan conf`, job pages, result pages, the runner entry `gwsetup -job <dir>` |
| `statics/lang/*.htm` | forms (one per tool), confirmation pages, `head.htm`, `result_ok.htm`, `result_err.htm`, `result_foot.htm`, `job.htm`, `jobs.htm`, menu `welcome.htm` |
| `statics/lang/lexicon.txt` | translations; a missing key falls back to the derived language, then to English |
| `statics/setup.css` | styles, included by templates with `%fsetup.css;` |
| `lib/util/progrBar.ml`, `console.ml` | progress bars of the tools; they also write `$GW_PROGRESS` |
| `bin/setup/check_forms.sh` | checks that every form field is an option of its tool |

### SetupCmd at a glance

```ocaml
module Command : sig
  type t
  val make : output:string -> path:string -> args:string list -> t
  val with_output : string -> t -> t
  val pp : Format.formatter -> t -> unit      (* POSIX-quoted shell line *)
  val run : ?on_start:(int -> unit) -> append:bool -> t -> Unix.process_status
  val is_failure : Unix.process_status -> bool
end

type step =
  | Run of { cmd : Command.t; ok : int list }  (* accepted exit codes *)
  | Mkdir of string | Rename of string * string
  | Remove_tree of string | Remove_file of string

type plan = step list

val execute :
  ?check:(Unix.process_status -> Unix.process_status) -> ?append:bool ->
  ?on_step:(int -> int option -> unit) -> plan -> Unix.process_status * plan
(* stops at the first failure; returns the status and the steps not run *)

val form_fields : read:(string -> string option) -> string -> string list

module Job : sig
  type t = { comm; env; kind; bases; plan; rescue; win_out }
  type state = Running of { step; started; tool } | Done of { code; failed; secs }
  val create : root:string -> t -> string * string   (* id, dir *)
  val launch : exe:string -> string -> unit
  val run : string -> unit                           (* the runner *)
  val detach : unit -> unit
  val state : string -> state
  val progress : string -> (string * int * int) option
  val stop : string -> unit
  val list : string -> (string * t * state) list
  val prune : ?keep:int -> string -> unit
end
```

## Plans, steps and the option whitelist

One function, `plan conf`, computes what an operation does from `conf.comm` and the request; the confirmation page prints it (`%X`) and the job runs it, so the commands shown are the commands run.

### Plans per operation

| `conf.comm` | Plan |
| --- | --- |
| gwc | `gwc -bd <bases> [-bnotes v] <args>`: `-bnotes` is moved before the files it applies to |
| reindex | `gwc -bd <bases> -reindex <base>` |
| ged2gwb | `ged2gwb -bd <bases> -fne '""' <args>` |
| gwfixbase | `gwfixbase -bd <bases> [-apply] <args>`: `-apply` unless `-dry-run` is checked |
| gwu, gwb2ged, consang, update\_nldb, cache\_files, connex, anoma, gwdiff | `<tool> -bd <bases> <args>` |
| cleanup, cleanup\_1 | `mkdir -p <tmp>`, `gwu b -o <tmp>/gwsetup_b.gw`, `mkdir -p old`, `rm -rf old/b.gwb`, `mv b.gwb old/b.gwb`, `gwc <gw> -nofail -o b`, `rm -f` the `.gw` and `.gwo` |
| merge, merge\_1 | `mkdir -p <tmp>`, one `gwu` per base (exit 0 or 1 accepted), `gwc -f -o out gw1 -sep gw2 …`, removal of the temporary files |
| delete, delete\_1 | `rm -rf <base>.gwb` for each selected existing base |

`<tmp>` is `<bases>/gwsetup_tmp`: temporary files have fixed, base-derived names so that the confirmation page shows the very paths the job will use. `tool` adds `-bd` and the absolute path of the binary; every `Run` writes to `comm.log`, redirected to the job’s log when the job is created.

`Command.pp` quotes arguments the POSIX way, so a line on the confirmation page can be pasted into a terminal as it is. Rename is the one operation not expressed as a plan, because the paths it moves depend on the layout of each base; its result page lists the renamings actually done.

### Arguments from the request

`parameters` turns the request into arguments: a field `x=on` becomes `-x`, `x=v` becomes `-x v`, `anon` is the positional argument, and `key1`, `key2`… give `-key A -key B` (only for the repeatable `key`, `sn`, `sep` and `o`, since an option may itself end with a digit, as `-invalid-utf8`).

Before that, `allowed_env` keeps only the fields of the tool’s form. `SetupCmd.form_fields` reads the `name=` attributes of the form templates, following `%f<file>;` includes, plus `anon`, `lang`, `opt` and `o`. The whitelist is therefore always in step with the forms. A field outside it is dropped and logged in `gwsetup.log`.

| `conf.comm` | Forms read for the whitelist |
| --- | --- |
| gwc | `gwc.htm`, `simple.htm` |
| ged2gwb | `ged2gwb.htm`, `simple.htm` |
| gwfixbase | `gwfix.htm` |
| any other | `<comm>.htm` (and the files it includes) |

## Jobs

A job is a plan run by a process of its own, `gwsetup -job <dir>`, so that a long operation neither times the browser out nor blocks gwsetup. Everything about a job lives in its directory, because on Windows each HTTP request is served by a new process and nothing survives in memory.

### Files of a job

Jobs live in `gwsetup_jobs/<id>/`, next to `comm.log` (gwsetup’s working directory). The id is `<yyyymmdd-hhmmss>-<comm>-<n>`.

| File | Written by | Content |
| --- | --- | --- |
| `job` | gwsetup, at creation | a header line, then the `Job.t` value with `Marshal` |
| `log` | the runner and the tools | the `$ command` line of each step and the tools’ output |
| `pid` | the runner | its pid |
| `step` | the runner | `<index> <start time> <pid of the current tool or 0>` |
| `progress` | the tools | `<label>\t<done>\t<total>`, see the next section |
| `done` | the runner, or `Job.stop` | `<exit code> <failed step or -1> <duration>` |

`Job.t` holds `comm`, the request `env` (to rebuild the result page), the result `kind`, the `bases` involved, the `plan`, the `rescue` plans and `win_out`. The header line contains a digest of the executable path, its mtime and size: `load` returns `None` for a job written by another build, since `Marshal` does not check types.

### Lifecycle

1. `launch` (in setup.ml) refuses the job if a running job shares a base with it (`job_bases`: `anon`, `o` and the selected bases that are valid names), prunes old jobs (`prune ~keep:50`, ended jobs only), then `Job.create` and `Job.launch`.
2. `Job.launch` starts `gwsetup -job <dir>` with stdin from the null device and stdout/stderr appended to `log`. On Unix, the runner forks at once in `Job.detach` and its first process exits; gwsetup waits for that first process, so no zombie is left. The child calls `setsid` and leads its own process group.
3. The runner (`Job.run`) writes `pid`, sets `GW_PROGRESS=<dir>/progress`, and executes the plan with `append:true`. Before each step it writes `step` and removes `progress`; when the tool is started it writes `step` again with the tool’s pid.
4. On failure at step *i*, it runs the rescue plans whose trigger is `Some i` or `None`, in order, then writes `done`.
5. `job?id=<id>` shows the progress page while `done` is absent and the runner is alive, then the result page built from `env` and `kind`.

A runner that died without writing `done` is detected on Unix with `kill pid 0` and reported as failed at its current step. On Windows, which has no signal 0, such a job stays “running”.

### Stop and rescue

`job_stop` calls `Job.stop`. On Unix it sends SIGTERM to the runner’s process group (`kill (-pid)`), which reaches the tool and anything the tool started; on Windows it terminates the runner and the current tool by pid. It then waits 0.5 s, runs the rescue plans of the current step itself (the runner can no longer do it), and writes `done` with exit code 143.

| Operation | Rescue |
| --- | --- |
| cleanup | if the `gwc` step fails: `rm -rf b.gwb`, `mv old/b.gwb b.gwb`; on any failure: remove the temporary `.gw` and `.gwo` |
| merge | on any failure: remove the temporary `.gw` and `.gwo` of every base |
| others | none |

### Windows

Exit codes of the tools are not trusted on Windows (`infer_rc`). For a job whose kind is `base`, `win_out` names the `.gwb` the job creates, and only the last `Run` step of the plan is judged by its existence. Earlier steps (the `gwu` of merge) keep their real exit code; before this change every step was judged by the output base, so merge always failed on Windows.

## Progress reporting with GW\_PROGRESS

When the environment variable `GW_PROGRESS` names a file, every progress update of the tools is also written there as one line `<label>\t<done>\t<total>`, whatever the terminal, `-q`/`-prog` and the verbosity. The runner sets it for the tools it starts; the job page reads it.

- `ProgrBar.report ?force label done total` writes the file atomically (`.tmp` then rename), at most every 0.5 s unless `force` or `done >= total`. With `GW_PROGRESS` unset it returns at once, so hot loops pay one match.
- `ProgrBar.set_label` names the step; `Console.step` calls it, `Console.progress` reports, `Console.finish` writes `1/1`.
- The legacy bar (`ProgrBar.start` and `run`) and `ProgrBar.progress` report too, under the label of the current `Console` step.
- Tools covered through these calls: gwc (db1link), consang, gwfixbase, update\_nldb, cache\_files, gwu, anoma, `Check`. A tool that calls neither module shows no bar; its job page still shows the step, the elapsed time and the end of the log.

On the job page, `Job.progress` parses the file into `gws_pct` and `gws_progress`, drawn as `<progress max="100">` with the label and the percentage. The runner removes the file before each step, so a bar never belongs to the previous tool.

## Templates

The template language is unchanged (`copy_from_stream`); the refactor adds four macros, a family of internal variables and two generic result pages.

### New macros

| Macro | Prints |
| --- | --- |
| `%X` | the plan of `conf.comm`, one `$ step` line each, escaped |
| `%T` | a hidden `token` input with a new single-use token |
| `%U` | the table of the last 50 jobs (id, operation, bases, status, duration) |
| `%Y` | for the base `anon`: size, last change, anomalies report date with a link, running job |

Two existing macros changed: `%g` prints the log named by `gws_log` when set (the job’s log), else `comm.log`; `%g` and `%G` print files escaped, as text, instead of interpreting `[` and `%` in them, and read at most their last 1 MB (`%G`: last 200 lines).

### gws\_\* variables

Pages receive their data through env variables prefixed `gws_`, set by OCaml with `set_env` (URL-encoded, read back by `%V` and `%I`). The request can never provide them: `setup` strips every `gws_` key from the incoming env, and `%h` never reposts them.

| Variable | Set by | Used in |
| --- | --- | --- |
| `gws_title`, `gws_kind`, `gws_error` | `print_result` | `head.htm`, `result_ok.htm`, `result_err.htm` |
| `gws_ran`, `gws_cmds`, `gws_time`, `gws_open` | `print_result`, after a run | `result_foot.htm`, `result_err.htm` |
| `gws_log` | `job_page` | `%g` |
| `gws_file` | `result_of_job` (gwu, gwb2ged, connex) | `result_ok.htm` |
| `gws_consang` | `result_of_job` (base built without `-cg`) | `result_ok.htm` |
| `gws_list`, `gws_deleted` | delete, rename | `result_ok.htm` |
| `gws_renames` | `rename` | `rename_1.htm` |
| `gws_step`, `gws_tail`, `gws_bases`, `gws_pct`, `gws_progress`, `gws_refresh` | `job_page` | `job.htm`, `head.htm` |
| `gws_job` | `launch` (busy) | `result_err.htm` |

### Result kinds

`ok_page kind` prints `result_ok.htm` and `err_page kind` prints `result_err.htm`; the kind selects one block with `%Igws_kind;<kind>;{…|}`. `result_foot.htm` follows on both: commands run, duration, `comm.log` in a `<details>` (open on error), and the links to the menu and to the jobs.

| Page | Kinds |
| --- | --- |
| `result_ok.htm` | `base`, `update`, `anoma`, `gwu`, `gwu_odir`, `gwb2ged`, `connex_notes`, `connex_file`, `connex_log`, `gwdiff`, `delete`, `rename` |
| `result_err.htm` | `failed`, `missing`, `name`, `unknown`, `conflict`, `outdated`, `refused`, `busy`, `stopped` |

The `%I` blocks of these pages never nest more than one level: inside a block, a `|` is written `\|`. The template parser is not nesting-aware, so deeper conditions are computed in OCaml and passed as a more specific kind (`gwu_odir`, `connex_notes`…) or a `gws_` variable.

## Security measures

gwsetup is meant for a local administrator, but it runs tools and deletes directories on request, so every value from the request is treated as untrusted.

| Threat | Measure | Where |
| --- | --- | --- |
| option injection (`-hd`, `-o /abs/path`…) | only fields of the tool’s form become options | `allowed_env`, `form_fields` |
| deleting or rewriting a directory outside the bases | the base must be a `Mutil.good_name` listed by `all_db` | `is_existing_base` in delete, cleanup, merge, `plan` |
| HTML injection | values printed by `%a %A %i %m %n %o %O %p %v %e %h %V` and the selector are escaped, and never printed in a tag outside a quoted attribute; logs are printed as escaped text | `esc` = `Util.escape_html` |
| script slipped into a page, page shown in a frame of another site | the policy sent with every page allows no script and no frame | `content_security_policy` |
| reading any file of the computer | no macro prints a file named by the request, only the logs and `gwd.arg` | `copy_from_stream` |
| lexicon or path tricks through `lang` | `lang` keeps letters, digits and `-` only | `setup` |
| forged internal variables (`gws_log=/etc/passwd`) | `gws_*` keys are stripped from every request | `setup` |
| replayed or forged runs (reload, bare GET link) | each confirmation page carries a single-use token; the run needs it | `%T`, `with_token`, `use_token` |
| site whose domain name is made to point to this computer (DNS rebinding) | only an IP address and the names of the local network are served | `from_another_site`, `Header.is_local_host` |
| job stopped by a page of another site | refused: `Sec-Fetch-Site` tells it | `from_another_site` |
| job ids naming other directories | ids and tokens are checked with `Job.valid_id` (letters, digits, `-`, `_`) | `job_page`, `job_stop`, `use_token` |
| crash on a stale job file | the job header must match the running executable | `Job.load` |

Tokens are empty files in `gwsetup_jobs/tokens/`, named by an MD5 of the time, pid and random bits; a token is removed when used, and unused ones after a day. `with_token` removes `token` from the env before the run, so it is never passed to a tool.

## Adding a tool or an option

Most of gwsetup is now data: a new option is one form field and one lexicon entry, and a new tool is one form, one case in `plan` and one dispatch line.

### A new option of an existing tool

1. Add the field to the tool’s form; its `name` is the option without the dash (`name="no-check"` gives `-no-check`). Checkboxes send `on`, text fields their value.
2. Add the lexicon entry of its label, at least `en:` and `fr:`.
3. Run `bin/setup/check_forms.sh _build/install/default/bin`: it fails if the field is not an option of the binary.

The whitelist and the confirmation page follow by themselves. An option that must come before the files (as gwc `-bnotes`) needs a reordering in that tool’s case of `plan`.

### A new tool

1. Write the form `statics/lang/<tool>.htm`: `action="<tool>"`, a hidden `opt=check`, the base selector, the options.
2. In `plan`, add `<tool>` to the generic case, or give it its own case if it needs fixed arguments or several steps; `tool "<tool>" args` adds `-bd` and the binary’s path.
3. If its form is not `<tool>.htm`, add it to `forms_of_comm`.
4. Choose a check (`check_anon_base` or `cache_files_check` print `confirm.htm` when a base is chosen) and a result kind, and dispatch it in `setup_comm_ok`: `| "<tool>" -> with_opt_check <check> (run_plan "<kind>")`. `with_opt_check` adds the token check.
5. A new result kind needs a block in `result_ok.htm` and a title in `result_title`; data computed after the run goes in `result_of_job`.
6. A step to undo on failure goes in a `rescue` passed to `launch`.
7. Link the form from `welcome.htm`, add the tool to `check_forms.sh`, and for a progress bar make the tool use `Console.step`/`Console.progress` or `ProgrBar`.

## Testing and known limitations

The first three commits (to `efbb18f`) were built by Henri; the later ones are checked for syntax only. Besides, `setupCmd.ml`, `progrBar.ml` and `console.ml` were also compiled and exercised standalone, and the result templates were rendered by an emulator of the template parser. The rest needs testing in a real gwsetup.

### Automated checks

- `bin/setup/check_forms.sh BIN_DIR` compares every form field with `<tool> -help`; on the old forms it finds the stale `-nsp`. It is not yet run by the CI.
- Standalone tests of `SetupCmd.Job` (failing step and rescue, stop of a process group, progress read back) are not in the repository yet; they need only `unix` and a stub `Mutil`, and could become a dune test.

### Manual test plan

- [ ] Create a base with gwc, close the browser during the run, reopen the job from the list of jobs.
- [ ] gwfixbase with `-dry-run`, then without: the dry-run message, then the changes.
- [ ] Stop a cleanup during its gwc step: the original base is back in place, the temporary files are gone.
- [ ] Start two operations on the same base: the second answers “another operation is running”.
- [ ] Reload the page that answered *Run*: “page outdated”, nothing runs again.
- [ ] Delete and rename: the confirmation, then the list of bases.
- [ ] A long consang or gwc on next.roglo.eu: the progress bar moves.
- [ ] The same on Windows, with particular attention to the runner outliving the request process and to *Stop*.

### Known limitations

- **Windows:** a runner that dies without writing `done` stays “running”; *Stop* kills the runner and the current tool by pid, not their children. Untested.
- **Rename** is not a plan: its confirmation lists the renamings by name, its result page the paths actually moved.
- **Delete** runs synchronously; it is quick.
- The forms and confirmation pages keep their own head; only the result, job and jobs pages use `head.htm`.
- The links of the “next steps” open the tool’s form without preselecting the base.
- ged2gwb is treated as not computing consanguinities (the next steps propose consang after it); to confirm.
- `comm.log` is still written by synchronous operations; jobs write their own log only.
