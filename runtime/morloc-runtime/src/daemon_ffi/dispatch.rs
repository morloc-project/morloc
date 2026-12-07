use super::*;

pub(crate) unsafe fn daemon_dispatch(manifest: *mut crate::manifest_ffi::Manifest, request: *mut DaemonRequest, sockets: *mut MorlocSocket, shm_basename: *const c_char) -> *mut DaemonResponse {
    dispatch(manifest, request, sockets, shm_basename)
}

pub(crate) unsafe fn dispatch(
    manifest: *mut crate::manifest_ffi::Manifest,
    request: *mut DaemonRequest,
    sockets: *mut MorlocSocket,
    shm_basename: *const c_char,
) -> *mut DaemonResponse {
    let resp = dispatch_request(manifest, request, sockets, shm_basename);
    if !(*resp).success && (*resp).error_kind == DAEMON_ERROR_INTERNAL && POOLS_STOPPED.load(Ordering::SeqCst) {
        let cause = if (*resp).error.is_null() {
            String::new()
        } else {
            format!(": {}", CStr::from_ptr((*resp).error).to_string_lossy())
        };
        libc::free((*resp).error as *mut c_void);
        fail(resp, DAEMON_ERROR_RECOVERING, &format!("the daemon is shutting down and stopped this request{}", cause));
    }
    resp
}

/// The result of a call that reports failure through an error out-pointer.
unsafe fn checked<T>(call: impl FnOnce(*mut *mut c_char) -> T) -> Result<T, *mut c_char> {
    let mut err: *mut c_char = ptr::null_mut();
    let value = call(&mut err);
    if err.is_null() { Ok(value) } else { Err(err) }
}

struct OwnedSchema(*mut CSchema);

impl Drop for OwnedSchema {
    fn drop(&mut self) {
        unsafe { crate::ffi::free_schema(self.0) }
    }
}

fn internal(e: *mut c_char) -> (i32, *mut c_char) {
    (DAEMON_ERROR_INTERNAL, e)
}

unsafe fn arena_error(resp: *mut DaemonResponse, why: &str) {
    fail(resp, DAEMON_ERROR_INTERNAL, &format!("eval arena error: {}", why));
}

fn failed(e: *mut c_char) -> (i32, *mut c_char) {
    (DAEMON_ERROR_FAILED, e)
}

fn bad_request(e: *mut c_char) -> (i32, *mut c_char) {
    (DAEMON_ERROR_BAD_REQUEST, e)
}

unsafe fn dispatch_request(
    manifest: *mut crate::manifest_ffi::Manifest,
    request: *mut DaemonRequest,
    sockets: *mut MorlocSocket,
    _shm_basename: *const c_char,
) -> *mut DaemonResponse {
    let resp = libc::calloc(1, std::mem::size_of::<DaemonResponse>()) as *mut DaemonResponse;

    // Echo request id
    if !(*request).id.is_null() {
        (*resp).id = libc::strdup((*request).id);
    }

    // Recovery gate. If a pool process has died and the nexus is currently
    // tearing down + respawning all pools, we cannot safely talk to any
    // pool socket or touch SHM. Every method returns success=false with a
    // clear retryable error so callers (including the health endpoint
    // poller in pool-crash-stress) can distinguish the recovery window
    // from normal operation: the outer JSON wrapper turns success=false
    // into `"status":"error"`, which a polling loop can wait on.
    let Some(_in_flight) = enter_request() else {
        return fail(resp, DAEMON_ERROR_RECOVERING, if is_shutting_down() {
            "Daemon shutting down."
        } else {
            "Daemon recovering from a pool process crash; please retry."
        });
    };

    match (*request).method {
        DaemonMethod::Health => {
            (*resp).success = true;
            let (alive, n_pools) = *POOL_STATUS.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock());
            if let Some(alive_fn) = alive {
                let mut arr = Vec::with_capacity(n_pools);
                for i in 0..n_pools {
                    // PANIC-2
                    arr.push(serde_json::Value::Bool(morloc_runtime_types::panic::outside_scope(|| alive_fn(i))));
                }
                // Named, not bare: a list of anonymous booleans tells a
                // caller nothing about what is being reported, and leaves no
                // room to report anything else about the daemon later.
                let json = serde_json::json!({ "pools": arr }).to_string();
                let c = CString::new(json).unwrap_or_default();
                (*resp).result_json = libc::strdup(c.as_ptr());
            }
            return resp;
        }
        DaemonMethod::Discover => {
            (*resp).success = true;
            (*resp).result_json = daemon_build_discovery(manifest);
            return resp;
        }
        method if eval_refusal(method, Transport::Unix).is_some() => {
            let (kind, msg) = eval_refusal(method, Transport::Unix).unwrap_or_default();
            return fail(resp, kind, msg);
        }
        DaemonMethod::Eval => {
            if (*request).expr.is_null() {
                return fail(resp, DAEMON_ERROR_BAD_REQUEST, "Missing 'expr' field in eval request");
            }

            // Check binding store for cached expression
            if let Some(store) = binding_store().as_ref() {
                let expr_str = CStr::from_ptr((*request).expr).to_string_lossy();
                let hv = hash::xxh64_with_seed(expr_str.as_bytes(), DEFAULT_XXHASH_SEED);
                let _cached = store
                    .lookup_hash(hv)
                    .or_else(|| store.lookup_name(&expr_str));
                // TODO: direct binary execution for bound functions
            }

            let eval_resp = fork_morloc_command("eval", (*request).expr);
            if !(*request).id.is_null() {
                (*eval_resp).id = libc::strdup((*request).id);
            }
            libc::free(resp as *mut c_void);
            return eval_resp;
        }
        DaemonMethod::Typecheck => {
            if (*request).expr.is_null() {
                return fail(resp, DAEMON_ERROR_BAD_REQUEST, "Missing 'expr' field in typecheck request");
            }
            let tc_resp = fork_morloc_command("typecheck", (*request).expr);
            if !(*request).id.is_null() {
                (*tc_resp).id = libc::strdup((*request).id);
            }
            libc::free(resp as *mut c_void);
            return tc_resp;
        }
        DaemonMethod::Bind => {
            if (*request).expr.is_null() {
                return fail(resp, DAEMON_ERROR_BAD_REQUEST, "Missing 'expr' field in bind request");
            }
            let expr_str = CStr::from_ptr((*request).expr).to_string_lossy().into_owned();
            let name = if (*request).name.is_null() {
                None
            } else {
                Some(CStr::from_ptr((*request).name).to_string_lossy().into_owned())
            };
            let hv = hash::xxh64_with_seed(expr_str.as_bytes(), DEFAULT_XXHASH_SEED);
            let bound = match claim_binding(hv, name.as_deref()) {
                BindClaim::NoStore => {
                    return fail(resp, DAEMON_ERROR_INTERNAL, "Binding store not initialized");
                }
                BindClaim::Bound => true,
                BindClaim::Compile(dir) => {
                    // DAEMON-7: waiters are woken even if the compile panics.
                    struct Unfinished(u64);
                    impl Drop for Unfinished {
                        fn drop(&mut self) {
                            finish_binding(self.0, "", None, None);
                        }
                    }
                    let unfinished = Unfinished(hv);
                    let timeout = G_EVAL_TIMEOUT.load(Ordering::Relaxed);
                    let artifact_dir = compile_binding(&dir, hv, &expr_str, timeout);
                    let ok = artifact_dir.is_some();
                    std::mem::forget(unfinished);
                    finish_binding(hv, &expr_str, name.as_deref(), artifact_dir);
                    ok
                }
            };
            match bound {
                true => {
                    let mut map = serde_json::Map::new();
                    map.insert(
                        "hash".into(),
                        serde_json::Value::String(format!("{:016x}", hv)),
                    );
                    map.insert("expr".into(), serde_json::Value::String(expr_str));
                    if let Some(n) = &name {
                        map.insert("name".into(), serde_json::Value::String(n.clone()));
                    }
                    if let Some(entry) = binding_store().as_ref().and_then(|st| st.lookup_hash(hv)) {
                        if let Some(ref ts) = entry.type_sig {
                            map.insert("type".into(), serde_json::Value::String(ts.clone()));
                        }
                    }
                    let json = serde_json::to_string(&map).unwrap_or_default();
                    (*resp).success = true;
                    let c = CString::new(json).unwrap_or_default();
                    (*resp).result_json = libc::strdup(c.as_ptr());
                }
                false => {
                    fail(resp, DAEMON_ERROR_BAD_REQUEST, "Failed to compile and bind expression");
                }
            }
            return resp;
        }
        DaemonMethod::Bindings => {
            (*resp).success = true;
            let json = binding_store()
                .as_ref()
                .map_or_else(|| "{\"bindings\":[]}".to_string(), |st| st.list_json());
            let c = CString::new(json).unwrap_or_default();
            (*resp).result_json = libc::strdup(c.as_ptr());
            return resp;
        }
        DaemonMethod::Unbind => {
            let name_ptr = if !(*request).command.is_null() {
                (*request).command
            } else {
                (*request).name
            };
            if name_ptr.is_null() {
                return fail(resp, DAEMON_ERROR_BAD_REQUEST, "Missing binding name");
            }
            let name = CStr::from_ptr(name_ptr).to_string_lossy();
            let removed = match binding_store().as_mut() {
                Some(store) => store.unbind(&name),
                None => {
                    return fail(resp, DAEMON_ERROR_INTERNAL, "Binding store not initialized");
                }
            };
            if removed {
                (*resp).success = true;
                let c = CString::new("{\"removed\":true}").unwrap();
                (*resp).result_json = libc::strdup(c.as_ptr());
            } else {
                fail(resp, DAEMON_ERROR_NOT_FOUND, &format!("Binding not found: {}", name));
            }
            return resp;
        }
        DaemonMethod::Call => {
            // Fall through to call dispatch below
        }
    }

    // DAEMON_CALL
    if (*request).command.is_null() {
        return fail(resp, DAEMON_ERROR_BAD_REQUEST, "Missing 'command' field in call request");
    }

    use crate::ffi::parse_manifest_schema;
    use crate::ffi::free_schema;
    use crate::cli::call_arg_packet;
    use crate::cli::make_call_packet;
    use crate::ipc_ffi::send_and_receive_over_socket;
    use crate::packet_ffi::get_morloc_data_packet_error_message;
    use crate::packet_ffi::get_morloc_data_packet_value;
    use crate::json_ffi::voidstar_to_json_string;
    use crate::arrow_ffi::arrow_to_json_string;
    use crate::eval_ffi::morloc_eval;

    // The manifest is the canonical v2 C struct from manifest_ffi.rs.
    // No local mirror needed -- import the real type and walk it.
    use crate::manifest_ffi::{Manifest as ManifestC, ManifestArgKind};

    let mv = manifest as *const ManifestC;
    let command_name = CStr::from_ptr((*request).command);
    let cmd = match (*mv).command_by_name(command_name).filter(|c| !c.internal) {
        Some(c) => c,
        None => {
            return fail(resp, DAEMON_ERROR_NOT_FOUND, &format!("Unknown command: {}", command_name.to_string_lossy()));
        }
    };
    let selected = !(*request).render.is_null() || (*request).render_default;
    let refuse = |resp: *mut DaemonResponse, msg: String| fail(resp, DAEMON_ERROR_BAD_REQUEST, &msg);
    let (target, terminal) = if selected {
        match resolve_render_target(mv, cmd, (*request).render, (*request).render_default) {
            Ok(r) => r,
            Err(msg) => return refuse(resp, msg),
        }
    } else {
        (cmd, None)
    };
    // DAEMON-15
    if terminal.is_none() && cmd.streams {
        return refuse(resp, format!(
            "command '{}' streams its output, which reaches a caller only from \
             the command line",
            CStr::from_ptr(cmd.name).to_string_lossy()
        ));
    }
    if selected {
        (*resp).action = match terminal {
            Some(t) => libc::strdup(t.long),
            None => libc::strdup(c"raw".as_ptr()),
        };
    }
    let cmd = target;

    // Result-form policy for this dispatch. `want_packet` is a per-thread flag
    // set only by the raw-packet (Unix socket / TCP) wire; the HTTP handler and
    // MCP/router callers leave it false, so they always take the JSON path
    // below. When set, both the pure-eval and remote sub-cases emit a morloc
    // data packet (compressed per `compression`) on `resp.result_bytes`.
    let want_packet = current_output_packet();
    if want_packet && terminal.is_some() {
        return refuse(resp, "a packet client cannot select an output action; select raw".into());
    }
    let renders = terminal.is_some_and(|t| t.render);
    let want_media_bytes = !want_packet
        && (current_output_media_bytes() || terminal.is_some())
        && (!cmd.ret.mime.is_null() || renders);
    let compression = G_DAEMON_COMPRESSION.load(Ordering::Relaxed);

    let mut err: *mut c_char = ptr::null_mut();
    let call_cmd = match (*mv).parsed().and_then(|m| m.command_by_name(&CStr::from_ptr(cmd.name).to_string_lossy())) {
        Some(c) => c,
        None => return fail(resp, DAEMON_ERROR_INTERNAL, "the command's arguments are not in the manifest"),
    };
    let args_text = (!(*request).args_json.is_null())
        .then(|| CStr::from_ptr((*request).args_json).to_string_lossy());
    let args = match morloc_manifest::call_args::resolve(call_cmd, args_text.as_deref()) {
        Ok(a) => a,
        Err(morloc_manifest::call_args::ResolveError::Request(msg)) => return refuse(resp, msg),
        Err(morloc_manifest::call_args::ResolveError::Default(msg)) => return fail(resp, DAEMON_ERROR_INTERNAL, &msg),
    };

    if args.len() != cmd.n_args {
        return fail(resp, DAEMON_ERROR_INTERNAL, "the manifest's two views of the command disagree");
    }

    if cmd.is_pure {
        // Pure command: evaluate expression tree
        let nargs = args.len();

        // v2: schemas live on each ManifestArg. Walk cmd.args in
        // declaration order, INCLUDING flags (they consume an arg
        // slot in the parsed list and need a corresponding schema
        // entry to keep alignment). For flags, fall back to the
        // boolean schema "b".
        static FLAG_SCHEMA: &[u8] = b"b\0";
        let mut arg_schema_strs: Vec<*mut c_char> = Vec::with_capacity(nargs);
        for i in 0..cmd.n_args {
            let a = &*cmd.args.add(i);
            let s = if a.kind == ManifestArgKind::Flag || a.schema.is_null() {
                FLAG_SCHEMA.as_ptr() as *mut c_char
            } else {
                a.schema
            };
            arg_schema_strs.push(s);
        }

        let arg_schemas_arr =
            libc::calloc(nargs, std::mem::size_of::<*mut CSchema>()) as *mut *mut CSchema;
        let arg_packets =
            libc::calloc(nargs, std::mem::size_of::<*mut u8>()) as *mut *mut u8;
        let arg_voidstars =
            libc::calloc(nargs, std::mem::size_of::<*mut u8>()) as *mut *mut u8;

        let mut cleanup_and_fail = false;

        // Open a per-eval SHM arena. Every shm::shmalloc that fires while
        // this guard is alive (CLI arg ingress via voidstar
        // unpack, all morloc_eval intermediates, the final result tree)
        // is tracked and released when the guard drops below. The result
        // serializer voidstar_to_json_string reads SHM and writes a libc
        // JSON string -- it MUST run before the guard drops, but the
        // libc-allocated JSON survives the drop and gets stored on resp.
        let arena_guard = match crate::eval_arena::enter() {
            Ok(g) => Some(g),
            Err(e) => {
                arena_error(resp, &e.to_string());
                cleanup_and_fail = true;
                None
            }
        };

        // Tag this dispatch with a unique `call_id` so every @open
        // it issues records the id in its slot. After the response
        // is sent below (`drop(arena_guard)` and the libc cleanup
        // loop), a call sweep closes any stream left open at the
        // call's tail. Stored in TLS for the duration of morloc_eval.
        let call_id = crate::stream::generate_call_id();
        let prev_call_id = crate::stream::set_current_call_id(call_id);

        if !cleanup_and_fail {
            let evaluated = (|| -> Result<(), (i32, *mut c_char)> {
                for i in 0..nargs {
                    let schema_str = arg_schema_strs.get(i).copied().unwrap_or(ptr::null_mut());
                    *arg_schemas_arr.add(i) = checked(|e| parse_manifest_schema(schema_str, e)).map_err(internal)?;
                    *arg_packets.add(i) = call_arg_packet(&args[i], *arg_schemas_arr.add(i))
                        .map_err(|m| bad_request(libc::strdup(CString::new(m).unwrap_or_default().as_ptr())))?;
                    *arg_voidstars.add(i) = checked(|e| get_morloc_data_packet_value(*arg_packets.add(i), *arg_schemas_arr.add(i), e))
                        .map_err(bad_request)?;
                }
                let c_msg = |m: String| libc::strdup(CString::new(m).unwrap_or_default().as_ptr());
                if let Some(d) = crate::cli::dims_of(cmd).map_err(|m| internal(c_msg(m)))? {
                    use morloc_runtime_types::dims::DimsError;
                    let values: Vec<*const u8> = (0..nargs).map(|i| *arg_voidstars.add(i) as *const u8).collect();
                    let schemas: Vec<*const CSchema> = (0..nargs).map(|i| *arg_schemas_arr.add(i) as *const CSchema).collect();
                    crate::cli::check_dims(&d, &values, &schemas).map_err(|e| match e {
                        DimsError::Input(m) => bad_request(c_msg(m)),
                        DimsError::Internal(m) => internal(c_msg(m)),
                    })?;
                }
                let owned = OwnedSchema(checked(|e| parse_manifest_schema(cmd.ret.schema, e)).map_err(internal)?);
                let return_schema = owned.0;
                let result_abs = checked(|e| morloc_eval(cmd.expr, return_schema, arg_voidstars, arg_schemas_arr, nargs, e))
                    .map_err(failed)?;
                if let Some(msg) = top_level_err(want_packet, result_abs as *const c_void, return_schema as *const CSchema) {
                    let c = CString::new(msg).unwrap_or_default();
                    return Err(failed(libc::strdup(c.as_ptr())));
                }
                if want_media_bytes {
                    // Raw-media return: raw content bytes + media type, so the
                    // consumer (HTTP `Content-Type` body / MCP content block)
                    // skips the JSON int array.
                    emit_raw_media(resp, result_abs as *mut c_void, return_schema as *const CSchema, cmd.ret.mime);
                } else if want_packet {
                    // Packet mode: wrap the result voidstar in a data packet
                    // and flatten it to self-contained bytes (reading SHM,
                    // applying zstd) BEFORE the arena guard drops below.
                    packetize_result_voidstar(resp, result_abs as *mut c_void, return_schema as *const CSchema, compression, &mut err);
                } else {
                    // A table is an Arrow block, which the generic voidstar
                    // serializer refuses. Render it as the array of row
                    // objects its JSON Schema already advertises, so a
                    // served or MCP caller gets data rather than an error.
                    // CSchema carries the discriminant as a raw u32.
                    let returns_table = (*(return_schema as *const CSchema)).serial_type
                        == morloc_runtime_types::schema::SerialType::Table as u32;
                    let json = checked(|e| {
                        if returns_table {
                            arrow_to_json_string(result_abs as *const c_void, e)
                        } else {
                            voidstar_to_json_string(result_abs as *const c_void, return_schema as *const CSchema, e)
                        }
                    })
                    .map_err(internal)?;
                    (*resp).success = true;
                    (*resp).result_json = json;
                }
                Ok(())
            })();
            if let Err((kind, e)) = evaluated {
                fail_with(resp, kind, e);
            }
        }

        // Drop the arena guard explicitly here, before the libc cleanup
        // loop below. This is the point at which all SHM blocks allocated
        // for this request -- args, eval intermediates, result tree --
        // are returned to the volume's free list. The libc cleanup that
        // follows is independent (it frees the outer arrays for packets,
        // schemas, and the voidstar pointer array).
        drop(arena_guard);

        // Cleanup
        for i in 0..nargs {
            let s = *arg_schemas_arr.add(i);
            if !s.is_null() {
                free_schema(s);
            }
            let p = *arg_packets.add(i);
            if !p.is_null() {
                libc::free(p as *mut c_void);
            }
        }
        libc::free(arg_schemas_arr as *mut c_void);
        libc::free(arg_packets as *mut c_void);
        libc::free(arg_voidstars as *mut c_void);

        // SLOT-19: the reply is sent; the sweep does not wait for writers.
        crate::stream::set_current_call_id(prev_call_id);
        crate::stream::sweep_call(call_id);
    } else {
        // Remote command: send call packet to pool. v2 stores schemas
        // per-arg, but make_call_packet_from_cli wants a NULL-terminated
        // flat array. ManifestCommand exposes a helper that materializes
        // the flat view; the outer pointer array is owned by us and
        // freed below, but the inner C strings remain owned by the
        // ManifestArg objects.

        // NUL-in-Str guard. If the target pool's language does not
        // support embedded NULs (e.g. R), reject the call cleanly here
        // before any pool I/O. The JSON args text is scanned as it
        // stands; text the scanner cannot read is rejected too, since a
        // guard that lets an unreadable argument through is no guard.
        // The check is bypassed when the env var or the program-wide
        // --unsafe-skip-null-check flag is set.
        let target_pool = &*(*mv).pools.add(cmd.pool_index);
        let skip = (*mv).unsafe_skip_null_check
            || crate::null_check::env_skip_null_check();
        if !skip && !target_pool.allow_string_null {
            let lang = CStr::from_ptr(target_pool.lang).to_string_lossy();
            let rejection = match morloc_manifest::call_args::first_null(&args) {
                Ok(None) => None,
                Ok(Some(p)) => Some(format!(
                    "{} does not support embedded NUL bytes in strings (at {})",
                    lang, p
                )),
                Err(e) => Some(format!("Failed to scan args for NUL bytes: {}", e)),
            };
            if let Some(msg) = rejection {
                return refuse(resp, msg);
            }
        }

        // Open a per-eval SHM arena for the duration of this remote call.
        // make_call_packet_from_cli -> parse_cli_data_argument allocates
        // SHM blocks for non-trivial args (these are referenced by relptr
        // in the call packet shipped to the pool); the pool's arg ingress
        // shincref's any RPTR args it consumes, so we can safely shfree
        // our originals when the arena drops here.
        'remote: {
            let _arena_guard = match crate::eval_arena::enter() {
                Ok(g) => g,
                Err(e) => {
                    arena_error(resp, &e.to_string());
                    break 'remote;
                }
            };
            let arg_schemas_flat = cmd.build_arg_schemas_array();
            use morloc_runtime_types::dims::DimsError;
            let call_packet = match crate::cli::dims_of(cmd) {
                Ok(dims) => make_call_packet(cmd.mid, &args, arg_schemas_flat, dims.as_ref()),
                Err(e) => Err(DimsError::Internal(e)),
            };
            libc::free(arg_schemas_flat as *mut c_void);
            if let Err(e) = &call_packet {
                fail(resp, match e {
                    DimsError::Input(_) => DAEMON_ERROR_BAD_REQUEST,
                    DimsError::Internal(_) => DAEMON_ERROR_INTERNAL,
                }, &e.to_string());
            } else if let Ok(call_packet) = call_packet {
                let socket_path = (*sockets.add(cmd.pool_index)).socket_filename;
                let result_packet =
                    send_and_receive_over_socket(socket_path, call_packet, &mut err);
                libc::free(call_packet as *mut c_void);

                let peer_died = err.is_null()
                    && (*(result_packet as *const morloc_runtime_types::packet::PacketHeader)).is_peer_died();
                if !err.is_null() {
                    fail_with(resp, DAEMON_ERROR_INTERNAL, err);
                } else if peer_died {
                    // LIFE-5: a pool died, which the daemon recovers from.
                    fail_with(resp, DAEMON_ERROR_INTERNAL, get_morloc_data_packet_error_message(result_packet, &mut err));
                    if !err.is_null() { libc::free(err as *mut c_void); }
                    libc::free(result_packet as *mut c_void);
                } else {
                    let _reply = reply_reference(result_packet);

                    let packet_error =
                        get_morloc_data_packet_error_message(result_packet, &mut err);
                    if !packet_error.is_null() {
                        fail_with(resp, DAEMON_ERROR_FAILED, packet_error);
                        libc::free(result_packet as *mut c_void);
                    } else if !err.is_null() {
                        fail_with(resp, DAEMON_ERROR_INTERNAL, err);
                        libc::free(result_packet as *mut c_void);
                    } else if want_packet {
                        // Packet mode: forward the pool's result packet as
                        // self-contained bytes -- no JSON round-trip, no schema
                        // parse. A pool FAIL packet was already turned into
                        // `resp.error` by the `packet_error` check above.
                        packetize_data_packet(resp, result_packet, compression);
                        libc::free(result_packet as *mut c_void);
                    } else {
                        let return_schema = parse_manifest_schema(cmd.ret.schema, &mut err);
                        if !err.is_null() {
                            fail_with(resp, DAEMON_ERROR_INTERNAL, err);
                            libc::free(result_packet as *mut c_void);
                        } else {
                            let packet_value = get_morloc_data_packet_value(
                                result_packet,
                                return_schema as *const CSchema,
                                &mut err,
                            );
                            let failed = if err.is_null() {
                                top_level_err(want_packet, packet_value as *const c_void, return_schema as *const CSchema)
                            } else {
                                None
                            };
                            if !err.is_null() {
                                fail_with(resp, DAEMON_ERROR_INTERNAL, err);
                            } else if let Some(msg) = failed {
                                fail(resp, DAEMON_ERROR_FAILED, &msg);
                            } else if want_media_bytes {
                                // Raw-media return: raw content bytes + media type
                                // from the pool's result value.
                                emit_raw_media(
                                    resp,
                                    packet_value as *mut c_void,
                                    return_schema as *const CSchema,
                                    cmd.ret.mime,
                                );
                            } else {
                                // Same reason as the eval path above: a table is
                                // an Arrow block, not a generic voidstar.
                                let returns_table =
                                    (*(return_schema as *const CSchema)).serial_type
                                        == morloc_runtime_types::schema::SerialType::Table as u32;
                                let json = if returns_table {
                                    arrow_to_json_string(packet_value as *const c_void, &mut err)
                                } else {
                                    voidstar_to_json_string(
                                        packet_value as *const c_void,
                                        return_schema as *const CSchema,
                                        &mut err,
                                    )
                                };
                                if !err.is_null() {
                                    fail_with(resp, DAEMON_ERROR_INTERNAL, err);
                                } else {
                                    (*resp).success = true;
                                    (*resp).result_json = json;
                                }
                            }
                            free_schema(return_schema);
                            libc::free(result_packet as *mut c_void);
                        }
                    }
                }
            }
        }
    }

    resp
}
