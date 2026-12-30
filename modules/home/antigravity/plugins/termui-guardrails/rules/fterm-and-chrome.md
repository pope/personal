---
trigger: glob
globs: '**/apps/fterm/**'
description: App architecture, preferences, automation API, and native runner guardrails for apps/fterm.
---

# App Architecture, Preferences, Automation API & Native Runners (`apps/fterm`)

## Shared State, Preferences & MVVM Boundaries

- **Own shared backend state on the controller**: Never push shared controller/backend configuration from per-pane widgets, because sibling panes (such as editors) will overwrite it. Configure shared state on the controller and re-apply it on backend switches.
- **Hit every preference sync site**: When adding a `FtermPreferences` field, grep for a sibling sync helper and wire it in **all** places:
  1. `FtermWorkspaceController` constructor
  1. `FtermWorkspaceController.updatePreferences`
  1. `FtermWorkspaceController._applyCurrentSettingsToRuntime` (reload and reset-to-defaults flows)
  1. `_FtermShellScaffoldState._computeLayoutSignature` (so live edits rebuild surfaces)
- **Avoid duplicate `Listenable.merge` subscriptions**: When the workspace controller already forwards a child controller's notifications synchronously, listen only to the workspace controller to avoid duplicate rebuilds and extra teardown boilerplate.
- **Skip no-op controller updates**: Guard listeners so unchanged effective values do not trigger expensive LUT rebuilds, full-pane recomposites, or spurious DEC `2031` brightness notifications.
- **Extract pure-Dart logic out of Flutter `State` classes**: Keep filtering, sorting, pairing, selection math, and bounded import reading in pure-Dart model files so they can be unit-tested without pumping a `MaterialApp` tree.
- **Derive `ValueKey`s from stable IDs/enums, never display text**: Rewording or localizing labels must not break widget test keys.

## Storage, User Files & CLI/Automation Contracts

- **Surface persistence errors instead of swallowing them**: If a storage `flush()` or `read()` catches I/O or privacy-mode errors internally, expose `lastError` or return an error outcome so callers do not silently report success when credentials remain on disk or wipe cached snapshots.
- **Keep legacy files in sync on removal**: When deleting sensitive keys from primary `settings.json`, also scrub them from any legacy config file so deleting the primary file cannot resurrect forgotten tokens.
- **Read untrusted/selected files via bounded streams**: A `file.length()` check is only a fast-fail; follow it with a bounded stream read so POSIX special files (FIFOs, `/dev/zero`, `/proc/*`) or growing files cannot hang or exhaust memory.
- **Use extension helpers that handle dotfiles consistently**: `p.posix.extension('.hidden.json')` returns `'.json'` even when dotfiles are disallowed. Reuse a single filename-classification helper across stores and parsers.
- **Sort deterministically and pre-key expensive sort keys**: Dart's `List.sort` is unstable above 32 items; include a tie-breaker (such as `entry.id`). Pre-compute `lowerName`, `basename`, or color metrics once before sorting instead of inside the comparator.
- **Validate cheap fields before triggering cold loads**: Reject blank/malformed request arguments before awaiting catalog or disk loads.
- **Keep OpenAPI specs and runtime behavior aligned**: Verify schema constraints (like `format: uri`) against real data, document actual framework parsing behavior for malformed inputs, and assert expected machine-readable error codes on responses.
- **Use `package:args` for CLI tools**: Avoid hand-rolling flag parsers that silently drop unknown flags, positional args, or missing option values.
- **Use shared desktop config path helpers**: Route settings, shaders, and themes through one `resolveDesktopConfigPath` helper and normalize joined POSIX paths (`p.posix.normalize`) so Dart matches the Linux C++ runner on repeated/trailing slashes.
- **Hoist compiled `RegExp`s & validate manifests**: Compile `RegExp`s once as top-level constants rather than inside loops, and keep human-edited configs/manifests in validated schemas (`yaml` / `checked_yaml` / `json_serializable`).

## Native Desktop Runners & Window Chrome

- **Keep native startup config readers in parity with Dart storage**: Native pre-boot readers (`my_application.cc`, `startup_settings.cpp`) must agree with `FileSettingsStorage` and Dart `fromWireName` parsers on path resolution, parent-directory symlink checks, file-size limits, inline JSON objects, and enum aliases.
- **Reopen allowed non-link reparse points before reading on Windows**: Never call `ReadFile` directly on a `FILE_FLAG_OPEN_REPARSE_POINT` handle for `IO_REPARSE_TAG_CLOUD*` or `IO_REPARSE_TAG_DEDUP`. Keep the probe handle open, reopen without `FILE_FLAG_OPEN_REPARSE_POINT`, and verify matching `BY_HANDLE_FILE_INFORMATION` before reading. Handle drive-root paths (`C:\`) and repeated separators in parent-directory helpers.
- **Guard async `MethodChannel` window ops & Win32 subclassing**:
  - Clear cached native pointer events on focus loss or gesture cancel so async drag/resize/menu calls do not fire on stale state.
  - Child-window `SetWindowSubclass` hooks must check `GetCapture()` and band bounds, and detach before controller destruction.
  - Before `WM_NCLBUTTONDOWN` / `TrackPopupMenu`, verify `IsWindowVisible(hwnd) && !IsIconic(hwnd) && GetForegroundWindow() == hwnd` and guard caption drag against re-entry.
  - Reset `GetSystemMenu(hwnd, TRUE)` when no custom items are added, and `PostMessage(hwnd, WM_NULL, 0, 0)` after `TrackPopupMenu`.
  - Check `ClientToScreen` / `GetCursorPos` return values, clamp finite doubles before `std::llround` / `MAKELPARAM`, and guard rect math against signed overflow.
  - Skip non-flush monitor edges before `SHAppBarMessage(ABM_GETAUTOHIDEBAREX)` inside maximized `WM_NCCALCSIZE`.
- **Keep window state, env overrides & async chrome sync race-free**:
  - Do not eagerly mutate cached window flags in programmatic `setBounds` in a way that suppresses WM state events; reflect startup env overrides in initial-state tracking and scrub them on Restart Now relaunches.
  - Capture the initial active decoration mode before awaiting `getWindowChromeState` so early toggles flush instead of reverting.
  - Reconcile active decoration mode back to native state on failure/refusal without permanently disabling live switching or looping.
- **Protect chrome layout, drag strips & OS-specific models**:
  - Check Stack Z-order, top offsets, and fullscreen guards so overlays and resize borders do not collide with integrated top chrome.
  - Cap action-strip `maxWidth` beside an `Expanded` drag/tab region to leave at least `48.0px` for `_WindowDragStrip` at `minWidth` (`320px`).
  - Model OS-specific chrome fields with a Dart 3 sealed variant rather than mixed-OS flat bags, and share one decoration-mode enum across per-OS keys.
- **Align Win32 ABI, build flags & C++ runner tests**:
  - Verify `GetProcAddress` casts, `NCCALCSIZE_PARAMS` pointer handling, `comctl32.lib` manifests, and keep CI `cl` flags aligned with `CMakeLists.txt` (`/DUNICODE /D_UNICODE`).
  - Under `/D_HAS_EXCEPTIONS=0`, use non-throwing `std::filesystem::temp_directory_path(ec)` and fail fast instead of `GetTempPathW(MAX_PATH, ...)` with an `L"."` fallback.
  - Cover unprivileged NTFS junctions, non-disk devices (`NUL`), exact size limits, non-default layout preservation, narrow drag strips, and async mode-sync races.
