# Shared State, Preferences & Native Desktop Runners (`apps/fterm`)

## Shared State Ownership & `FtermPreferences` Wiring

- **Own shared backend state on the controller**: Never push shared `TerminalShaderController.backend` configuration from per-pane widgets (`TerminalShaderHost`, `TerminalSurface`), because sibling panes (such as Shader Editor) will overwrite it. Configure shared state on `TerminalShaderController` and re-apply it inside `_switchBackendOverrideInternal`.
- **Hit every preference sync site**: When adding a `FtermPreferences` field, grep for a sibling sync helper (such as `_syncKittyLocalMediaPolicies` or `_syncClipboardPolicies`) and wire the new setting in **all** places:
  1. `FtermWorkspaceController` constructor
  1. `FtermWorkspaceController.updatePreferences`
  1. `FtermWorkspaceController._applyCurrentSettingsToRuntime` (`reloadSettingsFromStorage` and `resetSettingsToDefaults`)
  1. `_FtermShellScaffoldState._computeLayoutSignature` (so live edits rebuild `TerminalSurface`)

## Native Desktop Runners & Window Chrome

- **Keep native startup config readers in parity with Dart storage**: Native pre-boot readers (`my_application.cc`, `startup_settings.cpp`) must agree with `FileSettingsStorage` and Dart `fromWireName` parsers on path resolution, parent-directory symlink checks, file-size limits, inline JSON objects, and enum aliases.
- **Reopen allowed non-link reparse points before reading on Windows**: Never call `ReadFile` directly on a `FILE_FLAG_OPEN_REPARSE_POINT` handle for `IO_REPARSE_TAG_CLOUD*` or `IO_REPARSE_TAG_DEDUP`, because that flag suppresses `cldflt.sys` hydration and `dedup.sys` recall. Keep the probe handle open, reopen without `FILE_FLAG_OPEN_REPARSE_POINT`, and verify matching `BY_HANDLE_FILE_INFORMATION` (`dwVolumeSerialNumber`, `nFileIndexHigh`, `nFileIndexLow`) before reading. Handle drive-root paths (`C:\`) and repeated separators in parent-directory helpers so `C:\settings.json` never becomes drive-relative `C:`.
- **Guard async `MethodChannel` window ops, Win32 subclassing & posted modal handlers**:
  - Clear cached native pointer events on focus loss or gesture cancel so async `startDrag` / `startResize` / `showWindowMenu` calls do not fire on stale state.
  - Win32 child-window (`FLUTTERVIEW`) `SetWindowSubclass` hooks must check `GetCapture()` and top-band bounds so they do not steal input outside the resize strip, and must detach before controller destruction (no `ref_data` UAF).
  - Before entering `SendMessage(hwnd, WM_NCLBUTTONDOWN, HTCAPTION, ...)` or `TrackPopupMenu`, verify `IsWindowVisible(hwnd) && !IsIconic(hwnd) && GetForegroundWindow() == hwnd` and guard caption drag against nested modal re-entry (`in_caption_drag_`).
  - After mutating `GetSystemMenu(hwnd, FALSE)` with no custom items, call `GetSystemMenu(hwnd, TRUE)` and `PostMessage(hwnd, WM_NULL, 0, 0)` after `TrackPopupMenu`.
  - Check `ClientToScreen` / `GetCursorPos` return values, clamp finite channel doubles before `std::llround` and 16-bit `MAKELPARAM` packing, and guard rect/band math against signed overflow.
  - Skip non-flush monitor edges before synchronous `SHAppBarMessage(ABM_GETAUTOHIDEBAREX)` IPC inside maximized `WM_NCCALCSIZE`.
- **Keep window state, env overrides & async live chrome sync race-free**:
  - Do not eagerly mutate cached window flags in programmatic `setBounds` in a way that suppresses WM state events; reflect startup env overrides (`FTERM_*`) in controller initial-state tracking and scrub them on Restart Now relaunches.
  - Capture the initial active decoration mode before awaiting `getWindowChromeState` so early mode toggles flush instead of reverting when the startup reply lands.
  - In `setWindowDecorationMode` handlers, reconcile workspace active mode back to native state on failure or refusal without permanently disabling live switching on transient `PlatformException` or spinning in a retry loop.
- **Protect chrome layout, drag strips & OS-specific models**:
  - Check Stack Z-order, top offsets, and fullscreen guards (`GDK_WINDOW_STATE_FULLSCREEN`) so corner overlays (HUDs, approval banners, status pills), dock modes, and resize borders do not collide with integrated top chrome.
  - In top tab bars with non-flex action strips beside an `Expanded` tab/drag region, cap action-strip `maxWidth` to leave at least `48.0px` for `_WindowDragStrip` at `WindowGeometry.minWidth` (`320px`).
  - Model OS-specific chrome fields (`LinuxDecorationLayout`, `nativeResizeBorders`, `nativeTopBorder`) with a Dart 3 sealed variant rather than flat mixed-OS bags, and share one `WindowDecorationMode` enum across per-OS `settings.json` keys.
- **Align Win32 ABI, build flags & C++ runner tests**:
  - Verify `GetProcAddress` casts, `WM_NCCALCSIZE` `NCCALCSIZE_PARAMS` pointer handling, `comctl32.lib` manifest entries, and keep standalone CI `cl` flags aligned with `CMakeLists.txt` (`/DUNICODE /D_UNICODE`).
  - Under `/D_HAS_EXCEPTIONS=0`, use non-throwing `std::filesystem::temp_directory_path(ec)` and fail fast instead of `GetTempPathW(MAX_PATH, ...)` with an `L"."` fallback.
  - Cover unprivileged NTFS junctions (`IO_REPARSE_TAG_MOUNT_POINT`), non-disk devices (`NUL`), exact size limits, non-default `decorationLayout` preservation across `mergeStateChanged`, narrow drag-strip widths, and async mode-sync races.
