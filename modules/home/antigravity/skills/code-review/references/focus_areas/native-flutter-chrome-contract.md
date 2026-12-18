# Native-Flutter Chrome and Startup Config Contract

Theme id: `native-flutter-chrome-contract`. Lane for merges: A.

## Cues (for triage)

- A native desktop runner (GTK3, Win32, or AppKit) parses app settings or env overrides directly at process startup before the Flutter engine boots.
- Flutter UI invokes native window operations (drag, resize, `maximize`, context menu) over a `MethodChannel` backed by cached native input or window state.
- Settings UI tracks restart-required state by comparing persisted preferences against startup-captured state.

## Failure modes

1. Native startup config parsing diverges from Dart storage on path resolution, parent-directory symlinks, file-size limits, inline JSON objects, or enum aliases.
   Look at: native startup readers (`my_application.cc`, `startup_settings.cpp`), `FileSettingsStorage`, and Dart `fromWireName` parsers. Settles it: trace serialized and hand-edited `settings.json` payloads through both readers; `Read` or `Deduction`.
2. Async `MethodChannel` window actions (`startDrag`, `startResize`, `showWindowMenu`) race with cached native pointer events or fail to clear stale events on focus loss or gesture cancel.
   Look at: native gesture press, release, cancel, and focus handlers, `BeginWindowMove`/`Resize`, `ShowNativeWindowMenu`, and Flutter drag/pointer widgets. Settles it: trace press, motion, release, and focus-out ordering across native and Flutter threads; `Deduction`.
3. Programmatic window mutations (`setBounds`) eagerly mutate cached flags and suppress WM state events, or startup env overrides (`FTERM_*`) desync restart tracking and survive relaunch.
   Look at: `ApplyWindowBounds`, `OnWindowStateEvent`, `QueryWindowChromeState`, relaunch env scrubbers, and controller initial-state fields. Settles it: trace `setBounds` `maximized` transitions, env-overridden launches, and Restart Now relaunches; `Read` or `Deduction`.
4. Integrated chrome layouts collide with fullscreen state, dock modes, or corner overlays (HUDs, approval banners, status pills) missing top-chrome offsets.
   Look at: shell scaffold `build()`, `Positioned` overlays, `OnWindowStateEvent` (`GDK_WINDOW_STATE_FULLSCREEN`), and border/resize handle visibility guards. Settles it: inspect Stack Z-order, top offsets, and fullscreen guards across dock modes; `Read` or `Deduction`.

## Hypothesis templates

- "Valid or hand-edited `settings.json` containing `<construct>` causes `<native_reader>` to disagree with `<dart_storage>`."
- "Programmatic `<bounds_fn>` mutates `<cached_flag>` eagerly, causing `<state_callback>` to skip `<notify_fn>`."
- "Launching with `<env_var>` overrides startup state without updating `<controller_initial_field>`, and `<relaunch_fn>` fails to strip `<env_var>` on Restart Now."
- "When `<window_state>` or `<dock_mode>` is active, `<overlay_or_border_widget>` collides with `<chrome_control>` or remains active."
