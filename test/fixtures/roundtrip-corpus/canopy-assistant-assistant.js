// canopy/assistant — Assistant external FFI shim.
//
// IMPORTANT: src/Assistant.can does NOT `foreign import` this file. Every native call goes
// through `Native.Module` (canopy/native's generic __canopy_call / __canopy_cancel ABI), module
// "Assistant". The real work lives in the host: com.canopyhost.modules.AssistantModule and
// com.canopyhost.assistant.* (LaunchActivity trampoline, VoiceInteractionService, TileService,
// ShortcutManager, the widget), pushing launches via StreamingBridge.emit
// (canopy::StreamingJniModule).
//
// This file is a THIN companion: (1) it documents the JSON wire shapes in one place, and (2) it
// provides a Node TEST-HARNESS mock. On Hermes `module` is undefined and the export is skipped.
//
// THE WIRE CONTRACT (host module "Assistant", v2):
//   Launch = {"action":s,"source":s,"text":s|null,"locked":b}
//     source: gesture | voiceCommand | searchKey | shortcut | tile | widget | share | selectedText
//   takePending        {}  -> {"seq":N,"launch":Launch|null}     consumes a cold-start launch
//   launches  (stream) {}  -> {"seq":N,"launch":Launch}          (open-ended)
//   isDefault          {}  -> true | false
//   requestDefault     {}  -> "alreadyDefault"|"granted"|"declined"|"settingsOpened"
//   openSettings       {}  -> null
//   setShortcuts       {"shortcuts":[{"id":s,"label":s,"icon":s}…]}      -> null
//   requestPinShortcut {"id":s,"label":s,"icon":s}                       -> "requested"|"alreadyAdded"|"unsupported"
//   setTile            {"label":s,"icon":s,"action":s}                   -> null
//   requestAddTile     {}  -> "added"|"alreadyAdded"|"notAdded"|"unsupported"
//   setWidget          {"label":s,"text":s,"icon":s,"action":s,"actions":[{id,label,icon}…]} -> null
//   requestPinWidget   {}  -> "requested"|"unsupported"
//   setEntryPoints     {"share":b,"selectedText":b,"searchKey":b}        -> null
//   setLockScreen      {"mode":"unlock"|"show"}                          -> null
//   endLockScreen      {}  -> null
//   keepScreenOn       {"on":b}                                          -> null
//
// action: "assist" (assistant gesture / ASSIST / VOICE_COMMAND / search key / share / selected
// text / tile or widget without an action), a shortcut id, or a tile/widget action. Canopy calls takePending, then opens `launches`, and drops seq <= the takePending seq
// (the host replays its cached last event to new subscribers).

// ----------------------------------------------------------------------------
// Node test-harness mock. `launch(...)` simulates an entry point: delivered live when
// subscribed, else kept pending for the next takePending. `hold(method)` keeps the next call
// of `method` unanswered until `release(method, resultJson?)`.
// ----------------------------------------------------------------------------

function _Assistant_installMock(bus) {
    var sinks = [];
    var seq = 0;
    var pending = null;
    var held = {};          // method -> true (hold next) | [resolve, defaultJson] (waiting)
    var state = {
        isDefault: false, shortcuts: [], tile: null, widget: null, screenOn: false,
        settingsOpened: 0, entryPoints: { share: false, selectedText: false, searchKey: false },
        lockScreen: 'unlock', lockEnded: 0, pinned: [], tileAdded: false, widgetPins: 0,
        calls: []
    };

    function launchOf(action, source, text, locked) {
        return { action: action, source: source || 'shortcut', text: text == null ? null : String(text), locked: !!locked };
    }

    function emit(launch) {
        seq++;
        var json = JSON.stringify({ seq: seq, launch: launch });
        for (var i = 0; i < sinks.length; i++) {
            try { sinks[i]('', json); } catch (e) { /* drop a dead sink */ }
        }
    }

    function answer(method, resolve, json) {
        if (held[method] === true) { held[method] = [resolve, json]; return; }
        resolve('', json);
    }

    bus.register('Assistant', function (method, args, resolve) {
        try {
            var a = typeof args === 'string' ? JSON.parse(args || '{}') : (args || {});
            state.calls.push(method);
            switch (method) {
                case 'launches':
                    sinks.push(resolve);
                    return;
                case 'takePending': {
                    var p = pending; pending = null;
                    if (p) { seq++; }
                    return answer(method, resolve, JSON.stringify({ seq: seq, launch: p }));
                }
                case 'isDefault':
                    return answer(method, resolve, state.isDefault ? 'true' : 'false');
                case 'requestDefault':
                    if (state.isDefault) { return answer(method, resolve, '"alreadyDefault"'); }
                    state.settingsOpened++;
                    return answer(method, resolve, '"settingsOpened"');
                case 'openSettings':
                    state.settingsOpened++;
                    return resolve('', 'null');
                case 'setShortcuts':
                    state.shortcuts = a.shortcuts || [];
                    return resolve('', 'null');
                case 'requestPinShortcut':
                    if (!a.id) { return resolve(JSON.stringify({ code: 'rejected', message: 'requestPinShortcut: empty id' }), ''); }
                    if (state.pinned.indexOf(a.id) >= 0) { return answer(method, resolve, '"alreadyAdded"'); }
                    state.pinned.push(a.id);
                    return answer(method, resolve, '"requested"');
                case 'setTile':
                    state.tile = { label: a.label, icon: a.icon, action: a.action };
                    return resolve('', 'null');
                case 'requestAddTile':
                    if (state.tileAdded) { return answer(method, resolve, '"alreadyAdded"'); }
                    state.tileAdded = true;
                    return answer(method, resolve, '"added"');
                case 'setWidget':
                    state.widget = a;
                    return resolve('', 'null');
                case 'requestPinWidget':
                    state.widgetPins++;
                    return answer(method, resolve, '"requested"');
                case 'setEntryPoints':
                    state.entryPoints = { share: !!a.share, selectedText: !!a.selectedText, searchKey: !!a.searchKey };
                    return resolve('', 'null');
                case 'setLockScreen':
                    state.lockScreen = a.mode === 'show' ? 'show' : 'unlock';
                    return resolve('', 'null');
                case 'endLockScreen':
                    state.lockEnded++;
                    return resolve('', 'null');
                case 'keepScreenOn':
                    state.screenOn = !!a.on;
                    return resolve('', 'null');
                default:
                    return resolve(JSON.stringify({ code: 'module_not_found', message: 'Assistant.' + method }), '');
            }
        } catch (e) {
            return resolve(JSON.stringify({ code: 'rejected', message: String(e) }), '');
        }
    });

    // Test drivers (not part of the device contract).
    return {
        /** Simulate an entry point: launch(action, source?, text?, locked?). */
        launch: function (action, source, text, locked) {
            var l = launchOf(action, source, text, locked);
            if (sinks.length) { emit(l); } else { pending = l; }
        },
        /** Keep the next call of `method` unanswered until release(method). */
        hold: function (method) { held[method] = true; },
        release: function (method, resultJson) {
            var h = held[method];
            delete held[method];
            if (Array.isArray(h)) { h[0]('', resultJson == null ? h[1] : resultJson); }
        },
        setDefault: function (b) { state.isDefault = !!b; },
        state: function () { return state; }
    };
}

if (typeof module !== 'undefined' && module.exports) {
    module.exports = { installMock: _Assistant_installMock };
}
