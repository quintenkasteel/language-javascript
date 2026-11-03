// canopy/voice — Voice external FFI shim.
//
// IMPORTANT: src/Voice.can does NOT `foreign import` this file. Every native call goes through
// `Native.Module` (canopy/native's generic __canopy_call / __canopy_cancel ABI), module "Voice".
// The real work lives in the host: com.canopyhost.modules.VoiceModule + com.canopyhost.voice.*
// (OkHttp websocket, AudioRecord, AudioTrack), pushing stream events via StreamingBridge.emit
// (backed by the C++ canopy::StreamingJniModule("Voice")). PCM never crosses into JS.
//
// This file is a THIN companion: (1) it documents the JSON wire shapes in one place, and (2) it
// provides a Node TEST-HARNESS mock. On Hermes `module` is undefined and the export is skipped.
//
// THE WIRE CONTRACT (host module "Voice"):
//   sync        (one-shot) {}                 -> {"seq":N}   current event sequence number
//   events      (stream)   {}                 -> {"seq":N,"event":<json>}  (open-ended)
//   connect     (one-shot) <Options JSON>     -> null
//   disconnect  (one-shot) {}                 -> null
//   listen      (one-shot) {"frame":<json|null>} -> null
//   stopMic     (one-shot) {}                 -> null
//   flush       (one-shot) {}                 -> null
//   send        (one-shot) {"frame":<json>}   -> null
//
// Options JSON (Voice.encodeOptions): url, headers [[k,v]…], hello, micRate, micFrameMs,
// micSource, micEffects, playbackRate, playbackUsage, duckOthers, retryMinMs, retryMaxMs,
// noRetryCodes [int], pingMs, protocol {typeField, streamStart, rateField, streamEnd,
// flushOn [str], closeMicOn [str], turnDone, followUpField, followUpFrame, replies [[type,frame]…]}.
//
// Stale-replay guard: the host caches the LAST event per channel and primes every new subscriber
// with it. Every event therefore carries a strictly increasing `seq`; the Canopy side calls
// `sync` before opening `events` and drops seq <= that floor.
//
// `event` is either a server JSON frame, forwarded unchanged, or a client event:
//   {"type":"client.connected"}
//   {"type":"client.disconnected","reason":s,"code":n,"retry_ms":n}   retry_ms -1 = not retrying
//   {"type":"client.mic","open":b}
//   {"type":"client.permission","granted":b}
//   {"type":"client.playback","playing":b}
//   {"type":"client.error","code":"not_connected"|"mic_failed"|"playback_failed"|"bad_command","message":s}

// ----------------------------------------------------------------------------
// Node test-harness mock: an in-memory "Voice" module on the canopy/native mock bus. It keeps no
// socket; `listen` opens a pretend mic (client.mic) when "connected". Test drivers let a test
// push server frames and client events.
// ----------------------------------------------------------------------------

function _Voice_installMock(bus) {
    var sinks = [];
    var seq = 0;
    var connected = false;
    var micOpen = false;
    var sent = [];

    function push(event) {
        seq++;
        var json = JSON.stringify({ seq: seq, event: event });
        for (var i = 0; i < sinks.length; i++) {
            try { sinks[i]('', json); } catch (e) { /* drop a dead sink */ }
        }
    }

    bus.register('Voice', function (method, args, resolve) {
        try {
            var a = typeof args === 'string' ? JSON.parse(args || '{}') : (args || {});
            switch (method) {
                case 'events':
                    sinks.push(resolve);
                    return;
                case 'sync':
                    return resolve('', JSON.stringify({ seq: seq }));
                case 'connect':
                    resolve('', 'null');
                    if (!connected) { connected = true; push({ type: 'client.connected' }); }
                    return;
                case 'disconnect':
                    resolve('', 'null');
                    if (micOpen) { micOpen = false; push({ type: 'client.mic', open: false }); }
                    if (connected) {
                        connected = false;
                        push({ type: 'client.disconnected', reason: 'closed by app', code: 1000, retry_ms: -1 });
                    }
                    return;
                case 'listen':
                    resolve('', 'null');
                    if (!connected) { return push({ type: 'client.error', code: 'not_connected', message: 'not connected' }); }
                    if (a.frame !== null && a.frame !== undefined) { sent.push(a.frame); }
                    if (!micOpen) { micOpen = true; push({ type: 'client.mic', open: true }); }
                    return;
                case 'stopMic':
                    resolve('', 'null');
                    if (micOpen) { micOpen = false; push({ type: 'client.mic', open: false }); }
                    return;
                case 'flush':
                    return resolve('', 'null');
                case 'send':
                    resolve('', 'null');
                    if (!connected) { return push({ type: 'client.error', code: 'not_connected', message: 'not connected' }); }
                    sent.push(a.frame);
                    return;
                default:
                    return resolve(JSON.stringify({ code: 'module_not_found', message: 'Voice.' + method }), '');
            }
        } catch (e) {
            return resolve(JSON.stringify({ code: 'rejected', message: String(e) }), '');
        }
    });

    // Test drivers (not part of the device contract).
    return {
        pushServer: function (frame) { push(frame); },
        pushClient: function (event) { push(event); },
        sent: function () { return sent.slice(); },
        micOpen: function () { return micOpen; }
    };
}

if (typeof module !== 'undefined' && module.exports) {
    module.exports = { installMock: _Voice_installMock };
}
