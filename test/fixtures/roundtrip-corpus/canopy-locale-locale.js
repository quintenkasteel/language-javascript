// canopy/locale — Native.Locale web backend + Node test mock.
//
// `Native.Locale.info` goes through canopy/native's Native.Module ABI (__canopy_call, module
// "Locale"). On a real device the C++/JNI host answers it from the native LocaleModule
// (native/ios/CanopyLocaleModule.mm, native/android/LocaleModule.java). On the **web** there is no
// native host — so this file provides `installWebHost()`, a small composable web host for the
// "Locale" module that reads the browser locale from `navigator` + `Intl` and derives the
// measurement system exactly like the native backends (only US/LR/MM are imperial; GB is the UK
// system). A web Canopy app calls `installWebHost()` once at bootstrap (e.g.
// `require('@canopy/locale/external/locale.js').installWebHost()`); the host then answers every
// `NM.call "Locale" "info"` from the browser. Off-browser (Hermes/native, Node) it is a no-op.
//
// (The install is deliberately NOT triggered from inside Native.Locale.can: the Canopy compiler
// mis-handles a foreign-import IIFE whose body has non-trivial content reachable from a Task value,
// silently corrupting the module's codegen. Keeping the web host a plain JS export the bootstrap
// calls sidesteps that and keeps the native/Node path a clean bare `NM.call`.)
//
// WIRE CONTRACT (must match Native/Locale.can + the native backends):
//   info {} -> {languageTag, languageCode, regionCode, measurement, usesMetric, currencyCode, decimalSeparator}

'use strict';


// Compute the normalized Info JSON from the browser's locale (navigator + Intl). Pure read.
function compute() {
    var nav = (typeof navigator !== 'undefined') ? navigator : null;

    var tag = '';
    try {
        if (nav && nav.languages && nav.languages.length) { tag = nav.languages[0]; }
        else if (nav && nav.language) { tag = nav.language; }
        if (!tag && typeof Intl !== 'undefined' && typeof Intl.DateTimeFormat === 'function') {
            tag = Intl.DateTimeFormat().resolvedOptions().locale || '';
        }
    } catch (e) { /* fall through to default */ }
    if (!tag) { tag = 'en-US'; }
    tag = String(tag).replace(/_/g, '-');

    var parts = tag.split('-');
    var languageCode = parts[0] ? parts[0].toLowerCase() : '';

    // Region: a 2-letter (alpha) or 3-digit (UN M49) subtag; else maximize via Intl.Locale.
    var region = '';
    for (var i = 1; i < parts.length; i++) {
        var p = parts[i];
        if (/^[A-Za-z]{2}$/.test(p)) { region = p.toUpperCase(); break; }
        if (/^[0-9]{3}$/.test(p)) { region = p; break; }
    }
    if (!region) {
        try {
            if (typeof Intl !== 'undefined' && typeof Intl.Locale === 'function') {
                var loc = new Intl.Locale(tag);
                var max = (typeof loc.maximize === 'function') ? loc.maximize() : loc;
                region = (max.region || '').toUpperCase();
            }
        } catch (e2) { /* region stays '' -> defaults to metric below */ }
    }

    // The canonical rule (matches LocaleModule.java / CanopyLocaleModule.mm / Native.Locale.can):
    // only the US, Liberia, and Myanmar are imperial; GB is its own "uk" system.
    var imperial = (region === 'US' || region === 'LR' || region === 'MM');
    var measurement = imperial ? 'us' : (region === 'GB' ? 'uk' : 'metric');
    var usesMetric = !imperial;

    var decimalSeparator = '.';
    try {
        var sample = (1.1).toLocaleString(tag);
        var nonDigits = sample.replace(/[0-9]/g, '');
        if (nonDigits) { decimalSeparator = nonDigits.charAt(0); }
    } catch (e3) { /* keep '.' */ }

    var currencyCode = '';
    try {
        if (typeof Intl !== 'undefined' && typeof Intl.Locale === 'function') {
            var l2 = new Intl.Locale(tag);
            if (l2.currency) { currencyCode = String(l2.currency).toUpperCase(); }
        }
    } catch (e4) { /* leave '' */ }

    return JSON.stringify({
        languageTag: tag,
        languageCode: languageCode,
        regionCode: region,
        measurement: measurement,
        usesMetric: usesMetric,
        currencyCode: currencyCode,
        decimalSeparator: decimalSeparator
    });
}


function globalScope() {
    return (typeof globalThis !== 'undefined') ? globalThis
        : (typeof self !== 'undefined') ? self
        : (typeof window !== 'undefined') ? window : this;
}


// Install a composable web host for the "Locale" module — call once at a web app's bootstrap.
// Browser-only (requires `document`, so it is a no-op on Hermes/native and Node). Idempotent;
// delegates every non-Locale module to any host that was already installed.
function installWebHost() {
    if (typeof document === 'undefined' || typeof window === 'undefined'
        || typeof navigator === 'undefined' || typeof Intl === 'undefined') {
        return false;
    }
    var g = globalScope();
    if (g.__canopy_locale_web_installed) { return true; }
    g.__canopy_locale_web_installed = true;

    var prev = g.__canopy_call;
    g.__canopy_call = function (moduleName, method, argsJson, callId) {
        if (moduleName === 'Locale') {
            var ok = (method === 'info');
            var errJson = ok ? '' : JSON.stringify({ code: 'module_not_found', message: 'Locale.' + method });
            var resJson = ok ? compute() : '';
            // Settle on a microtask so native-module.js has registered the pending row first.
            var settle = function () { if (g.__canopy_resolve) { g.__canopy_resolve(callId, errJson, resJson); } };
            if (typeof Promise !== 'undefined') { Promise.resolve().then(settle); }
            else { setTimeout(settle, 0); }
            return 0;
        }
        return prev ? prev(moduleName, method, argsJson, callId) : -1;
    };
    return true;
}


// Node test-harness mock: register a "Locale" module on the canopy/native mock-native bus (mirrors
// canopy/navigation's lifecycle.js installMock). Pass `overrideJson` to choose the locale under test.
function installMock(bus, overrideJson) {
    bus.register('Locale', function (method, args, resolve) {
        if (method === 'info') {
            return resolve('', overrideJson || compute());
        }
        return resolve(JSON.stringify({ code: 'module_not_found', message: 'Locale.' + method }), '');
    });
}


if (typeof module !== 'undefined' && module.exports) {
    module.exports = { compute: compute, installWebHost: installWebHost, installMock: installMock };
}
