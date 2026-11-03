// canopy/storage-secure — external FFI shim.
//
// IMPORTANT: src/Storage/Secure.can does NOT `foreign import` this file. Every native call it
// makes goes through `Native.Module` (canopy/native's external/native-module.js): the generic
// __canopy_call ABI, module "StorageSecure", methods get/set/remove. The REAL work lives in the
// host module:
//   • Android: com.canopyhost.modules.StorageSecureModule
//       ns "local"  -> SharedPreferences("canopy_local")
//       ns "secure" -> EncryptedSharedPreferences("canopy_secure") (androidx.security:security-crypto)
//   • iOS:     the "StorageSecure" NativeModule (UserDefaults / Keychain)
//
// So this file is a THIN companion, kept for two reasons (same posture as image.js):
//   1. It documents, in one place, the JSON wire shapes the host module must speak.
//   2. It provides the Node TEST-HARNESS mock so the package's pure logic can be exercised
//      off-device. On Hermes `module` is undefined and this whole block is skipped.
//
// THE WIRE CONTRACT (host module "StorageSecure"):
//   get    args {ns:"local"|"secure", key}          -> {value:<string>|null}
//   set    args {ns:"local"|"secure", key, value}   -> null
//   remove args {ns:"local"|"secure", key}          -> null
// Only short JSON-safe strings cross — never binary. `get` of an absent key returns
// {value:null} (success), which Storage.Secure decodes to `Nothing`.

// ----------------------------------------------------------------------------
// Node test-harness mock. Registers an in-memory "StorageSecure" module on the same mock-native
// bus the canopy/native harness installs, with one map per namespace so get/set/remove behave
// exactly like the host (absent key -> {value:null}, remove idempotent). Encryption is a no-op
// in the mock — the "secure" namespace is just a second map.
// ----------------------------------------------------------------------------

function _StorageSecure_installMock(bus) {
    // `bus` is harness/mock-native-modules.js's registry: bus.register(name, handler) where
    // handler(method, args, resolve) and resolve(errJson, resultJson) mirrors __canopy_resolve.
    var stores = { local: Object.create(null), secure: Object.create(null) };

    function storeFor(ns) {
        return stores[ns] || (stores[ns] = Object.create(null));
    }

    bus.register('StorageSecure', function (method, args, resolve) {
        try {
            var store = storeFor(args.ns);
            switch (method) {
                case 'get': {
                    var has = Object.prototype.hasOwnProperty.call(store, args.key);
                    return resolve('', JSON.stringify({ value: has ? store[args.key] : null }));
                }
                case 'set':
                    store[args.key] = String(args.value);
                    return resolve('', 'null');
                case 'remove':
                    delete store[args.key];
                    return resolve('', 'null');
                default:
                    return resolve(JSON.stringify({ code: 'module_not_found', message: 'StorageSecure.' + method }), '');
            }
        } catch (e) {
            return resolve(JSON.stringify({ code: 'rejected', message: String(e) }), '');
        }
    });
}

if (typeof module !== 'undefined' && module.exports) {
    module.exports = { installMock: _StorageSecure_installMock };
}
