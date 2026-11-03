// canopy/album — external FFI shim.
//
// IMPORTANT: src/Album.can does NOT `foreign import` this file. Every native call it makes
// goes through `Native.Module` (canopy/native's external/native-module.js): the generic
// __canopy_call ABI, module "Album", method save. The REAL work lives in the host module:
//   • Android: com.canopyhost.modules.AlbumModule  (MediaStore insert + the blob bridge)
//   • iOS:     the "Album" NativeModule (PHPhotoLibrary + the CGImage<->Blob bridge)
//
// So this file is a THIN companion, kept for two reasons:
//   1. It documents, in one place, the JSON wire shapes the host module must speak — the
//      contract the AlbumModule.java <-> Album.can pair agree on.
//   2. It provides the Node TEST-HARNESS mock so `canopy/album`'s pure logic can be exercised
//      off-device (mirrors image.js / native-module.js's harness mock). On Hermes `module`
//      is undefined and this whole block is skipped — the package behaves as if absent.
//
// THE WIRE CONTRACT (host module "Album"):
//   save   args {image:<handle>, format:"jpeg"|"png"} -> {uri:"content://…"}
// Binary NEVER appears here: only the int handle + JSON. The handle names a Blob in the
// native BlobRegistry (canopy/native host/shared/cpp/CanopyBlobs.h); the host reads it with
// CanopyBlobs.nativeBlobGetBitmap and writes the bitmap into MediaStore. The handle is NOT
// consumed (no release) — the caller releases it.

// ----------------------------------------------------------------------------
// Node test-harness mock. Registers an in-memory "Album" module on the same mock-native
// bus the canopy/native harness installs, so Album.save resolves without a device. The
// shapes match the wire contract above so the Canopy decoders are exercised for real.
// ----------------------------------------------------------------------------

function _Album_installMock(bus) {
    // `bus` is harness/mock-native-modules.js's registry: bus.register(name, handler) where
    // handler(method, args, resolve) and resolve(errJson, resultJson) mirrors __canopy_resolve.
    bus.register('Album', function (method, args, resolve) {
        try {
            switch (method) {
                case 'save': {
                    var ext = (args.format === 'png') ? 'png' : 'jpg';
                    return resolve('', JSON.stringify({
                        uri: 'content://media/external/images/media/mock-' + args.image + '.' + ext
                    }));
                }
                default:
                    return resolve(JSON.stringify({ code: 'module_not_found', message: 'Album.' + method }), '');
            }
        } catch (e) {
            return resolve(JSON.stringify({ code: 'rejected', message: String(e) }), '');
        }
    });
}

if (typeof module !== 'undefined' && module.exports) {
    module.exports = { installMock: _Album_installMock };
}
