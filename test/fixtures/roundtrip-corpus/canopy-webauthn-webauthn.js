// Canopy WebAuthn FFI — Web Authentication API bindings
//
// Imported in WebAuthn.can and WebAuthn/Encoding.can via:
//   foreign import javascript "external/webauthn.js" as WebAuthnFFI


// ============================================================================
// RESULT / MAYBE CONSTRUCTORS
// ============================================================================

var _WebAuthn_Just = function(a) { return __canopy_debug ? { $: 'Just', a: a } : { $: 0, a: a }; };
var _WebAuthn_Nothing = __canopy_debug ? { $: 'Nothing' } : { $: 1 };


// ============================================================================
// ERROR CONSTRUCTORS
// ============================================================================

var _WebAuthn_NotAllowed = __canopy_debug ? { $: 'NotAllowed' } : { $: 0 };
var _WebAuthn_InvalidState = __canopy_debug ? { $: 'InvalidState' } : { $: 1 };
var _WebAuthn_NotSupported = __canopy_debug ? { $: 'NotSupported' } : { $: 2 };
var _WebAuthn_SecurityError = __canopy_debug ? { $: 'SecurityError' } : { $: 3 };
var _WebAuthn_AbortError = __canopy_debug ? { $: 'AbortError' } : { $: 4 };
function _WebAuthn_UnknownError(msg) { return __canopy_debug ? { $: 'UnknownError', a: msg } : { $: 5, a: msg }; }
var _WebAuthn_ApiUnavailable = __canopy_debug ? { $: 'ApiUnavailable' } : { $: 6 };


// ============================================================================
// ATTACHMENT CONSTRUCTORS
// ============================================================================

var _WebAuthn_Platform = __canopy_debug ? { $: 'Platform' } : { $: 0 };
var _WebAuthn_CrossPlatform = __canopy_debug ? { $: 'CrossPlatform' } : { $: 1 };


// ============================================================================
// TRANSPORT CONSTRUCTORS
// ============================================================================

var _WebAuthn_Usb = __canopy_debug ? { $: 'Usb' } : { $: 0 };
var _WebAuthn_Nfc = __canopy_debug ? { $: 'Nfc' } : { $: 1 };
var _WebAuthn_Ble = __canopy_debug ? { $: 'Ble' } : { $: 2 };
var _WebAuthn_Internal = __canopy_debug ? { $: 'Internal' } : { $: 3 };
var _WebAuthn_Hybrid = __canopy_debug ? { $: 'Hybrid' } : { $: 4 };


// ============================================================================
// COSE ALGORITHM CONSTRUCTORS
// ============================================================================

var _WebAuthn_ES256 = __canopy_debug ? { $: 'ES256' } : { $: 0 };
var _WebAuthn_RS256 = __canopy_debug ? { $: 'RS256' } : { $: 1 };
var _WebAuthn_EdDSA = __canopy_debug ? { $: 'EdDSA' } : { $: 2 };
function _WebAuthn_CustomAlgorithm(n) { return __canopy_debug ? { $: 'CustomAlgorithm', a: n } : { $: 3, a: n }; }


// ============================================================================
// BASE64URL ENCODING/DECODING
// ============================================================================

/**
 * Encode Bytes (DataView) to a base64url string without padding.
 * @canopy-type Bytes -> String
 * @name toBase64Url
 */
function toBase64Url(dataView)
{
	var uint8 = new Uint8Array(dataView.buffer, dataView.byteOffset, dataView.byteLength);
	var binary = '';
	for (var i = 0; i < uint8.length; i++)
	{
		binary += String.fromCharCode(uint8[i]);
	}
	return btoa(binary)
		.replace(/\+/g, '-')
		.replace(/\//g, '_')
		.replace(/=+$/, '');
}

/**
 * Decode a base64url string to Bytes (DataView).
 * Returns Maybe Bytes.
 * @canopy-type String -> Maybe Bytes
 * @name fromBase64Url
 */
function fromBase64Url(str)
{
	try
	{
		var base64 = str.replace(/-/g, '+').replace(/_/g, '/');
		while (base64.length % 4 !== 0)
		{
			base64 += '=';
		}
		var binary = atob(base64);
		var bytes = new Uint8Array(binary.length);
		for (var i = 0; i < binary.length; i++)
		{
			bytes[i] = binary.charCodeAt(i);
		}
		return _WebAuthn_Just(new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength));
	}
	catch(e)
	{
		return _WebAuthn_Nothing;
	}
}


// ============================================================================
// HELPER: BYTES CONVERSION
// ============================================================================

/**
 * Convert DataView (Canopy Bytes) to ArrayBuffer for WebAuthn API.
 */
function _WebAuthn_toArrayBuffer(dataView)
{
	return dataView.buffer.slice(dataView.byteOffset, dataView.byteOffset + dataView.byteLength);
}

/**
 * Convert ArrayBuffer to DataView (Canopy Bytes).
 */
function _WebAuthn_toDataView(arrayBuffer)
{
	return new DataView(arrayBuffer);
}

/**
 * Convert Uint8Array to DataView (Canopy Bytes).
 */
function _WebAuthn_uint8ToDataView(uint8)
{
	return new DataView(uint8.buffer, uint8.byteOffset, uint8.byteLength);
}


// ============================================================================
// HELPER: LIST CONVERSION
// ============================================================================

/**
 * Convert a Canopy List to a JavaScript array.
 */
function _WebAuthn_listToArray(list)
{
	var arr = [];
	while (list.b)
	{
		arr.push(list.a);
		list = list.b;
	}
	return arr;
}

/**
 * Convert a JavaScript array to a Canopy List.
 */
function _WebAuthn_arrayToList(arr)
{
	var list = _List_Nil;
	for (var i = arr.length - 1; i >= 0; i--)
	{
		list = _List_Cons(arr[i], list);
	}
	return list;
}


// ============================================================================
// HELPER: TRANSPORT CONVERSION
// ============================================================================

function _WebAuthn_transportToString(t)
{
	var tag = __canopy_debug ? t.$ : t.$;
	switch (tag)
	{
		case (__canopy_debug ? 'Usb' : 0): return 'usb';
		case (__canopy_debug ? 'Nfc' : 1): return 'nfc';
		case (__canopy_debug ? 'Ble' : 2): return 'ble';
		case (__canopy_debug ? 'Internal' : 3): return 'internal';
		case (__canopy_debug ? 'Hybrid' : 4): return 'hybrid';
		default: return 'internal';
	}
}

function _WebAuthn_transportFromString(str)
{
	switch (str)
	{
		case 'usb': return _WebAuthn_Usb;
		case 'nfc': return _WebAuthn_Nfc;
		case 'ble': return _WebAuthn_Ble;
		case 'internal': return _WebAuthn_Internal;
		case 'hybrid': return _WebAuthn_Hybrid;
		default: return _WebAuthn_Internal;
	}
}


// ============================================================================
// HELPER: ATTACHMENT CONVERSION
// ============================================================================

function _WebAuthn_attachmentFromString(str)
{
	if (str === 'platform') return _WebAuthn_Just(_WebAuthn_Platform);
	if (str === 'cross-platform') return _WebAuthn_Just(_WebAuthn_CrossPlatform);
	return _WebAuthn_Nothing;
}


// ============================================================================
// HELPER: COSE ALGORITHM CONVERSION
// ============================================================================

function _WebAuthn_coseFromInt(n)
{
	if (n === -7) return _WebAuthn_ES256;
	if (n === -257) return _WebAuthn_RS256;
	if (n === -8) return _WebAuthn_EdDSA;
	return _WebAuthn_CustomAlgorithm(n);
}

function _WebAuthn_coseToInt(alg)
{
	var tag = __canopy_debug ? alg.$ : alg.$;
	switch (tag)
	{
		case (__canopy_debug ? 'ES256' : 0): return -7;
		case (__canopy_debug ? 'RS256' : 1): return -257;
		case (__canopy_debug ? 'EdDSA' : 2): return -8;
		case (__canopy_debug ? 'CustomAlgorithm' : 3): return alg.a;
		default: return -7;
	}
}


// ============================================================================
// HELPER: ERROR MAPPING
// ============================================================================

function _WebAuthn_mapError(e)
{
	if (e.name === 'NotAllowedError') return _WebAuthn_NotAllowed;
	if (e.name === 'InvalidStateError') return _WebAuthn_InvalidState;
	if (e.name === 'NotSupportedError') return _WebAuthn_NotSupported;
	if (e.name === 'SecurityError') return _WebAuthn_SecurityError;
	if (e.name === 'AbortError') return _WebAuthn_AbortError;
	return _WebAuthn_UnknownError(e.message || String(e));
}


// ============================================================================
// SHARED ABORT CONTROLLER
// ============================================================================

/**
 * Create a fresh AbortController for a single WebAuthn operation.
 * Each call/create operation gets its own controller so that cancelling
 * one operation does not abort another in-flight operation.
 * @returns {AbortController}
 */
function _WebAuthn_newAbortController()
{
	return new AbortController();
}


// ============================================================================
// HELPER: BUILD CREATION OPTIONS
// ============================================================================

function _WebAuthn_buildCreationOptions(opts)
{
	var pubKey = {
		rp: { name: opts.rp.name },
		user: {
			id: _WebAuthn_toArrayBuffer(opts.user.id),
			name: opts.user.name,
			displayName: opts.user.displayName
		},
		challenge: _WebAuthn_toArrayBuffer(opts.challenge),
		pubKeyCredParams: _WebAuthn_listToArray(opts.pubKeyCredParams).map(function(p) {
			return { type: p.credentialType, alg: _WebAuthn_coseToInt(p.alg) };
		})
	};

	if (opts.rp.id.$ === (__canopy_debug ? 'Just' : 0))
	{
		pubKey.rp.id = opts.rp.id.a;
	}

	if (opts.timeout.$ === (__canopy_debug ? 'Just' : 0))
	{
		pubKey.timeout = opts.timeout.a;
	}

	var excludeCreds = _WebAuthn_listToArray(opts.excludeCredentials);
	if (excludeCreds.length > 0)
	{
		pubKey.excludeCredentials = excludeCreds.map(function(d) {
			return {
				type: 'public-key',
				id: _WebAuthn_toArrayBuffer(d.id),
				transports: _WebAuthn_listToArray(d.transports).map(_WebAuthn_transportToString)
			};
		});
	}

	if (opts.authenticatorSelection.$ === (__canopy_debug ? 'Just' : 0))
	{
		var sel = opts.authenticatorSelection.a;
		var authSel = {
			residentKey: _WebAuthn_residentKeyToString(sel.residentKey),
			userVerification: _WebAuthn_userVerificationToString(sel.userVerification)
		};
		if (sel.authenticatorAttachment.$ === (__canopy_debug ? 'Just' : 0))
		{
			authSel.authenticatorAttachment =
				(sel.authenticatorAttachment.a.$ === (__canopy_debug ? 'Platform' : 0))
					? 'platform' : 'cross-platform';
		}
		pubKey.authenticatorSelection = authSel;
	}

	pubKey.attestation = _WebAuthn_attestationToString(opts.attestation);

	return pubKey;
}


// ============================================================================
// HELPER: STRING CONVERSIONS FOR OPTIONS
// ============================================================================

function _WebAuthn_residentKeyToString(rk)
{
	var tag = __canopy_debug ? rk.$ : rk.$;
	switch (tag)
	{
		case (__canopy_debug ? 'ResidentKeyDiscouraged' : 0): return 'discouraged';
		case (__canopy_debug ? 'ResidentKeyPreferred' : 1): return 'preferred';
		case (__canopy_debug ? 'ResidentKeyRequired' : 2): return 'required';
		default: return 'preferred';
	}
}

function _WebAuthn_userVerificationToString(uv)
{
	var tag = __canopy_debug ? uv.$ : uv.$;
	switch (tag)
	{
		case (__canopy_debug ? 'VerificationRequired' : 0): return 'required';
		case (__canopy_debug ? 'VerificationPreferred' : 1): return 'preferred';
		case (__canopy_debug ? 'VerificationDiscouraged' : 2): return 'discouraged';
		default: return 'preferred';
	}
}

function _WebAuthn_attestationToString(att)
{
	var tag = __canopy_debug ? att.$ : att.$;
	switch (tag)
	{
		case (__canopy_debug ? 'AttestationNone' : 0): return 'none';
		case (__canopy_debug ? 'AttestationIndirect' : 1): return 'indirect';
		case (__canopy_debug ? 'AttestationDirect' : 2): return 'direct';
		case (__canopy_debug ? 'AttestationEnterprise' : 3): return 'enterprise';
		default: return 'none';
	}
}


// ============================================================================
// HELPER: PARSE REGISTRATION RESPONSE
// ============================================================================

function _WebAuthn_parseRegistrationResponse(credential)
{
	var response = credential.response;

	var transports = _WebAuthn_arrayToList(
		(typeof response.getTransports === 'function')
			? response.getTransports().map(_WebAuthn_transportFromString)
			: []
	);

	var publicKey = _WebAuthn_Nothing;
	if (typeof response.getPublicKey === 'function')
	{
		var pk = response.getPublicKey();
		if (pk)
		{
			publicKey = _WebAuthn_Just(_WebAuthn_toDataView(pk));
		}
	}

	var publicKeyAlgorithm = _WebAuthn_Nothing;
	if (typeof response.getPublicKeyAlgorithm === 'function')
	{
		var algo = response.getPublicKeyAlgorithm();
		if (algo !== undefined && algo !== null)
		{
			publicKeyAlgorithm = _WebAuthn_Just(_WebAuthn_coseFromInt(algo));
		}
	}

	var authenticatorData = _WebAuthn_Nothing;
	if (typeof response.getAuthenticatorData === 'function')
	{
		var ad = response.getAuthenticatorData();
		if (ad)
		{
			authenticatorData = _WebAuthn_Just(_WebAuthn_toDataView(ad));
		}
	}

	var attachment = _WebAuthn_Nothing;
	if (credential.authenticatorAttachment)
	{
		attachment = _WebAuthn_attachmentFromString(credential.authenticatorAttachment);
	}

	var credProps = _WebAuthn_Nothing;
	var extensionResults = credential.getClientExtensionResults();
	if (extensionResults && extensionResults.credProps)
	{
		var isDisc = _WebAuthn_Nothing;
		if (extensionResults.credProps.rk !== undefined)
		{
			isDisc = _WebAuthn_Just(extensionResults.credProps.rk);
		}
		credProps = _WebAuthn_Just({ isDiscoverable: isDisc });
	}

	return {
		id: credential.id,
		rawId: _WebAuthn_toDataView(credential.rawId),
		response: {
			clientDataJSON: _WebAuthn_toDataView(response.clientDataJSON),
			attestationObject: _WebAuthn_toDataView(response.attestationObject),
			transports: transports,
			publicKey: publicKey,
			publicKeyAlgorithm: publicKeyAlgorithm,
			authenticatorData: authenticatorData
		},
		authenticatorAttachment: attachment,
		clientExtensionResults: { credProps: credProps }
	};
}


// ============================================================================
// HELPER: PARSE AUTHENTICATION RESPONSE
// ============================================================================

function _WebAuthn_parseAuthenticationResponse(credential)
{
	var response = credential.response;

	var userHandle = _WebAuthn_Nothing;
	if (response.userHandle && response.userHandle.byteLength > 0)
	{
		userHandle = _WebAuthn_Just(_WebAuthn_toDataView(response.userHandle));
	}

	var attachment = _WebAuthn_Nothing;
	if (credential.authenticatorAttachment)
	{
		attachment = _WebAuthn_attachmentFromString(credential.authenticatorAttachment);
	}

	var credProps = _WebAuthn_Nothing;
	var extensionResults = credential.getClientExtensionResults();
	if (extensionResults && extensionResults.credProps)
	{
		var isDisc = _WebAuthn_Nothing;
		if (extensionResults.credProps.rk !== undefined)
		{
			isDisc = _WebAuthn_Just(extensionResults.credProps.rk);
		}
		credProps = _WebAuthn_Just({ isDiscoverable: isDisc });
	}

	return {
		id: credential.id,
		rawId: _WebAuthn_toDataView(credential.rawId),
		response: {
			clientDataJSON: _WebAuthn_toDataView(response.clientDataJSON),
			authenticatorData: _WebAuthn_toDataView(response.authenticatorData),
			signature: _WebAuthn_toDataView(response.signature),
			userHandle: userHandle
		},
		authenticatorAttachment: attachment,
		clientExtensionResults: { credProps: credProps }
	};
}


// ============================================================================
// CREATE (REGISTER)
// ============================================================================

/**
 * Create a new credential via navigator.credentials.create().
 * @canopy-type RegistrationOptions -> Task Error RegistrationResponse
 * @name create
 */
function create(options)
{
	return _Scheduler_binding(function(callback)
	{
		if (typeof window === 'undefined' || !window.PublicKeyCredential)
		{
			callback(_Scheduler_fail(_WebAuthn_ApiUnavailable));
			return;
		}

		var controller = _WebAuthn_newAbortController();
		var pubKey = _WebAuthn_buildCreationOptions(options);

		navigator.credentials.create({
			publicKey: pubKey,
			signal: controller.signal
		}).then(function(credential)
		{
			callback(_Scheduler_succeed(_WebAuthn_parseRegistrationResponse(credential)));
		}).catch(function(e)
		{
			callback(_Scheduler_fail(_WebAuthn_mapError(e)));
		});
	});
}


// ============================================================================
// GET (AUTHENTICATE)
// ============================================================================

/**
 * Get an existing credential via navigator.credentials.get().
 * @canopy-type AuthenticationOptions -> Task Error AuthenticationResponse
 * @name get
 */
function get(options)
{
	return _Scheduler_binding(function(callback)
	{
		if (typeof window === 'undefined' || !window.PublicKeyCredential)
		{
			callback(_Scheduler_fail(_WebAuthn_ApiUnavailable));
			return;
		}

		var controller = _WebAuthn_newAbortController();

		var pubKey = {
			challenge: _WebAuthn_toArrayBuffer(options.challenge),
			userVerification: _WebAuthn_userVerificationToString(options.userVerification)
		};

		if (options.timeout.$ === (__canopy_debug ? 'Just' : 0))
		{
			pubKey.timeout = options.timeout.a;
		}

		if (options.rpId.$ === (__canopy_debug ? 'Just' : 0))
		{
			pubKey.rpId = options.rpId.a;
		}

		var allowCreds = _WebAuthn_listToArray(options.allowCredentials);
		if (allowCreds.length > 0)
		{
			pubKey.allowCredentials = allowCreds.map(function(d) {
				return {
					type: 'public-key',
					id: _WebAuthn_toArrayBuffer(d.id),
					transports: _WebAuthn_listToArray(d.transports).map(_WebAuthn_transportToString)
				};
			});
		}

		navigator.credentials.get({
			publicKey: pubKey,
			signal: controller.signal
		}).then(function(credential)
		{
			callback(_Scheduler_succeed(_WebAuthn_parseAuthenticationResponse(credential)));
		}).catch(function(e)
		{
			callback(_Scheduler_fail(_WebAuthn_mapError(e)));
		});
	});
}


// ============================================================================
// AVAILABILITY CHECKS
// ============================================================================

/**
 * Check if WebAuthn is available.
 *
 * @canopy-type () -> Task Never Capability.Available
 * @name isAvailable
 */
var isAvailable = function(_unit) {
	return _Scheduler_binding(function(callback) {
		try {
			if (typeof window !== 'undefined' && !!window.PublicKeyCredential) {
				callback(_Scheduler_succeed({ $: 'Supported' }));
			} else {
				callback(_Scheduler_succeed({ $: 'Unsupported' }));
			}
		} catch (e) {
			callback(_Scheduler_succeed({ $: 'Unsupported' }));
		}
	});
};

/**
 * Check if a platform authenticator is available.
 * @canopy-type Task Never Bool
 * @name isPlatformAuthenticatorAvailable
 */
var isPlatformAuthenticatorAvailable = _Scheduler_binding(function(callback)
{
	if (typeof window === 'undefined' || !window.PublicKeyCredential ||
		typeof PublicKeyCredential.isUserVerifyingPlatformAuthenticatorAvailable !== 'function')
	{
		callback(_Scheduler_succeed(false));
		return;
	}

	PublicKeyCredential.isUserVerifyingPlatformAuthenticatorAvailable()
		.then(function(available) { callback(_Scheduler_succeed(available)); })
		.catch(function() { callback(_Scheduler_succeed(false)); });
});
