// Canopy Debug Helpers FFI — Timestamp, deserialization, and sentinel values
//
// Imported in Debug/History.can and Debug/State.can via:
//   foreign import javascript "external/debug-helpers.js" as DebugHelpers


// ============================================================================
// TIMESTAMP
// ============================================================================

/**
 * Get the current timestamp in milliseconds since Unix epoch.
 * @canopy-type () -> Int
 * @name getCurrentTimestamp
 */
function getCurrentTimestamp(_v) {
    return Date.now();
}


// ============================================================================
// UNSAFE DESERIALIZATION
// ============================================================================

/**
 * Best-effort reconstruction of a Canopy value from its Debug.toString
 * representation. Used exclusively for importing debug history sessions.
 *
 * This is inherently unsafe — the string representation does not carry enough
 * type information to guarantee a correct reconstruction. It handles:
 *   - JSON-compatible values (strings, numbers, booleans, null)
 *   - Canopy records printed as { key = value, ... }
 *   - Lists printed as [a, b, c]
 *   - Custom types printed as ConstructorName arg1 arg2
 *
 * When reconstruction fails, returns an opaque placeholder object that
 * displays the original string in the debugger UI.
 *
 * @canopy-type String -> a
 * @name unsafeFromString
 */
function unsafeFromString(str) {
    return _unsafeFromStringImpl(str);
}

/**
 * Internal implementation of unsafeFromString.
 * Separated so the compiler does not infer a concrete return type
 * from the boolean/number/object literals within.
 */
function _unsafeFromStringImpl(str) {
    // Try JSON.parse first — handles strings, numbers, booleans, null, arrays, objects
    try {
        return JSON.parse(str);
    } catch (_e) {
        // Not valid JSON — fall through to Canopy-specific parsing
    }

    var trimmed = str.trim();

    // Handle Canopy booleans
    if (trimmed === 'True') return true;
    if (trimmed === 'False') return false;

    // Handle Nothing / Just
    if (trimmed === 'Nothing') return { $: 'Nothing' };
    if (trimmed.indexOf('Just ') === 0) {
        return { $: 'Just', a: unsafeFromString(trimmed.substring(5)) };
    }

    // Handle Ok / Err
    if (trimmed.indexOf('Ok ') === 0) {
        return { $: 'Ok', a: unsafeFromString(trimmed.substring(3)) };
    }
    if (trimmed.indexOf('Err ') === 0) {
        return { $: 'Err', a: unsafeFromString(trimmed.substring(4)) };
    }

    // Handle Canopy records: { key = value, key2 = value2 }
    if (trimmed.charAt(0) === '{' && trimmed.charAt(trimmed.length - 1) === '}') {
        var inner = trimmed.substring(1, trimmed.length - 1).trim();
        if (inner.length === 0) return {};

        var result = {};
        var fields = _splitFields(inner);
        for (var i = 0; i < fields.length; i++) {
            var eqIdx = fields[i].indexOf('=');
            if (eqIdx > 0) {
                var key = fields[i].substring(0, eqIdx).trim();
                var val = fields[i].substring(eqIdx + 1).trim();
                result[key] = unsafeFromString(val);
            }
        }
        return result;
    }

    // Handle lists: [a, b, c] -> Canopy linked list
    if (trimmed.charAt(0) === '[' && trimmed.charAt(trimmed.length - 1) === ']') {
        var listInner = trimmed.substring(1, trimmed.length - 1).trim();
        if (listInner.length === 0) return { $: '[]' };

        var elems = _splitFields(listInner);
        var list = { $: '[]' };
        for (var j = elems.length - 1; j >= 0; j--) {
            list = { $: '::', a: unsafeFromString(elems[j].trim()), b: list };
        }
        return list;
    }

    // Handle plain integers
    if (/^-?\d+$/.test(trimmed)) {
        return parseInt(trimmed, 10);
    }

    // Handle plain floats
    if (/^-?\d+\.\d+$/.test(trimmed)) {
        return parseFloat(trimmed);
    }

    // Handle quoted strings that Debug.toString may produce
    if (trimmed.charAt(0) === '"' && trimmed.charAt(trimmed.length - 1) === '"') {
        return trimmed.substring(1, trimmed.length - 1);
    }

    // Fallback: return an opaque placeholder preserving the original string
    return { __debugString__: str };
}

/**
 * Split a comma-separated string respecting nested braces and brackets.
 */
function _splitFields(str) {
    var parts = [];
    var depth = 0;
    var current = '';
    for (var i = 0; i < str.length; i++) {
        var ch = str.charAt(i);
        if (ch === '{' || ch === '[' || ch === '(') {
            depth++;
            current += ch;
        } else if (ch === '}' || ch === ']' || ch === ')') {
            depth--;
            current += ch;
        } else if (ch === ',' && depth === 0) {
            parts.push(current);
            current = '';
        } else {
            current += ch;
        }
    }
    if (current.trim().length > 0) {
        parts.push(current);
    }
    return parts;
}


// ============================================================================
// INITIAL MESSAGE SENTINEL
// ============================================================================

/**
 * An opaque sentinel value representing the "initial state" message.
 * Used when the debugger displays the initial state entry (before any
 * user messages have been dispatched).
 *
 * @canopy-type msg
 * @name initialMessage
 */
var initialMessage = { $: '__InitialState__' };
