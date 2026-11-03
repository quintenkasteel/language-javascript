// Canopy String FFI — String manipulation primitives
//
// Imported in String.can via:
//   foreign import javascript "external/string.js" as StringFFI


/**
 * Prepend a character to a string.
 * @canopy-type Char -> String -> String
 * @name cons
 * @param {string} chr - Single character
 * @param {string} str - String to prepend to
 * @returns {string} Character followed by string
 */
var cons = F2(function(chr, str)
{
	return chr + str;
});

/**
 * Split a non-empty string into its first character and remaining string.
 * Returns Nothing for empty strings.
 * @canopy-type String -> Maybe ( Char, String )
 * @name uncons
 * @param {string} string - Input string
 * @returns {Object} Just (char, rest) or Nothing
 */
function uncons(string)
{
	var word = string.charCodeAt(0);
	return !isNaN(word)
		? _Maybe_Just(
			0xD800 <= word && word <= 0xDBFF
				? _Utils_Tuple2(_Utils_chr(string[0] + string[1]), string.slice(2))
				: _Utils_Tuple2(_Utils_chr(string[0]), string.slice(1))
		)
		: _Maybe_Nothing;
}

/**
 * Append two strings.
 * @canopy-type String -> String -> String
 * @name append
 * @param {string} a - First string
 * @param {string} b - Second string
 * @returns {string} Concatenated string
 */
var append = F2(function(a, b)
{
	return a + b;
});

/**
 * Get the length of a string in UTF-16 code units.
 * @canopy-type String -> Int
 * @name length
 * @param {string} str - Input string
 * @returns {number} Length of string
 */
function length(str)
{
	return str.length;
}

/**
 * Transform every character in a string.
 * Handles surrogate pairs correctly for Unicode characters.
 * @canopy-type (Char -> Char) -> String -> String
 * @name map
 * @param {function} func - Character transformation
 * @param {string} string - Input string
 * @returns {string} Transformed string
 */
var map = F2(function(func, string)
{
	var len = string.length;
	var array = new Array(len);
	var i = 0;
	while (i < len)
	{
		var word = string.charCodeAt(i);
		if (0xD800 <= word && word <= 0xDBFF)
		{
			array[i] = func(_Utils_chr(string[i] + string[i+1]));
			i += 2;
			continue;
		}
		array[i] = func(_Utils_chr(string[i]));
		i++;
	}
	return array.join('');
});

/**
 * Keep only characters that satisfy the predicate.
 * @canopy-type (Char -> Bool) -> String -> String
 * @name filter
 * @param {function} isGood - Predicate function
 * @param {string} str - Input string
 * @returns {string} Filtered string
 */
var filter = F2(function(isGood, str)
{
	var arr = [];
	var len = str.length;
	var i = 0;
	while (i < len)
	{
		var char = str[i];
		var word = str.charCodeAt(i);
		i++;
		if (0xD800 <= word && word <= 0xDBFF)
		{
			char += str[i];
			i++;
		}

		if (isGood(_Utils_chr(char)))
		{
			arr.push(char);
		}
	}
	return arr.join('');
});

/**
 * Reverse a string, preserving surrogate pairs.
 * @canopy-type String -> String
 * @name reverse
 * @param {string} str - Input string
 * @returns {string} Reversed string
 */
function reverse(str)
{
	return Array.from(str).reverse().join('');
}

/**
 * Reduce a string from the left, one character at a time.
 * @canopy-type (Char -> b -> b) -> b -> String -> b
 * @name foldl
 * @param {function} func - Reducer function
 * @param {*} state - Initial accumulator
 * @param {string} string - Input string
 * @returns {*} Final accumulator value
 */
var foldl = F3(function(func, state, string)
{
	var len = string.length;
	var i = 0;
	while (i < len)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		i++;
		if (0xD800 <= word && word <= 0xDBFF)
		{
			char += string[i];
			i++;
		}
		state = A2(func, _Utils_chr(char), state);
	}
	return state;
});

/**
 * Reduce a string from the right, one character at a time.
 * @canopy-type (Char -> b -> b) -> b -> String -> b
 * @name foldr
 * @param {function} func - Reducer function
 * @param {*} state - Initial accumulator
 * @param {string} string - Input string
 * @returns {*} Final accumulator value
 */
var foldr = F3(function(func, state, string)
{
	var i = string.length;
	while (i-- > 0)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		if (0xDC00 <= word && word <= 0xDFFF)
		{
			if (i > 0)
			{
				i--;
				char = string[i] + char;
			}
			else
			{
				// Lone low surrogate at position 0 — replace with U+FFFD
				char = '\uFFFD';
			}
		}
		state = A2(func, _Utils_chr(char), state);
	}
	return state;
});

/**
 * Split a string on a given separator.
 * @canopy-type String -> String -> List String
 * @name split
 * @param {string} sep - Separator
 * @param {string} str - String to split
 * @returns {Object} Canopy List of string segments
 */
var split = F2(function(sep, str)
{
	return _List_fromArray(str.split(sep));
});

/**
 * Join a list of strings with a separator.
 * @canopy-type String -> List String -> String
 * @name join
 * @param {string} sep - Separator
 * @param {Object} strs - Canopy List of strings
 * @returns {string} Joined string
 */
var join = F2(function(sep, strs)
{
	return _List_toArray(strs).join(sep);
});

/**
 * Extract a substring given start and end indices.
 * @canopy-type Int -> Int -> String -> String
 * @name slice
 * @param {number} start - Start index (inclusive)
 * @param {number} end - End index (exclusive)
 * @param {string} str - Input string
 * @returns {string} Substring
 */
var slice = F3(function(start, end, str) {
	return str.slice(start, end);
});

/**
 * Remove whitespace from both ends of a string.
 * @canopy-type String -> String
 * @name trim
 * @param {string} str - Input string
 * @returns {string} Trimmed string
 */
function trim(str)
{
	return str.trim();
}

/**
 * Remove whitespace from the beginning of a string.
 * @canopy-type String -> String
 * @name trimLeft
 * @param {string} str - Input string
 * @returns {string} Left-trimmed string
 */
function trimLeft(str)
{
	return str.replace(/^\s+/, '');
}

/**
 * Remove whitespace from the end of a string.
 * @canopy-type String -> String
 * @name trimRight
 * @param {string} str - Input string
 * @returns {string} Right-trimmed string
 */
function trimRight(str)
{
	return str.replace(/\s+$/, '');
}

/**
 * Break a string into words separated by whitespace.
 * @canopy-type String -> List String
 * @name words
 * @param {string} str - Input string
 * @returns {Object} Canopy List of words
 */
function words(str)
{
	return _List_fromArray(str.trim().split(/\s+/g));
}

/**
 * Break a string into lines.
 * @canopy-type String -> List String
 * @name lines
 * @param {string} str - Input string
 * @returns {Object} Canopy List of lines
 */
function lines(str)
{
	return _List_fromArray(str.split(/\r\n|\r|\n/g));
}

/**
 * Convert a string to all upper case.
 * @canopy-type String -> String
 * @name toUpper
 * @param {string} str - Input string
 * @returns {string} Uppercased string
 */
function toUpper(str)
{
	return str.toUpperCase();
}

/**
 * Convert a string to all lower case.
 * @canopy-type String -> String
 * @name toLower
 * @param {string} str - Input string
 * @returns {string} Lowercased string
 */
function toLower(str)
{
	return str.toLowerCase();
}

/**
 * Determine whether any character satisfies the predicate.
 * @canopy-type (Char -> Bool) -> String -> Bool
 * @name any
 * @param {function} isGood - Predicate function
 * @param {string} string - Input string
 * @returns {boolean} True if any character matches
 */
var any = F2(function(isGood, string)
{
	var i = string.length;
	while (i-- > 0)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		if (0xDC00 <= word && word <= 0xDFFF)
		{
			i--;
			char = string[i] + char;
		}
		if (isGood(_Utils_chr(char)))
		{
			return true;
		}
	}
	return false;
});

/**
 * Determine whether all characters satisfy the predicate.
 * @canopy-type (Char -> Bool) -> String -> Bool
 * @name all
 * @param {function} isGood - Predicate function
 * @param {string} string - Input string
 * @returns {boolean} True if all characters match
 */
var all = F2(function(isGood, string)
{
	var i = string.length;
	while (i-- > 0)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		if (0xDC00 <= word && word <= 0xDFFF)
		{
			i--;
			char = string[i] + char;
		}
		if (!isGood(_Utils_chr(char)))
		{
			return false;
		}
	}
	return true;
});

/**
 * Check if the second string contains the first.
 * @canopy-type String -> String -> Bool
 * @name contains
 * @param {string} sub - Substring to search for
 * @param {string} str - String to search in
 * @returns {boolean} True if sub is found in str
 */
var contains = F2(function(sub, str)
{
	return str.indexOf(sub) > -1;
});

/**
 * Check if the second string starts with the first.
 * @canopy-type String -> String -> Bool
 * @name startsWith
 * @param {string} sub - Prefix to check
 * @param {string} str - String to check
 * @returns {boolean} True if str starts with sub
 */
var startsWith = F2(function(sub, str)
{
	return str.indexOf(sub) === 0;
});

/**
 * Check if the second string ends with the first.
 * @canopy-type String -> String -> Bool
 * @name endsWith
 * @param {string} sub - Suffix to check
 * @param {string} str - String to check
 * @returns {boolean} True if str ends with sub
 */
var endsWith = F2(function(sub, str)
{
	return str.length >= sub.length &&
		str.lastIndexOf(sub) === str.length - sub.length;
});

/**
 * Get all indices where a substring appears.
 * @canopy-type String -> String -> List Int
 * @name indexes
 * @param {string} sub - Substring to find
 * @param {string} str - String to search
 * @returns {Object} Canopy List of indices
 */
var indexes = F2(function(sub, str)
{
	var subLen = sub.length;

	if (subLen < 1)
	{
		return _List_Nil;
	}

	var i = 0;
	var is = [];

	while ((i = str.indexOf(sub, i)) > -1)
	{
		is.push(i);
		i = i + subLen;
	}

	return _List_fromArray(is);
});


/**
 * Convert a number to its string representation.
 * @canopy-type number -> String
 * @name fromNumber
 * @param {number} number - Numeric value
 * @returns {string} String representation
 */
function fromNumber(number)
{
	return number + '';
}


/**
 * Try to parse a string as an integer.
 * @canopy-type String -> Maybe Int
 * @name toInt
 * @param {string} str - String to parse
 * @returns {Object} Just int or Nothing
 */
function toInt(str)
{
	var total = 0;
	var code0 = str.charCodeAt(0);
	var start = code0 == 0x2D /* - */ ? 1 : 0;

	for (var i = start; i < str.length; ++i)
	{
		var code = str.charCodeAt(i);
		if (code < 0x30 || 0x39 < code)
		{
			return _Maybe_Nothing;
		}
		total = 10 * total + (code - 0x30);
		if (!Number.isSafeInteger(total))
		{
			return _Maybe_Nothing;
		}
	}

	return i == start
		? _Maybe_Nothing
		: _Maybe_Just(code0 == 0x2D ? -total : total);
}


/**
 * Try to parse a string as a floating-point number.
 * @canopy-type String -> Maybe Float
 * @name toFloat
 * @param {string} s - String to parse
 * @returns {Object} Just float or Nothing
 */
function toFloat(s)
{
	if (s.length === 0 || !/^-?(\d+\.?\d*|\d*\.?\d+)([eE][+-]?\d+)?$/.test(s))
	{
		return _Maybe_Nothing;
	}
	var n = +s;
	return n === n ? _Maybe_Just(n) : _Maybe_Nothing;
}

/**
 * Convert a list of characters into a string.
 * @canopy-type List Char -> String
 * @name fromList
 * @param {Object} chars - Canopy List of characters
 * @returns {string} Concatenated string
 */
function fromList(chars)
{
	return _List_toArray(chars).join('');
}
