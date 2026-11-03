// Canopy Regex FFI — Regular expression primitives
//
// Imported in Regex.can via:
//   foreign import javascript "external/regex.js" as RegexFFI


// CREATE

/**
 * A regular expression that never matches any string.
 * Uses the impossible pattern /.^/ which cannot match anything.
 * @canopy-type Regex
 * @name never
 * @returns {RegExp} A regex that never matches
 */
var never = /.^/;

/**
 * Create a Regex from a string pattern and options.
 * Returns Nothing if the pattern string is not a valid regular expression.
 * The 'g' (global) flag is always set. The 'm' (multiline) and 'i'
 * (case-insensitive) flags are set based on the provided options record.
 * @canopy-type Options -> String -> Maybe Regex
 * @name fromStringWith
 * @param {Object} options - Record with caseInsensitive and multiline booleans
 * @param {string} string - The regex pattern string
 * @returns {Object} Just Regex on success, Nothing on invalid pattern
 */
var fromStringWith = F2(function(options, string)
{
	var flags = 'g';
	if (options.multiline) { flags += 'm'; }
	if (options.caseInsensitive) { flags += 'i'; }

	try
	{
		return _Maybe_Just(new RegExp(string, flags));
	}
	catch(error)
	{
		return _Maybe_Nothing;
	}
});


/**
 * Create a Regex from a string pattern and advanced options.
 * Returns Nothing if the pattern string is not a valid regular expression.
 * The 'g' (global) flag is always set. Additional flags are set based on the
 * provided options record: 'm' (multiline), 'i' (case-insensitive),
 * 'u' (unicode), 's' (dotAll).
 * @canopy-type AdvancedOptions -> String -> Maybe Regex
 * @name fromStringAdvanced
 * @param {Object} options - Record with caseInsensitive, multiline, unicode, and dotAll booleans
 * @param {string} string - The regex pattern string
 * @returns {Object} Just Regex on success, Nothing on invalid pattern
 */
var fromStringAdvanced = F2(function(options, string)
{
	var flags = 'g';
	if (options.multiline) { flags += 'm'; }
	if (options.caseInsensitive) { flags += 'i'; }
	if (options.unicode) { flags += 'u'; }
	if (options.dotAll) { flags += 's'; }

	try
	{
		return _Maybe_Just(new RegExp(string, flags));
	}
	catch(error)
	{
		return _Maybe_Nothing;
	}
});

/**
 * Escape special regex characters in a string so it can be used as a
 * literal pattern inside a regular expression.
 * Characters escaped: \ ^ $ . * + ? ( ) [ ] { } |
 * @canopy-type String -> String
 * @name escape
 * @param {string} string - The string to escape
 * @returns {string} The escaped string safe for use in a regex pattern
 */
var escape = function(string)
{
	return string.replace(/[\\^$.*+?()[\]{}|]/g, '\\$&');
};


// USE

/**
 * Check whether a regex matches anywhere in a string.
 * @canopy-type Regex -> String -> Bool
 * @name contains
 * @param {RegExp} re - The compiled regular expression
 * @param {string} string - The string to test against
 * @returns {boolean} True if the regex matches somewhere in the string
 */
var contains = F2(function(re, string)
{
	return string.match(re) !== null;
});

/**
 * Find up to n matches of a regex in a string.
 * Each match includes the full matched text, the index where it was found,
 * a 1-based match number, and a list of submatches (capturing groups).
 * Submatches are Maybe values — Just for matched groups, Nothing for
 * unmatched optional groups.
 * @canopy-type Int -> Regex -> String -> List Match
 * @name findAtMost
 * @param {number} n - Maximum number of matches to find
 * @param {RegExp} re - The compiled regular expression
 * @param {string} str - The string to search
 * @returns {Object} Canopy List of Match records
 */
var findAtMost = F3(function(n, re, str)
{
	var out = [];
	var number = 0;
	var string = str;
	var lastIndex = re.lastIndex;
	var prevLastIndex = -1;
	var result;
	while (number++ < n && (result = re.exec(string)))
	{
		if (prevLastIndex == re.lastIndex) break;
		var i = result.length - 1;
		var subs = new Array(i);
		while (i > 0)
		{
			var submatch = result[i];
			subs[--i] = submatch
				? _Maybe_Just(submatch)
				: _Maybe_Nothing;
		}
		out.push({ match: result[0], index: result.index, number: number, submatches: _List_fromArray(subs) });
		prevLastIndex = re.lastIndex;
	}
	re.lastIndex = lastIndex;
	return _List_fromArray(out);
});

/**
 * Replace up to n matches of a regex in a string using a replacer function.
 * The replacer receives a Match record and returns a replacement string.
 * Submatches within each match are Maybe values — Just for matched groups,
 * Nothing for unmatched optional groups.
 * @canopy-type Int -> Regex -> (Match -> String) -> String -> String
 * @name replaceAtMost
 * @param {number} n - Maximum number of replacements
 * @param {RegExp} re - The compiled regular expression
 * @param {function} replacer - Function from Match to replacement string
 * @param {string} string - The input string
 * @returns {string} The string with matches replaced
 */
var replaceAtMost = F4(function(n, re, replacer, string)
{
	var count = 0;
	function jsReplacer(match)
	{
		if (count++ >= n)
		{
			return match;
		}
		// String.prototype.replace callbacks have the signature:
		//   (match, sub1, ..., subN, offset, originalString)
		// When the regex contains named capture groups (ES2018+), an extra
		// named-groups object is appended as the last argument:
		//   (match, sub1, ..., subN, offset, originalString, namedGroups)
		// Detect named groups by checking if the last argument is an object
		// (the original string is always a string, so a trailing object
		// unambiguously indicates named groups are present).
		var hasNamedGroups =
			arguments.length > 0 &&
			arguments[arguments.length - 1] !== null &&
			typeof arguments[arguments.length - 1] === 'object';
		// Index of the offset argument (after submatches, before string [,groups])
		var offsetIdx = arguments.length - (hasNamedGroups ? 3 : 2);
		// Capturing groups occupy indices 1..(offsetIdx-1)
		var numGroups = offsetIdx - 1;
		var submatches = new Array(numGroups);
		for (var i = 0; i < numGroups; i++)
		{
			var submatch = arguments[i + 1];
			submatches[i] = submatch
				? _Maybe_Just(submatch)
				: _Maybe_Nothing;
		}
		return replacer({ match: match, index: arguments[offsetIdx], number: count, submatches: _List_fromArray(submatches) });
	}
	return string.replace(re, jsReplacer);
});

/**
 * Split a string by a regex, returning up to n pieces.
 * The regex determines where splits occur. Saves and restores the regex's
 * lastIndex to avoid side effects from the global flag.
 * @canopy-type Int -> Regex -> String -> List String
 * @name splitAtMost
 * @param {number} n - Maximum number of splits
 * @param {RegExp} re - The compiled regular expression
 * @param {string} str - The string to split
 * @returns {Object} Canopy List of string segments
 */
var splitAtMost = F3(function(n, re, str)
{
	var string = str;
	var out = [];
	var start = re.lastIndex;
	var restoreLastIndex = re.lastIndex;
	while (n--)
	{
		var result = re.exec(string);
		if (!result) break;
		out.push(string.slice(start, result.index));
		start = re.lastIndex;
	}
	out.push(string.slice(start));
	re.lastIndex = restoreLastIndex;
	return _List_fromArray(out);
});

/**
 * JavaScript Infinity value, used internally as the maximum match count
 * when no limit is specified (for split, find, replace without AtMost).
 * @canopy-type Int
 * @name infinity
 * @returns {number} Infinity
 */
var infinity = Infinity;
