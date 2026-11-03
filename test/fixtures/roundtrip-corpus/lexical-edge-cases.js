// Lexical edge cases for the comment / whitespace scanner. Every construct
// below is followed by comments and irregular spacing that must survive a
// detached re-render (see CorpusRoundTrip.hs).

/* quotes inside regex literals */
var  fontFamily = s.trim().replace(/^["']|["']$/g, '');   // strip quotes
var  quoted  = /"[^"]*"|'[^']*'/g;  /* both kinds */
var  cls = /[\]/'"]+/;     // escaped ']' inside a class
var  slashes = /a\/\/b|[/*]|\/*/g;   /* comment openers inside a regex */

// regex vs division
if (ok) /'/.test(s) ? yes() : no();   // regex after if (...)
while (i--) /"/g.exec(s);    /* regex after while (...) */
{ }
/'/.test(s);   // regex after a block
var  half = f(a) / 2 / g(b);   // division after a call
var  obj = { valueOf: function () { return 4; } } / 2;   /* object literal divides */
var  chain = a
  / b
  / c;   // no ASI before '/'
var  kw = o.return / 2 / o.typeof + o.in / 1;   // keywords as property names
var  divComment = a / /* why */ b;
var  assign = 1;   assign /= /* again */ 2;
var  ws = / /*2;   /* a regex of one space, times two */

function* gen() {
  yield /'/g;    // regex after yield
  yield  a / b;  /* division */
}

async function run() {
  await /"/.test(s);   // regex after await
  return /'/;
}

var  arrow = (x) => /'/.test(x);    // arrow body regex
var  arrow2 = x => x / 2 / 1;   /* arrow body division */

// unary runs and HTML-like openers
var  plus = a+ +b - -c + ++d - --e;
var  lt = a </'/.source.length;    // '<' then a regex
var  arrowOp = a-->b;  // (a--) > b

// templates
var  t1 = `it's "quoted" ${ s.replace(/'/g, '') /* inline */ } and ${ `nested ${ /}/.source } '` }`;
var  t2 = `${ { a: 1 }.a } ${ '{' } ${ "}" }`;   // braces inside strings in ${}

// strings
var  esc = 'it\'s' + "say \"hi\"" + '\\' + 'line\
continued';   // escapes and a line continuation

// unicode
var  café = /\u{1F600}["']/u;   // u flag
var  set = /[\p{L}--["']]/v;    /* v flag with set subtraction */
var  ü = café / 2;
