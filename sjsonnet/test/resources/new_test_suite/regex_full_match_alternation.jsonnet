// A top-level alternation in regexFullMatch must still be anchored as a whole.
std.assertEqual(std.native('regexFullMatch')(@'a|b', 'ax'), null) &&
std.assertEqual(std.native('regexFullMatch')(@'a|b', 'xb'), null) &&
std.assertEqual(
  std.native('regexFullMatch')(@'a|b', 'a'),
  {
    string: 'a',
    captures: [],
    namedCaptures: {},
  }
) &&
std.assertEqual(
  std.native('regexFullMatch')(@'a|b', 'b'),
  {
    string: 'b',
    captures: [],
    namedCaptures: {},
  }
) &&
std.assertEqual(std.regexFullMatch('a|b', 'ax'), null) &&
std.assertEqual(std.regexFullMatch('a|b', 'b').string, 'b') &&
std.assertEqual(
  std.native('regexFullMatch')(@'(?P<x>a)|b', 'a'),
  {
    string: 'a',
    captures: ['a'],
    namedCaptures: {
      x: 'a',
    },
  }
) &&
true
