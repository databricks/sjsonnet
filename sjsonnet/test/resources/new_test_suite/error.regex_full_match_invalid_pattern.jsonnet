// A malformed pattern must still be rejected instead of closing the full-match wrapper.
std.native('regexFullMatch')('a)|(b', 'ax')
