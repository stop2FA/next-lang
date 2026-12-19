# T14. Parsing with a closed error type

`parse_age : string -> result int E` where the error type is an ordinary (nominal) variant type named E with exactly these constructors: `Empty`, `TooLong`, `NotANumber string` and `OutOfRange int`. Rules, applied in this order: the empty string → `Empty`; more than 3 characters → `TooLong`; any character that is not an ASCII digit → `NotANumber s` (s the whole input); a value above 150 → `OutOfRange n`; otherwise `Ok n`. Leading zeros are allowed. Callers must be able to match on every case.
