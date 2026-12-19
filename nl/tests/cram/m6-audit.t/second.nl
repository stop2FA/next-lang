(fn f ((r : (ref int))) : (ref int)
  (unsafe_sendable r "the caller owns r"))
