package ffi

// SQLParameter is a parameter as PureScript made it, for the database binding to send: a
// string, an int, a float64, a bool, a slice of those, a pointer for a Maybe, or a Foreign.
type SQLParameter = any

// SQLResult is a value a database binding read from a row.
type SQLResult = any

func UnsafeSQLParameter[A any](value A) any { return value }
