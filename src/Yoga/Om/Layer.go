package ffi

import "reflect"

var counter int

func NextId() int {
	counter++
	return counter
}

// TryGetScope finds the `scope` field of a context record. On Go a record is a struct with
// one exported field per label, so `scope` is the field `Scope`.
func TryGetScope(ctx any) *any {
	record := reflect.Indirect(reflect.ValueOf(ctx))
	if record.Kind() != reflect.Struct {
		return nil
	}
	field := record.FieldByName("Scope")
	if !field.IsValid() {
		return nil
	}
	scope := field.Interface()
	return &scope
}
