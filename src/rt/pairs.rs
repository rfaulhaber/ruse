//! Pair semantics: `CONS`/`CAR`/`CDR`/`SETCAR`/`SETCDR` and the list helpers.

use crate::gc::Heap;
use crate::rt::wrong_type;
use crate::value::Value;
use crate::value::object::Pair;
use crate::vm::error::{VmError, VmErrorKind};

/// `CAR`: the first component of a pair.
pub fn car(heap: &Heap, v: Value) -> Result<Value, VmError> {
    match heap.get::<Pair>(v).map(|p| p.car) {
        Some(car) => Ok(car),
        None => Err(wrong_type(heap, "car", "a pair", v)),
    }
}

/// `CDR`: the second component of a pair.
pub fn cdr(heap: &Heap, v: Value) -> Result<Value, VmError> {
    match heap.get::<Pair>(v).map(|p| p.cdr) {
        Some(cdr) => Ok(cdr),
        None => Err(wrong_type(heap, "cdr", "a pair", v)),
    }
}

/// `SETCAR`: `(set-car! pair v)`.
pub fn set_car(heap: &mut Heap, pair: Value, v: Value) -> Result<(), VmError> {
    match heap.get_mut::<Pair>(pair) {
        Some(p) => {
            p.car = v;
            heap.wb(pair, v);
            Ok(())
        }
        None => Err(wrong_type(heap, "set-car!", "a pair", pair)),
    }
}

/// `SETCDR`: `(set-cdr! pair v)`.
pub fn set_cdr(heap: &mut Heap, pair: Value, v: Value) -> Result<(), VmError> {
    match heap.get_mut::<Pair>(pair) {
        Some(p) => {
            p.cdr = v;
            heap.wb(pair, v);
            Ok(())
        }
        None => Err(wrong_type(heap, "set-cdr!", "a pair", pair)),
    }
}

/// `cadr`: the second element of a list of at least two.
pub fn cadr(heap: &Heap, v: Value) -> Result<Value, VmError> {
    second_pair(heap, "cadr", v).map(|(car, _)| car)
}

/// `cddr`: everything after the first two elements of a list of at least two.
pub fn cddr(heap: &Heap, v: Value) -> Result<Value, VmError> {
    second_pair(heap, "cddr", v).map(|(_, cdr)| cdr)
}

/// The components of the pair `v`'s cdr. A failure at either step names `op` and the
/// whole argument, not the `car`/`cdr` the composition is spelled with.
fn second_pair(heap: &Heap, op: &'static str, v: Value) -> Result<(Value, Value), VmError> {
    heap.get::<Pair>(v)
        .and_then(|first| heap.get::<Pair>(first.cdr))
        .map(|second| (second.car, second.cdr))
        .ok_or_else(|| wrong_type(heap, op, "a list of at least two elements", v))
}

/// `length`: the element count of a proper list.
pub fn length(heap: &Heap, v: Value) -> Result<usize, VmError> {
    list_elements(heap, "length", v).map(|elems| elems.len())
}

/// `reverse`: a fresh list holding the elements of a proper list back to front.
pub fn reverse(heap: &mut Heap, v: Value) -> Result<Value, VmError> {
    let elems = list_elements(heap, "reverse", v)?;
    let mut acc = Value::NIL;
    for e in elems {
        acc = heap.cons(e, acc);
    }
    Ok(acc)
}

/// `assq`: the first entry of the association list `alist` whose car is `eq?` to `key`,
/// or `#f`.
pub fn assq(heap: &Heap, key: Value, alist: Value) -> Result<Value, VmError> {
    for entry in list_elements(heap, "assq", alist)? {
        let Some(pair) = heap.get::<Pair>(entry) else {
            return Err(wrong_type(heap, "assq", "a pair", entry));
        };
        if pair.car == key {
            return Ok(entry);
        }
    }
    Ok(Value::FALSE)
}

/// A fresh proper list of `items`.
///
/// Consed back to front, so the intermediate list is complete at every step — no
/// half-built cell is ever exposed to a collection.
pub fn list(heap: &mut Heap, items: &[Value]) -> Value {
    let mut acc = Value::NIL;
    for &item in items.iter().rev() {
        acc = heap.cons(item, acc);
    }
    acc
}

/// The elements of the proper list `v`, in order. `op` names the caller in the
/// wrong-type refusal for an improper, cyclic or non-list.
pub fn list_elements(heap: &Heap, op: &'static str, v: Value) -> Result<Vec<Value>, VmError> {
    let mut elems = Vec::new();
    let mut cur = v;
    // Floyd's tortoise: it advances on every second step, so inside a cycle `cur` closes
    // on it and they meet, bounding the walk of a cyclic list by a small multiple of its
    // length rather than spinning (and growing `elems`) forever.
    let mut slow = v;
    while !cur.is_null() {
        let Some(p) = heap.get::<Pair>(cur) else {
            return Err(wrong_type(heap, op, "a proper list", v));
        };
        elems.push(p.car);
        cur = p.cdr;
        if elems.len() % 2 == 0 {
            // `slow` trails `cur` through pairs already walked, so it is always a pair.
            let Some(trailing) = heap.get::<Pair>(slow) else {
                return Err(VmError::new(VmErrorKind::Internal {
                    detail: "list walk's trailing pointer left the list".to_string(),
                }));
            };
            slow = trailing.cdr;
            if slow == cur {
                return Err(wrong_type(heap, op, "a proper list", v));
            }
        }
    }
    Ok(elems)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn car_and_cdr_read_a_pair_and_refuse_everything_else() {
        let mut heap = Heap::new();
        let p = heap.cons(Value::TRUE, Value::NIL);
        assert_eq!(car(&heap, p).unwrap(), Value::TRUE);
        assert_eq!(cdr(&heap, p).unwrap(), Value::NIL);

        let err = car(&heap, Value::NIL).unwrap_err();
        assert_eq!(
            err.kind,
            VmErrorKind::WrongType {
                op: "car",
                expected: "a pair",
                got: "empty list"
            }
        );
        assert!(cdr(&heap, Value::fixnum(1).unwrap()).is_err());
    }

    #[test]
    fn mutation_writes_through_with_the_barrier() {
        let mut heap = Heap::new();
        let p = heap.cons(Value::NIL, Value::NIL);
        set_car(&mut heap, p, Value::TRUE).unwrap();
        set_cdr(&mut heap, p, Value::FALSE).unwrap();
        assert_eq!(car(&heap, p).unwrap(), Value::TRUE);
        assert_eq!(cdr(&heap, p).unwrap(), Value::FALSE);
        assert!(set_car(&mut heap, Value::TRUE, Value::NIL).is_err());
    }

    #[test]
    fn list_builds_in_order() {
        let mut heap = Heap::new();
        let items = [
            Value::fixnum(1).unwrap(),
            Value::fixnum(2).unwrap(),
            Value::fixnum(3).unwrap(),
        ];
        let mut l = list(&mut heap, &items);
        for want in items {
            assert_eq!(car(&heap, l).unwrap(), want);
            l = cdr(&heap, l).unwrap();
        }
        assert!(l.is_null());
        assert_eq!(list(&mut heap, &[]), Value::NIL);
    }

    #[test]
    fn the_list_procedures_answer_over_proper_lists_and_name_themselves_in_refusals() {
        let mut heap = Heap::new();
        let items: Vec<Value> = (1..=3).filter_map(Value::fixnum).collect();
        let l = list(&mut heap, &items);
        assert_eq!(length(&heap, l).unwrap(), 3);
        assert_eq!(length(&heap, Value::NIL).unwrap(), 0);
        assert_eq!(cadr(&heap, l).unwrap(), items[1]);
        let tail = cddr(&heap, l).unwrap();
        assert_eq!(car(&heap, tail).unwrap(), items[2]);

        let reversed = reverse(&mut heap, l).unwrap();
        let back: Vec<Value> = list_elements(&heap, "test", reversed).unwrap();
        assert_eq!(back, [items[2], items[1], items[0]]);
        assert_eq!(reverse(&mut heap, Value::NIL).unwrap(), Value::NIL);

        let short = list(&mut heap, &items[..1]);
        for err in [
            cadr(&heap, short).unwrap_err(),
            cddr(&heap, Value::NIL).unwrap_err(),
        ] {
            assert!(matches!(
                err.kind,
                VmErrorKind::WrongType {
                    op: "cadr" | "cddr",
                    ..
                }
            ));
        }

        let entry = heap.cons(items[1], items[2]);
        let alist = list(&mut heap, &[entry]);
        assert_eq!(assq(&heap, items[1], alist).unwrap(), entry);
        assert_eq!(assq(&heap, items[0], alist).unwrap(), Value::FALSE);
        assert!(assq(&heap, items[0], short).is_err());
    }

    #[test]
    fn list_elements_walks_proper_lists_and_refuses_the_rest() {
        let mut heap = Heap::new();
        let items: Vec<Value> = (0..5).filter_map(Value::fixnum).collect();
        let proper = list(&mut heap, &items);
        assert_eq!(list_elements(&heap, "test", proper).unwrap(), items);
        assert!(list_elements(&heap, "test", Value::NIL).unwrap().is_empty());

        let wrong_type_of = |heap: &Heap, v| match list_elements(heap, "test", v) {
            Err(e) => e.kind,
            Ok(elems) => panic!("expected a refusal, walked {} elements", elems.len()),
        };
        let refused = |got| VmErrorKind::WrongType {
            op: "test",
            expected: "a proper list",
            got,
        };
        let dotted = heap.cons(Value::TRUE, Value::FALSE);
        assert_eq!(wrong_type_of(&heap, dotted), refused("pair"));
        assert_eq!(wrong_type_of(&heap, Value::TRUE), refused("boolean"));

        // A pair pointing at itself, and a list whose last pair points back at its
        // second: both must be refused, not walked forever.
        let selfish = heap.cons(Value::TRUE, Value::NIL);
        set_cdr(&mut heap, selfish, selfish).unwrap();
        assert_eq!(wrong_type_of(&heap, selfish), refused("pair"));

        let looped = list(&mut heap, &items);
        let second = cdr(&heap, looped).unwrap();
        let mut last = looped;
        for _ in 1..items.len() {
            last = cdr(&heap, last).unwrap();
        }
        set_cdr(&mut heap, last, second).unwrap();
        assert_eq!(wrong_type_of(&heap, looped), refused("pair"));
    }
}
