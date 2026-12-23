(module
  (type $ii (func (param i32) (result i32)))
  (table 4 funcref)
  (elem (i32.const 0) $double $square $neg)
  (memory 1 4)
  (data (i32.const 16) "hello, grassroots")
  (global $counter (mut i32) (i32.const 0))
  (global $seed i64 (i64.const 42))

  (func $double (type $ii) (i32.mul (local.get 0) (i32.const 2)))
  (func $square (type $ii) (i32.mul (local.get 0) (local.get 0)))
  (func $neg (type $ii) (i32.sub (i32.const 0) (local.get 0)))

  (func $fib (export "fib") (param i64) (result i64)
    (if (result i64) (i64.lt_u (local.get 0) (i64.const 2))
      (then (local.get 0))
      (else (i64.add (call $fib (i64.sub (local.get 0) (i64.const 1)))
                     (call $fib (i64.sub (local.get 0) (i64.const 2)))))))

  (func (export "sum_to") (param i32) (result i32) (local i32)
    (block $done
      (loop $next
        (br_if $done (i32.eqz (local.get 0)))
        (local.set 1 (i32.add (local.get 1) (local.get 0)))
        (local.set 0 (i32.sub (local.get 0) (i32.const 1)))
        (br $next)))
    (local.get 1))

  (func (export "classify") (param i32) (result i32)
    (block $c (block $b (block $a (block $default
      (br_table $a $b $c $default (local.get 0)))
      (return (i32.const 99)))
      (return (i32.const 10)))
      (return (i32.const 20)))
    (i32.const 30))

  (func (export "block_value") (param i32) (result i32)
    (i32.add (i32.const 1000)
      (block (result i32)
        (drop (br_if 0 (i32.const 7) (local.get 0)))
        (i32.const 8))))

  (func (export "apply") (param i32 i32) (result i32)
    (call_indirect (type $ii) (local.get 1) (local.get 0)))

  (func (export "byte_at") (param i32) (result i32) (i32.load8_u (local.get 0)))
  (func (export "store_load") (param i32 i64) (result i64)
    (i64.store offset=3 (local.get 0) (local.get 1))
    (i64.load offset=3 (local.get 0)))
  (func (export "load16s") (param i32) (result i32)
    (i32.store (i32.const 100) (local.get 0))
    (i32.load16_s (i32.const 100)))

  (func (export "tick") (result i32)
    (global.set $counter (i32.add (global.get $counter) (i32.const 1)))
    (global.get $counter))
  (func (export "seed") (result i64) (global.get $seed))

  (func (export "grow") (param i32) (result i32) (memory.grow (local.get 0)))
  (func (export "size") (result i32) (memory.size))

  (func (export "sel") (param i32 i32 i32) (result i32)
    (select (local.get 0) (local.get 1) (local.get 2)))

  (func (export "swap") (param i32 i32) (result i32 i32) (local.get 1) (local.get 0))

  (func (export "multi_block") (param i32) (result i32)
    (local.get 0)
    (block (param i32) (result i32 i32)
      (i32.const 5))
    (i32.mul))

  (func (export "loop_param") (param i32) (result i32)
    (i32.const 0)
    (loop (param i32) (result i32)
      (i32.add (i32.const 3))
      (local.set 0 (i32.sub (local.get 0) (i32.const 1)))
      (br_if 0 (local.get 0))))

  (func (export "nested_if") (param i32) (result i32)
    (if (result i32) (i32.gt_s (local.get 0) (i32.const 0))
      (then (if (result i32) (i32.gt_s (local.get 0) (i32.const 10))
              (then (i32.const 2)) (else (i32.const 1))))
      (else (if (i32.eqz (local.get 0)) (then (return (i32.const 0)))) (i32.const -1))))

  (func (export "fill_copy") (param i32) (result i32)
    (memory.fill (i32.const 200) (local.get 0) (i32.const 10))
    (memory.copy (i32.const 205) (i32.const 16) (i32.const 5))
    (i32.add (i32.load8_u (i32.const 204)) (i32.load8_u (i32.const 206))))

  (func (export "oob") (param i32) (result i32) (i32.load (local.get 0)))
  (func (export "unreach") (result i32) unreachable)
  (func $rec (param i32) (result i32) (call $rec (local.get 0)))
  (func (export "deep") (param i32) (result i32) (call $rec (local.get 0)))
  (func (export "spin") (loop $l (br $l)))
)
