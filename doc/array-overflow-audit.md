# Audit: integer overflow in Guile's array implementation

This document records an audit of the array code for integer overflow,
the problems it found, and the decisions taken to resolve them. It
describes work that is finished: the fixes are in the commits that
precede this file.

Scope: `libguile/arrays.[ch]`, `libguile/array-map.[ch]` and
`libguile/array-handle.[ch]`, together with the code closely coupled to
them: the uniform-vector element accessors, the copy of the
`make-typed-array` sizing loop in `deprecated.c`, the reader's `#NNN`
rank syntax, and the vector, bitvector and SRFI-4 element accessors.

Below, `MAX` is `SCM_ARRAY_INDEX_MAX`, the largest value of a signed
integer as wide as `size_t` (2⁶³ − 1 on 64-bit systems, 2³¹ − 1 on
32-bit ones) and `MIN` is `-MAX - 1`.

## 1. Summary

An array is described by its rank, a base position in its backing
store, and a lower bound, upper bound and increment for each dimension.
Before this work:

1. **Nothing checked that a descriptor was consistent with its backing
   store.** Every constructor computed extents, element counts and
   positions with plain `ssize_t`, `size_t`, `long` or `int` arithmetic
   that could wrap. Most of these were signed overflows, hence also
   undefined behaviour. Ordinary Scheme code could make an array that
   claimed more elements than its storage held.
2. **Some consumers trusted the descriptor and indexed raw memory**:
   `array-copy!`, the `scm_array_handle_*elements` functions, and any C
   extension using them. For those, a bad descriptor meant heap
   corruption. Three one-line Scheme expressions crashed Guile 3.0.9 on
   x86-64.
3. **There was no maximum rank.** On 32-bit systems the rank silently
   wrapped modulo 32768; on 64-bit systems it was limited only by
   memory.
4. **Indices, bounds, increments and positions were `ssize_t`**, which
   is only guaranteed to represent -1 and the non-negative values, while
   all of these are routinely below -1.

The resolution was to define one invariant for descriptors (§3), to
enforce it wherever a descriptor is made, and to use `int64_t` for
these quantities on every platform (§4). Code that walks a
valid descriptor then needs no checks of its own, because every
position it can compute lies inside the backing store.

## 2. Issues found

Findings marked **(reproduced)** were observed with Guile 3.0.9 on
x86-64. The others were found by reading the code; the 32-bit behaviour
was derived from the arithmetic, not run.

### A. Rank

**A1. The rank wrapped at 2¹⁵ on 32-bit systems.** The rank is stored
from bit 17 of an array's first word, so with a 32-bit word a rank `r`
was stored as `r mod 32768`. `(list->array 40000 '())` made a rank-7232
array.

**A2. The rank was narrowed to `int` unchecked.** `scm_i_shap2ra` put
the `long` result of `scm_ilength` in an `int`, and the allocation size
`3 + 3·rank` was computed in 32 bits.

**A3. A huge rank cost memory before any validation (reproduced).**
`list->typed-array` with an integer shape consed that many times before
checking anything, and the reader turns `#NNN(...)` into that call, so
reading `#999999999()` from untrusted input exhausted memory.

*Resolution:* the rank is limited to `SCM_ARRAY_RANK_MAX` (§4), checked
in `scm_i_make_array`, in `scm_i_shap2ra` before narrowing, and in
`list->typed-array` before consing, which also covers the reader.

**A4. `transpose-array` accepts a dimension index equal to the rank.**
The later check that every index appears rejects it, so this is
harmless. It was left as it is.

### B. Extents and element counts

**B1. The element count of `make-typed-array` wrapped (reproduced;
heap corruption).** The count was an unchecked product of extents, and
the same loop was copied in `deprecated.c`. Extents whose product is a
small number modulo 2⁶⁴ gave a short backing vector under a huge shape:

```scheme
;; 16777232 × 1099510579201 = 2^64 + 16
(define dst (make-array 'x 16777232 1099510579201))
(vector-length (shared-array-root dst))   ; => 16
(array-copy! (make-array 'y 1 4096) dst)  ; wrote past the vector
```

On 32-bit systems `(make-array 'x 65537 65536)` was enough.

*Resolution:* the row-major increments and the count are computed in
one helper, `scm_i_array_set_row_major_incs`, with checked
multiplication; `deprecated.c` uses it too.

**B2. The validity checks on a single dimension overflowed themselves
(reproduced).** `scm_i_shap2ra` tested `ubnd - lbnd < -1`, and
`make-typed-array` tested `lbnd <= ubnd + 1`. So
`(make-array 0 (list MIN MAX))` was accepted, with an empty backing
vector, while the valid one-element `(make-array 0 (list MAX MAX))` was
rejected.

**B3. Derived extents overflowed in accessors (reproduced).**
`array-dimensions` reported `(-9223372036854775808)` for a shared array
with bounds `(0 MAX)`.

*Resolution of B2 and B3:* bounds are restricted to
`[-MAX, MAX - 1]` and the extent is computed with an overflow check
(§4). With those bounds, `ubnd + 1` and `-lbnd` cannot overflow.

**B4. Broadcast dimensions made the element count unbounded
(reproduced).** `make-shared-array` may produce an increment of 0, for
example with `(lambda (i j) '(0))`. Such a dimension addresses one
element however long it is, so its extent was not limited by the
backing store, and every product of extents could wrap. A
(2⁶² + 1) × 4 broadcast of one element had 2⁶⁴ + 4 elements;
`array-for-each` called its procedure 4 times and `array-contents`
returned a 4-element array. This was memory-safe, since every element
is the same slot, but wrong.

*Resolution:* the element count is limited (§4) and
`make-shared-array` enforces the limit. `array-contents` also uses
checked multiplication, because an empty array may still have a product
of inner extents above the limit. The unrolling in `scm_ramapc`
multiplies an increment by the extent of its own dimension, which (I5)
keeps representable.

### C. Positions

**C1. The range check of `make-shared-array` wrapped (reproduced; heap
corruption).** The mapping is sampled at two indices along each axis to
find the increment, and the check that the new array stays inside the
old one then accumulated `(ubnd - lbnd) * inc`, unchecked and in
`long`. When the sum wrapped back into range, the check passed:

```scheme
(define a (make-shared-array (make-vector 10)
                             (lambda (i) (list (if (= i MIN) 0 1)))
                             (list MIN MAX)))       ; accepted
(array-copy! (make-vector 4096 'x) a)               ; wrote past the vector
```

*Resolution:* `scm_i_array_descriptor_valid_p` checks a descriptor
against the invariant of §3 with overflow-checked arithmetic and
returns the least and greatest positions it addresses.
`make-shared-array` uses it on the old array, to find the range the new
one must stay within, and on the new array.

**C2. The base arithmetic of `transpose-array` overflowed
(reproduced).** When merging dimensions into a diagonal, the base was
shifted by a product of a difference of lower bounds and an increment,
and the increments were summed, both unchecked. The diagonal of a 2×2
array with bounds `((MAX-2 MAX-1) (MIN MIN+1))` had offset
18446744073709551613.

*Resolution:* `transpose-array` validates its argument, shifts the base
only while the diagonal is non-empty (the shift then moves to an
existing element, so it is bounded), adds increments with an overflow
check, and gives an empty diagonal `ubnd = lbnd - 1`. It also
validates its result, since a diagonal's increment is a sum of
increments and need not satisfy (I5) just because the argument does.

**C3. Position computations trusted the descriptor.**
`scm_array_handle_pos` and its variants, `array_from_pos` and `cindk`
compute sums of `(i - lbnd) * inc`. These are correct exactly when the
invariant holds, and were left unchanged.

**C4. `scm_array_handle_ref` and `scm_array_handle_set` checked only
one side.** They checked that a negative position did not go below the
start of the backing store, using `-p`, which overflows for the most
negative position. Positions past the end were left to the store's own
accessors, and the typed bytevector accessors multiply the position by
the element size unchecked: reading an `f64vector` handle at position
2⁶¹ + 1 returned element 1. The complex accessors called `abort`.

*Resolution:* both functions check that the base plus the position
neither wraps nor reaches the length of the backing store, in unsigned
arithmetic. The handle already recorded that length, so its layout did
not change.

### D. Loop counters and narrow types

**D1. Inclusive loops up to `ubnd` overflowed when `ubnd` was `MAX`
(reproduced).** The printer and `array-index-map!` raised
`out-of-range` on a valid one-element array with bounds `(MAX MAX)`.
*Resolution:* the bounds restriction of B2 makes `ubnd + 1`
representable.

**D2. The printer carried the element position in an `int`
(reproduced).** Printing a valid array with a position of 2³¹ or more
raised `out-of-range`. *Resolution:* the position is an `int64_t`.

**D3. `long` was used for positions and indices.** `array->list`,
`array-equal?`, `make-shared-array` and `array-in-bounds?` used `long`,
which is 32 bits on 64-bit Windows. *Resolution:* `long` was removed
from the array code in favour of `int64_t`.

### E. Allocation sizing

**E1. `array-slice-for-each` sized its scratch pool from an unchecked
frame rank (reproduced; heap corruption).** The frame rank was
converted with `scm_to_int` and used to size the pool before it was
checked. A negative rank made the size terms wrap and shrink the pool
below what the array handles written into it needed:

```scheme
(array-slice-for-each -50 (lambda x x) v v v v v v v v v v)
```

*Resolution:* the frame rank is checked against
`[0, SCM_ARRAY_RANK_MAX]` when it is converted.

**E2. `array-slice-for-each` overflowed when unrolling a large frame.**
This was found while fixing the above. The product of the frame's
extents can exceed `MAX` when the cells are empty; with a frame of
2³² × 2³² empty cells the unrolled step wrapped to 0 and the procedure
was never called. *Resolution:* the products are checked, and
dimensions whose product would overflow are left to the outer loop.

### F. Raw-pointer consumers

The fast path of `array-copy!`, `scm_array_handle_elements`,
`scm_array_handle_uniform_elements` and every C extension that walks a
handle's dimensions over those pointers are where a bad descriptor
became memory corruption. They are correct when the invariant holds,
so the constructors were fixed and these were left alone.

## 3. The invariant

For a descriptor of rank `r` over a backing store of length `L`, with
extents `n_k = ubnd_k − lbnd_k + 1`:

> **(I1)** `0 ≤ r ≤ SCM_ARRAY_RANK_MAX`.
>
> **(I2)** Every bound lies in `[-MAX, MAX − 1]`, and `0 ≤ n_k ≤ MAX`.
>
> **(I3)** The element count `Π n_k` is at most `MAX`.
>
> **(I4)** The span `Σ |(n_k − 1)·inc_k|`, taken over the dimensions
> with `n_k ≥ 2`, is representable. If the array is not empty, then
> with `lo = base + Σ min(0, (n_k − 1)·inc_k)` and
> `hi = base + Σ max(0, (n_k − 1)·inc_k)`, both computed exactly,
> `0 ≤ lo` and `hi < L`.
>
> **(I5)** For every dimension with `n_k ≥ 2`, `|n_k·inc_k| ≤ MAX`.

Given (I4), take any subset of the dimensions and any in-bounds
indices. The partial sum `Σ (i_k − lbnd_k)·inc_k` lies between
`lo − base` and `hi − base`, so its magnitude is less than `L`. Every
intermediate value in the position functions, the mapping loops, the
printer and `array->list` is therefore representable, and those paths
need no checks.

(I3) is needed separately because products of extents are not bounded
by (I4): a broadcast dimension has any extent over a single element.
(I2) makes `ubnd + 1`, `-lbnd` and inclusive loops safe.

(I5) is needed because code that merges contiguous dimensions tests
whether the increment of one dimension equals the increment of the next
inner one times its extent. (I4) bounds `(n_k − 1)·inc_k`, the distance
between the first and last element, but the test computes
`n_k·inc_k`, which is larger by one increment and so can be almost
twice the length of the backing store. With (I5) that product is
representable, and `scm_ramapc` computes it unchecked: each product it
forms is an increment times the extent of the same dimension, or less.

## 4. Decisions

### Maximum rank: 16383

`SCM_ARRAY_RANK_MAX` is 16383 on every platform. The rank is stored
from bit 17, and this is the largest value that keeps bit 31 of a
32-bit word clear, so the sign bit of the first word never has to be
considered. With this limit `3 + 3·rank` words cannot overflow, and a
rank fits in an `int` on any C implementation. A limit that is the same
everywhere also keeps array literals portable between targets.

### Bounds and sizes

Bounds lie in `[-MAX, MAX − 1]`. This excludes `MIN` as a lower bound
and `MAX` as an upper bound, which costs nothing in practice. A
dimension, and an array as a whole, has at most `MAX` elements. Making
an array outside these limits is an error from the procedure that makes
it; new errors at these entry points are intended.

### Broadcast arrays stay allowed

A zero increment on a dimension of extent 2 or more makes every index
along it address the same element. Banning this was considered and
rejected: it would add no safety beyond (I3); it would not remove
aliasing, since non-zero increments can alias too (for instance a
mapping of `(i j)` to `i + j`); and it would break documented
behaviour, because `make-shared-array` requires only a linear mapping
and a constant mapping is linear. (I3) is what makes such arrays safe.

### The increment of a dimension of extent 0 or 1 is unspecified

Such a dimension never steps, so nothing is addressed through its
increment. With a single index there is also nothing to alias, so
"broadcast" and "not broadcast" cannot be told apart, and
`make-shared-array` cannot recover the distinction: it finds an
increment by sampling the mapping at two indices, and the second may
lie outside the old array.

Two canonical values were considered and rejected:

- **Zero.** It would change what `shared-array-increments` reports for
  ordinary arrays, and break C code that passes an increment on as a
  stride or leading dimension, or that assumes a contiguous array has a
  positive increment. It would buy no safety, as the terms
  `(n − 1)·inc` bounded by the invariant are 0 whatever the increment.
- **The row-major stride.** It depends on the dimensions inside it, so
  it does not survive `transpose-array`, and it is only a convention
  when those dimensions are not contiguous.

So constructors give these dimensions what they always have: the
row-major stride in `make-typed-array`, a "contiguous by default" value
in `make-shared-array`, and the argument's increments in
`transpose-array`. Nothing may rely on those values. Three consequences
follow:

1. Code that compares increments to decide whether dimensions can be
   merged gets the right answer whatever these increments are, but it
   merges fewer dimensions than it could when it takes one of them at
   face value. `scm_ramapc` was changed to skip dimensions of extent at
   most 1 and to take the step from the innermost dimension that does
   step; before, filling the transpose of a 1×1000 array took 1000
   runs of length 1. `array-slice-for-each` was left as it is: it calls
   a procedure for every cell, so there is little to gain.
2. Arithmetic on such an increment must be checked, since the invariant
   does not bound it. The only such computation is the sum of
   increments when `transpose-array` merges dimensions.
3. Array literals in files compiled by earlier versions remain valid,
   since no particular value is required.

### `int64_t` for indices, with a limit

POSIX guarantees only that `ssize_t` can represent -1 and the values up
to `SSIZE_MAX`, and the intent in Guile is to use it only for that.
Array code needs general signed values: lower and upper bounds such as
`(-5 -3)`, the negative increments of reversed and transposed views,
and positions relative to a base, which are negative whenever an
increment is.

These values are `int64_t` on every platform, so that no new type is
needed and array code reads the same everywhere. Their magnitude is
limited to `SCM_ARRAY_INDEX_MAX`, which is `INT64_MAX` or `INT32_MAX`,
whichever belongs to the signed type as wide as `size_t`. It is
selected by the width of `size_t` rather than of pointers, because
positions index objects whose lengths are `size_t`. The type does not
by itself prevent anything: overflow of it is still undefined, and the
checks of §2 are what matter.

On 32-bit systems the type is wider than the limit and than `size_t`,
which has four consequences:

1. *Storage.* An array object keeps three words per dimension, which is
   also the layout the compiler emits for array literals. With 32-bit
   words these are three `int32_t`, described by the internal
   `scm_t_internal_array_dim_32`; `scm_t_internal_array_dim` names that
   struct there and `scm_t_array_dim` elsewhere, and is what
   `SCM_I_ARRAY_DIMS` returns. Storing an `int64_t` in such a field
   discards its upper bits, so a value is compared with the limit
   before it is stored, never afterwards.
2. *Checks.* An overflow check on `int64_t` arithmetic does not notice
   a result beyond the limit. Each checked operation whose result is
   bounded by the invariant is therefore also compared with
   `SCM_ARRAY_INDEX_MAX`; on 64-bit systems the comparison is always
   false and compiles to nothing.
3. *Handles.* `scm_array_handle_dims` returns `scm_t_array_dim`, which
   an array handle can no longer point to inside the array object.
   `scm_array_get_handle` gives the handle a copy of the dimensions
   with 64-bit fields, at the cost of an allocation for each handle of
   an array that is not a plain vector.
4. *Mixing with `size_t`.* Converting a 32-bit unsigned value to
   `int64_t` does not turn a wrapped difference back into a negative
   number: for an empty vector, `(int64_t) (len - 1)` is 2³² − 1, not
   -1. A length or extent is therefore converted first and subtracted
   from afterwards, as in `(int64_t) len - 1`. In the other direction,
   a position that is converted to `size_t` is known to be in range, or
   is used modulo 2³² in the same way as before; the public
   `scm_array_handle_ref` and `scm_array_handle_set` reject positions
   beyond the limit before converting them. Compilers do not warn about
   either conversion by default, so these places were found by review
   and by running the tests on a 32-bit build.

The alternative was a type as wide as `size_t` under a new name. It
needs none of the four, but adds a type to the API whose only purpose
is to differ on platforms that are becoming rare.

Every `ssize_t` in the array-related public headers was reviewed, and
all of them carried general signed values or accompanied ones that
did. They became `int64_t`:

| API | Value |
|---|---|
| `scm_t_array_dim` | the `lbnd`, `ubnd` and `inc` fields |
| `scm_array_handle_pos`, `_pos_1`, `_pos_2` | index arguments and the returned position |
| `scm_array_handle_ref`, `scm_array_handle_set` | the position argument |
| `scm_c_array_ref_1`, `_ref_2`, `scm_c_array_set_1_x`, `_set_2_x` | index arguments |
| `scm_vector_elements`, `scm_vector_writable_elements` | the increment out-parameter |
| `scm_bitvector_elements`, `scm_bitvector_writable_elements` | the increment out-parameter |
| SRFI-4 `scm_*vector_elements`, `scm_*vector_writable_elements` | the increment out-parameter |

The SRFI-4 accessors only ever store 1, but they were changed as well
so that one increment variable type serves every element accessor.

On 64-bit systems the change is binary compatible, the widths being
equal. On 32-bit systems it is not: `scm_t_array_dim` and
`scm_t_array_handle` grow, and the functions above pass 64-bit values,
so code using them must be recompiled. At source level, values passed
or returned by value convert silently. Where `ssize_t` and `int64_t`
are distinct types (on 32-bit systems, and on macOS, where they are
`long` and `long long`), code that passes a `ssize_t *` as an increment
out-parameter, or takes the address of a `scm_t_array_dim` field as
one, gets a diagnostic and must change the variable's type. All were
switched in one release, with a NEWS entry, rather than keeping
deprecated `ssize_t` wrappers.

### Other integer types

`int` remains acceptable for a rank or a dimension number, which is at
most 16383, provided a value from a `long` or `size_t` source is
checked against `SCM_ARRAY_RANK_MAX` before it is narrowed. It is not
acceptable for a position.

### Where validation happens

Constructors establish the invariant and everything else relies on it:

- `make-typed-array`, and through it `make-array`, array literals and
  `list->typed-array`, check the rank, the bounds and the element
  count.
- `make-shared-array` validates the old and the new descriptor with
  `scm_i_array_descriptor_valid_p`.
- `transpose-array` validates its argument, which bounds its own
  arithmetic, and its result.
- Slices copy part of a valid descriptor and start at a valid position,
  so they need no check. The same holds for the cells that
  `array-slice-for-each` rebases.
- `scm_array_handle_ref` and `scm_array_handle_set` check positions
  against the backing store, as these come from C callers rather than
  from a descriptor.

## 5. Unrelated bugs found

The audit also found bugs in the array code that have nothing to do
with integer overflow, the index type or the limits. They were fixed in
a separate series and are deliberately not addressed by this work,
which neither includes nor depends on those fixes.

- `array-slice`, `array-cell-ref` and `array-cell-set!` accepted
  out-of-range indices.
- `scm_bitvector_elements` and `scm_vector_elements` left outputs
  unset, or dereferenced a null pointer, when some out-parameters were
  `NULL`.
- `transpose-array` returned an out-of-bounds array for an empty
  diagonal of three or more dimensions: an empty result dimension was
  taken for an unset one and overwritten, keeping a base already
  shifted for the empty one. In released versions this let Scheme code
  make an array that addresses memory outside its storage. With this
  work the base is no longer shifted for an empty diagonal and the
  result is validated, so the array returned is within its storage,
  though still not the empty one it should be.
- `transpose-array` returned the wrong elements for a diagonal of
  dimensions with different lower bounds.
- `array-contents` returned the whole root vector for a broadcast array
  that covers it, and reported some contiguous arrays as not contiguous
  because it compared the increments of dimensions of extent 1.
- `uniform-array->bytevector` aborted on contents that start at an
  offset into their root.

## 6. Known limitations

- Descriptors loaded from compiled array literals are not validated.
  They are valid when produced by Guile's own compiler.
- An array cannot address positions above `MAX` in its backing store.
  This matters only for a bitvector of more than 2³¹ bits on a 32-bit
  system; arrays over the part beyond that are rejected.
- (I5) rejects a few arrays that address only existing elements: those
  where a dimension's extent times its increment exceeds `MAX` although
  its last element is in range. This needs a backing store of more than
  `MAX / 2` elements, so in practice a bitvector of more than 2³⁰ bits
  on a 32-bit system. `make-shared-array` reports "mapping out of
  range" for them.
- `transpose-array` accepts a dimension index equal to the rank (A4),
  which is rejected later with a less precise error.
