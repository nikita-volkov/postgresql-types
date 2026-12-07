# v0.2.0.0

## Breaking

- `PostgresqlTypes.Range` now represents the inclusivity of each bound of a range. PostgreSQL normalizes ranges of the discrete subtypes (`int4range`, `int8range`, `daterange`) to the `[lower,upper)` form, but stores ranges of the continuous subtypes (`numrange`, `tsrange`, `tstzrange`) with any combination of inclusive and exclusive bounds, e.g. `(1,2]` or `[1,1]`. The previous representation, which only modelled `[lower,upper)`, could not decode such values: the binary decoder rejected them and the textual one misread a range with an exclusive lower bound, e.g. `(1,2)`, as unbounded below.
- Replaced the `normalizeBounded` and `refineBounded` constructors of `PostgresqlTypes.Range` with `normalize` and `refine`, which take the inclusivity of each bound and require an `IsRangeElement` constraint. They canonicalize ranges of the discrete subtypes the same way PostgreSQL does and treat a lower bound greater than the upper one, or equal bounds that are not both inclusive, as an empty range.
- Changed the type of `fold` from `PostgresqlTypes.Range` to provide the inclusivity of each bound and to handle all the shapes of a range.
- The `Ord` instance of `PostgresqlTypes.Range` now orders ranges with the same lower bound by the inclusivity of that bound, following PostgreSQL.
- The `Arbitrary` instance of `PostgresqlTypes.Range` now requires an `IsRangeElement` constraint and generates ranges with all the combinations of bounds.

## Non-breaking

- `mergeIfOverlappingOrAdjacent` from `PostgresqlTypes.Range` is now correct for ranges with inclusive bounds: two ranges are adjacent when at least one of the touching bounds is inclusive.
- The `Arbitrary` instance of `PostgresqlTypes.Multirange` now generates normalized multiranges, i.e. ones with no overlapping or adjacent ranges in them, as the documentation promised.
- The textual codecs of `Date`, `Timestamp` and `Timestamptz` now encode and decode the `infinity` and `-infinity` values, which PostgreSQL renders as words.
- The textual decoder of `PostgresqlTypes.Range` now decodes the unbounded ends that PostgreSQL renders as `-infinity` and `infinity` for the date and time subtypes.
- Upgraded to `postgresql-types-algebra` v0.4.

# v0.1.7.0

## Non-breaking

- Added `Foldable` and `Traversable` instances for `PostgresqlTypes.Range` and `PostgresqlTypes.Multirange`.

# v0.1.6.0

## Non-breaking

- Added `refineFromLocalTime` to `PostgresqlTypes.Timestamp` and `refineFromUtcTime` to `PostgresqlTypes.Timestamptz`, mirroring the `refineFromX` pattern already present for `Text`, `Date`, `Time`, and `Numeric`. Each validates that the input is both within the representable range and round-trippable without loss of sub-microsecond precision, returning `Nothing` otherwise.

# v0.1.5.1

## Fixes

- Fixed `Geometry`'s `Arbitrary` instance nesting unscaled lists inside each other (e.g. `MultiPolygonShape`, `CurvePolygonShape`), which multiplied the QuickCheck size parameter against itself and made the PostGIS integration tests extremely slow.

# v0.1.5.0

## Non-breaking

- Upgraded to `postgresql-types-algebra` v0.2. `IsScalar` is renamed to `IsPrimitive` and no longer carries `binaryEncoder`/`binaryDecoder`; those move to the new `IsBinaryPrimitive` subclass. A type with no PostgreSQL binary wire format now simply lacks an `IsBinaryPrimitive` instance instead of the class being total. `PostgresqlTypes.Via.IsScalar` is renamed to `PostgresqlTypes.Via.IsPrimitive`, and `ViaIsScalar` to `ViaIsPrimitive`. All built-in types (including `Range`, `Multirange`, and `Varchar`) implement both classes, so this is transparent to callers who don't reference `IsScalar`/`ViaIsScalar` by name.

# v0.1.4.0

## Non-breaking

- Added `PostgresqlTypes.Geometry` module for the PostGIS extension type covering all 16 PostGIS/OGC geometry kinds: added `CircularString`, `Triangle`, `PolyhedralSurface`, `TIN`, `CompoundCurve`, `CurvePolygon`, `MultiCurve`, and `MultiSurface` support (#72, #73, #74, #75, #76, #77, #78)
  - Added `NurbsCurveShape` support for ISO/IEC 13249-3:2016 NURBS curves; untested against any real PostGIS server since none has shipped the format yet, and it may still change upstream (#79)
