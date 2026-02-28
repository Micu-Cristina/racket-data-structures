# Project: Pairing Heaps + Movie Analytics in Racket

## Overview
This project is a single Racket module, `project.rkt`, that implements a complete mini-system built around pairing heaps. It starts by defining a robust pairing-heap library, then builds domain logic for movie data, selection, and streaming median calculations on top of those heap primitives.

The goal is twofold:
- Show a clean, reusable implementation of pairing heaps (with multiple merge strategies and comparators).
- Demonstrate how a single data structure can power real workflows: ranking movies, filtering by metadata, and computing running medians from streaming reviews.

Everything is written in a functional style. The file exports all defined values and functions using `(provide (all-defined-out))`, so the module can be imported and used as a library.

## What the Project Does
1. Defines the pairing heap data structure and core heap operations.
2. Introduces a `movie` structure and helper utilities for movie lists.
3. Builds ranking and selection operations based on heaps.
4. Processes streams of movie reviews to compute per-movie medians in real time.

The design intentionally layers higher-level logic (movies and ratings) on top of the pairing-heap foundation. This makes the file a small, cohesive example of data-structure reuse in functional programming.

## Data Representations
The code relies on a few consistent representations:

- Pairing heap:
  - Empty heap: `'()`
  - Non-empty heap: `(root child1 child2 ... childN)`
  - Each child is itself a pairing heap.
- Movie struct:
  - `(movie name rating genre duration others)`
  - `duration` is a list `(hours minutes)`
  - `others` is a list of symbols such as `'(seen classic)`
- Rating pair:
  - `(name . rating)` where name is a symbol and rating a number.
- Rating quad (used for medians):
  - `(name delta max-heap min-heap)`
  - `delta` is the size difference between heaps, used for balancing.

## Pairing Heap Core
These functions establish the data structure and its basic utilities.

### `empty-ph`
Purpose: define a canonical empty heap value.
Implementation details:
- The empty heap is represented as the empty list `'()`.
- This choice makes emptiness checks simple (`null?`).

### `value->ph value`
Purpose: build a heap containing exactly one element.
Implementation details:
- Wraps `value` in a one-element list.
- This becomes the root of a new heap with no children.

### `ph-empty? ph`
Purpose: check if a heap is empty.
Implementation details:
- Uses `null?` directly on the heap.
- Returns `#t` for empty and `#f` for non-empty.

### `ph-root ph`
Purpose: retrieve the root value of a heap.
Implementation details:
- If the heap is empty, returns `#f`.
- Otherwise returns `(car ph)` as the root.

### `ph-subtrees ph`
Purpose: retrieve the list of child heaps.
Implementation details:
- If the heap is empty, returns `#f`.
- Otherwise returns `(cdr ph)`, which is the list of children.

## Heap Merge Logic
These functions define how two heaps are combined. This is the heart of pairing heaps.

### `merge-heaps ph1 ph2`
Purpose: merge two max-heaps using root comparison.
Implementation details:
- Handles empty inputs first.
- Compares roots: the larger root becomes the new root.
- The losing heap is attached as the first child of the winner.
- In case of equal roots, `ph1` stays on top and `ph2` becomes a child.

### `merge-with comp`
Purpose: build a merge function from an arbitrary comparator.
Implementation details:
- Returns a closure that accepts two heaps.
- The closure follows the same pattern as `merge-heaps`:
  - Early exits on empty heaps.
  - Uses `comp` to decide which root wins.
  - Attaches the losing heap as the first child.
- If neither root is preferred (tie), `ph1` is kept on top.

### `merge-max`
Purpose: reuse the default max-heap merge.
Implementation details:
- Defined as a direct alias of `merge-heaps`.

### `merge-min`
Purpose: create a min-heap merge function.
Implementation details:
- Calls `merge-with` using `<` as the comparator.
- Produces a merge that keeps the smallest root on top.

### `merge-max-rating`
Purpose: merge heaps whose elements are `(name . rating)` pairs.
Implementation details:
- Uses `merge-with` and a comparator that compares `cdr` values.
- Ensures the highest rating stays at the root.

### `ph-insert merge-fn value ph`
Purpose: insert a single value into an existing heap.
Implementation details:
- Builds a singleton heap from `value` using `value->ph`.
- Merges the singleton into `ph` using `merge-fn`.
- This keeps insertion logic uniform across heap types.

### `list->ph merge-fn values`
Purpose: build a heap from a list of values.
Implementation details:
- Recursively inserts elements from right to left.
- The recursion ends at the empty list, yielding `empty-ph`.
- Right-to-left insertion preserves the natural list order in the heap construction.

## Two-Pass and Alternative Merges
These functions implement specialized heap-merge strategies.

### `two-pass-merge-left-right merge-fn phs`
Purpose: perform a two-pass merge (left to right).
Implementation details:
- First pass: merge adjacent heaps in pairs from the left.
- Second pass: chain-merge the resulting heaps left to right.
- Uses two local helpers:
  - `merge-pairs-left-right` builds the intermediate list.
  - `merge-chain-left-right` reduces that list into one heap.
- Returns `empty-ph` if no heaps are given.

### `ph-delete-root merge-fn ph`
Purpose: remove the root of a heap and reassemble the rest.
Implementation details:
- If the heap is empty, returns `#f`.
- Otherwise takes the list of subtrees and merges them using the two-pass method.
- This is the standard delete-root operation for pairing heaps.

### `two-pass-merge-right-left phs`
Purpose: two-pass merge starting from the right.
Implementation details:
- Builds merged pairs from the rightmost side using repeated `reverse`.
- Then merges the results right to left.
- Uses the max-heap merge directly (`merge-heaps`).
- Returns `empty-ph` on empty input.

### `tournament-merge phs`
Purpose: merge many heaps in a tournament style.
Implementation details:
- First step: merge adjacent pairs across the list.
- Recursively repeat on the new list until a single heap remains.
- Returns `empty-ph` if the input list is empty.

## Movie Data Model and Utilities
These functions introduce the domain logic for movies.

### `movie` struct
Purpose: store movie metadata in a typed structure.
Implementation details:
- Fields are `name`, `rating`, `genre`, `duration`, `others`.
- `#:transparent` makes values printable for debugging or tests.

### `list->movie lst`
Purpose: create a `movie` from a flat 5-element list.
Implementation details:
- Calls `make-movie` using `apply` to unpack the list.
- This supports easy conversion from raw input data.

### `mark-as-seen movie-item`
Purpose: mark one movie as watched.
Implementation details:
- Uses `struct-copy` to preserve immutability.
- Prepends the symbol `'seen` to the `others` list.

### `mark-as-seen-from-list movies seen-names`
Purpose: mark multiple movies as seen by name.
Implementation details:
- Maps over the `movies` list.
- For each movie, checks whether its name appears in `seen-names` using `filter`.
- If found, builds a new movie with `'seen` prepended.
- Otherwise returns the movie unchanged.

### `extract-seen movies`
Purpose: collect the names of all movies marked as seen.
Implementation details:
- Maps each movie to its name if `'seen` is present; otherwise maps to `#f`.
- Filters out `#f` values to leave only real names.
- The result is a list of seen movie names.

### `rating-stats movies`
Purpose: compute average ratings for seen and unseen movies.
Implementation details:
- Single pass with `foldl` builds two lists: seen ratings and unseen ratings.
- Uses `filter` to detect `'seen` in each movie's `others`.
- Computes averages with `apply +` and `length`.
- Returns a pair `(avg-seen . avg-unseen)`.
- Returns `0` for any missing group.

### `extract-name-rating movies`
Purpose: turn a movie list into name-rating pairs.
Implementation details:
- Maps each movie to `(cons name rating)`.
- This is the standard input format for rating heaps.

### `make-rating-ph movies`
Purpose: build a max-heap of `(name . rating)` pairs.
Implementation details:
- Inserts movies from right to left using `foldr`.
- Uses `merge-max-rating` so the highest rating is the root.
- Each movie is converted to a pair on insertion.

### `before? a b items`
Purpose: test ordering of two values within a list.
Implementation details:
- Returns `#t` if `a` equals `b`.
- Returns `#t` if `a` appears in the list and `b` does not.
- Returns `#f` if `b` appears and `a` does not, or if neither appears.
- If both appear, uses `index-of` to compare their positions.
- Uses `findf` to safely check for membership.

### `make-genre-ph movies genres`
Purpose: build a heap ordered by genre priority.
Implementation details:
- Defines a local `merge-by-genre` constructor (similar to `merge-with`).
- Comparator uses `before?` to decide which movie genre ranks earlier.
- Inserts movies from right to left with `foldr`.
- The heap root is always the highest-priority genre by `genres`.

## Heap-Based Selection
These functions use heaps to pick top items efficiently.

### `best-k comparator movies k`
Purpose: select the best `k` movies under a comparator.
Implementation details:
- Builds a heap with `merge-with comparator`.
- Uses a named `loop` to:
  - Stop when `k` is zero or heap is empty.
  - Accumulate roots in a list.
  - Delete the root after each extraction.
- Returns the selected movies in the original extraction order.

### `best-k-rating movies k`
Purpose: top-`k` movies by rating.
Implementation details:
- Calls `best-k` with a comparator that prefers higher ratings.
- The comparator compares `(movie-rating a)` and `(movie-rating b)`.

### `best-k-duration movies k`
Purpose: top-`k` shortest movies by runtime.
Implementation details:
- Comparator converts `(hours minutes)` to total minutes.
- Chooses the movie with a smaller total duration.
- Reuses `best-k` with this duration-based comparison.

### `update-pairs predicate pairs`
Purpose: update the first matching `(name . heap)` pair.
Implementation details:
- Uses a named `loop` with an accumulator to preserve order.
- For each pair:
  - If the predicate matches and the heap is not empty, it deletes that heap's root.
  - It then rebuilds the list by combining the updated pair with untouched elements.
- If no match is found, returns the original list unchanged.

### `best-k-ratings-overall pairs k`
Purpose: extract the top `k` ratings across multiple movie heaps.
Implementation details:
- Builds a heap of `(name . top-rating)` from each movie heap.
- Repeatedly:
  - Takes the best `(name . rating)` from the roots heap.
  - Finds the full heap for that movie.
  - Deletes its root to reveal the next rating.
  - Updates both the movie-heap list and the roots heap.
- Stops when `k` is reached or the roots heap becomes empty.
- Accumulates results as `(name . rating)` pairs.

## Streaming Medians
This section computes live medians from a review stream.

### `heap-size ph`
Purpose: count nodes in a heap.
Implementation details:
- Recursively sums 1 for the root plus the sizes of all subheaps.
- Returns 0 for the empty heap.

### `add-rating quad rating`
Purpose: insert a new rating into a per-movie median structure.
Implementation details:
- Deconstructs `quad` into name, delta, max-heap, min-heap.
- Chooses insertion heap:
  - If max-heap is empty or `rating <= root(max-heap)`, insert into max-heap.
  - Otherwise insert into min-heap.
- Recomputes heap sizes to get the raw delta.
- Rebalances if needed:
  - If max-heap exceeds min-heap by more than 1, move root to min-heap.
  - If min-heap is larger, move its root to max-heap.
- Returns a new quad with updated heaps and delta.

### `reviews->quads reviews`
Purpose: convert a stream of reviews into a stream of quad lists.
Implementation details:
- Uses `letrec` to define a recursive stream builder.
- For each incoming `(name . rating)`:
  - Searches for an existing quad for that name.
  - If found, updates it using `add-rating`.
  - If not found, creates a new quad with empty heaps and inserts the rating.
- Each step emits the updated list of quads via `stream-cons`.
- Produces a stream of successive states after each review.

### `quads->medians quads`
Purpose: compute medians from a stream of quad lists.
Implementation details:
- Uses `stream-map` to transform each quad list.
- For each quad:
  - Computes total count from both heaps.
  - If odd, median is `root(max-heap)`.
  - If even, median is the average of the two roots.
- Returns a stream of `(name . median)` lists.

## How to Check the Project
Run the checker from the project folder:

```
racket checker.rkt
```

The checker contains tests for every function in `project.rkt`.
