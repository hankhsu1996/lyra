// What a covergroup counts and computes (LRM 19). A covergroup the source
// declares is a class the compiler writes from the declaration; what does not
// depend on the declaration -- distributing values into bins, matching a value
// or a sequence of values, the cross product, the arithmetic of LRM 19.11,
// naming bins, and keeping what an instance counted after the instance ends --
// is here. A compilation reads it where a design asks for coverage, by
// declaring a covergroup or calling a coverage function (LRM 19.3, 19.9), as
// a compilation-unit scope of its own. That scope is no design element, so it
// carries no time scale of its own (LRM 3.14.2.3).

// The `option` and `type_option` members of a covergroup, a coverpoint and a
// cross (LRM 19.10), in the order the standard declares their fields.
typedef struct {
  string name;
  int weight;
  int goal;
  string comment;
  int at_least;
  int auto_bin_max;
  int cross_num_print_missing;
  bit cross_retain_auto_bins;
  bit detect_overlap;
  bit per_instance;
  bit get_inst_coverage;
} covergroup_option;

typedef struct {
  int weight;
  int goal;
  string comment;
  int at_least;
  int auto_bin_max;
  bit detect_overlap;
} coverpoint_option;

typedef struct {
  int weight;
  int goal;
  string comment;
  int at_least;
  int cross_num_print_missing;
  bit cross_retain_auto_bins;
} cross_option;

typedef struct {
  int weight;
  int goal;
  string comment;
  bit strobe;
  bit merge_instances;
  bit distribute_first;
  real real_interval;
} covergroup_type_option;

typedef struct {
  int weight;
  int goal;
  string comment;
  real real_interval;
} coverpoint_type_option;

typedef struct {
  int weight;
  int goal;
  string comment;
} cross_type_option;

// The numbers of a coverpoint's counting bins, as a cross selects them.
typedef int coverage_bin_numbers[$];

// Tuples of a cross's bins, by their numbers.
typedef longint coverage_tuples[$];

typedef class covergroup_instance;
typedef class covergroup_type;
typedef class coverage_registry;

// A covergroup type by its place among the run's types. What a type keeps
// names its type by this, so nothing it keeps holds the type, and all of it
// ends when the run's types do.
typedef struct {
  int index;
} covergroup_type_id;

// What a bin counts toward (LRM 19.5.5, 19.5.6), or that it catches what no
// other bin does (LRM 19.5).
typedef enum int {
  COVERAGE_BINS,
  COVERAGE_IGNORE_BINS,
  COVERAGE_ILLEGAL_BINS,
  COVERAGE_DEFAULT_BINS
} coverage_bin_kind;

// How a transition step repeats (LRM 19.5.2).
typedef enum int {
  COVERAGE_ONCE,
  COVERAGE_CONSECUTIVE,
  COVERAGE_GOTO,
  COVERAGE_NONCONSECUTIVE
} coverage_repetition;

// How many bins one bin construct makes (LRM 19.5.1): one, one per value
// (`b[]`), or the fixed number its brackets give (`b[N]`).
typedef enum int {
  COVERAGE_ONE_BIN,
  COVERAGE_BIN_PER_VALUE,
  COVERAGE_FIXED_BINS
} coverage_bin_array;

// A value a bin of an integral coverpoint is given, as the bits of the type it
// is written in, the most significant first, and where such a value lies
// against those the coverpoint's type holds (LRM 19.5.7).
typedef logic coverage_value_bits[];

typedef enum int {
  COVERAGE_BELOW_TYPE,
  COVERAGE_WITHIN_TYPE,
  COVERAGE_ABOVE_TYPE
} coverage_place;

// A coverpoint or a cross: what an instance's coverage and its type's are
// computed over (LRM 19.11).
virtual class coverage_item;
  string name;
  // Whether `start` or `stop` was called last (LRM 19.8).
  bit collecting = 1;
  // The type of the covergroup whose instance holds it, which keeps its type
  // options (LRM 19.7).
  protected covergroup_type_id type_id;
  // Its place among every item of the covergroup's lineage, which its type's
  // options for it are kept by.
  protected int position;

  // An item a covergroup extending another replaces is built and sampled
  // still, for the crosses over it, but is no part of what the instance covers
  // (LRM 19.4.1); the instance's type says which items those are.
  function new(covergroup_instance group, string name, int position);
    this.name = name;
    this.position = position;
    type_id = group.type_id;
    if (coverage_registry::type_at(type_id).counts(position)) group.add(position, this);
  endfunction

  pure virtual function int weight();
  pure virtual function int goal();
  pure virtual function int at_least();

  // The bins that count toward coverage and how many of them were hit at
  // least `at_least` times; a bin with no value and no sequence is no such bin
  // (LRM 19.11.1).
  pure virtual function void parts(output int covered, output int total);

  // Every bin that counts toward coverage, by its name, with its count, which
  // is how instances of one type are merged (LRM 19.11.3).
  pure virtual function void counts_by_name(ref longint counts[string]);

  function void start();
    collecting = 1;
  endfunction

  function void stop();
    collecting = 0;
  endfunction

  // A coverage number in [0, 100] from what was covered of how many, with the
  // answer the standard gives where there is nothing to cover (LRM 19.11).
  static function real ratio(int covered, int total, int weight);
    if (total == 0) return weight == 0 ? 100.0 : 0.0;
    return 100.0 * covered / total;
  endfunction

  // `get_inst_coverage` of a coverpoint or a cross (LRM 19.8), with and
  // without the counts.
  function real get_inst_coverage(ref int covered, ref int total);
    parts(covered, total);
    return ratio(covered, total, weight());
  endfunction

  function real inst_coverage();
    int covered;
    int total;
    return get_inst_coverage(covered, total);
  endfunction

  virtual function bit is_cross();
    return 0;
  endfunction

  // This item in the coverage database (LRM 19.9): its counting bins by name,
  // as a coverpoint of the UCIS interchange format, which holds one with no
  // bin at all as nothing.
  virtual function void write_database(int fd);
    longint counts[string];
    counts_by_name(counts);
    if (counts.size() == 0) return;
    $fdisplay(fd, "        <coverpoint name=\"%s\" key=\"0\">",
              coverage_registry::escaped(name));
    $fdisplay(fd, "          <options weight=\"%0d\" goal=\"%0d\" at_least=\"%0d\"/>",
              weight(), goal(), at_least());
    foreach (counts[b]) begin
      $fdisplay(fd, "          <coverpointBin name=\"%s\" type=\"bins\" key=\"0\">",
                coverage_registry::escaped(b));
      $fdisplay(fd, "            <range from=\"-1\" to=\"-1\">");
      $fdisplay(fd, "              <contents coverageCount=\"%0d\"/>", counts[b]);
      $fdisplay(fd, "            </range>");
      $fdisplay(fd, "          </coverpointBin>");
    end
    $fdisplay(fd, "        </coverpoint>");
  endfunction
endclass

// A coverpoint as a cross sees it (LRM 19.6): its bins that count, numbered,
// and which of them the last sample hit.
virtual class coverage_coverpoint extends coverage_item;
  coverpoint_option option;
  // The numbers of the counting bins the last sample hit, empty where the
  // sample did not count.
  int hits[$];

  function new(covergroup_instance group, string name, int position);
    super.new(group, name, position);
    option.weight = 1;
    option.goal = 100;
    option.comment = "";
    option.at_least = group.option.at_least;
    option.auto_bin_max = group.option.auto_bin_max;
    option.detect_overlap = group.option.detect_overlap;
  endfunction

  virtual function int weight();
    return option.weight;
  endfunction

  virtual function int goal();
    return option.goal;
  endfunction

  virtual function int at_least();
    return option.at_least;
  endfunction

  pure virtual function int normal_bin_count();
  pure virtual function string normal_bin_name(int index);
  // The numbers of the counting bins the bin construct numbered `construct`
  // made: one bin, or every bin of an array of bins.
  pure virtual function void bins_of_construct(int construct, ref int indices[$]);
  // How many values one counting bin holds, or -1 where it holds more than
  // can be counted.
  pure virtual function longint bin_size(int index);

  // What `binsof` names (LRM 19.6.1): every counting bin, or those one bin
  // construct made.
  function coverage_bin_numbers all_numbers();
    coverage_bin_numbers numbers;
    for (int i = 0; i < normal_bin_count(); i++) numbers.push_back(i);
    return numbers;
  endfunction

  function coverage_bin_numbers numbers_of_construct(int construct);
    coverage_bin_numbers numbers;
    bins_of_construct(construct, numbers);
    return numbers;
  endfunction

  // Whatever the last sample hit no longer counts toward a cross, the
  // coverpoint's guard having been false (LRM 19.5).
  function void skip();
    hits.delete();
  endfunction
endclass

// A coverpoint of an integral expression (LRM 19.5), whose values are compared
// at the coverpoint's type (LRM 19.5.7).
class integral_coverpoint #(type T = int) extends coverage_coverpoint;
  typedef bit [$bits(T)-1:0] key_t;
  typedef logic [$bits(T)-1:0] pattern_t;
  typedef bit [$bits(T)+31:0] size_t;
  // The values from `lo` to `hi` whose `known` bits are `bits`, as keys: a
  // value's key orders it as its type does. A range knows no bit, and a
  // wildcard value (LRM 19.5.4) is every value knowing the bits it compares.
  // A set of values is a list of these, which every difference and
  // intersection below keeps in this form, so what a bin holds grows with the
  // text that gave it and never with how many values that text stands for.
  typedef struct {
    key_t lo;
    key_t hi;
    key_t known;
    key_t bits;
  } bounded_pattern_t;

  // A bin of values (LRM 19.5.1), or an array of them, one per value (`b[]`).
  // `construct` is the number of the source construct that made it, which its
  // `iff` names; an automatic bin has none. Its values are disjoint.
  typedef struct {
    string name;
    coverage_bin_kind kind;
    int construct;
    bit per_value;
    bit gated;
    bounded_pattern_t values[$];
    longint count;
    int first_index;
  } value_bin_t;

  // One step of a transition (LRM 19.5.2).
  typedef struct {
    bounded_pattern_t values[$];
    coverage_repetition repetition;
    int least;
    int most;
  } step_t;

  typedef step_t steps_t[$];
  typedef T values_t[$];

  // Where one attempt at a sequence stands: the step it is in, how many times
  // that step has matched, and whether a value that is no match of it came
  // since the last time it did.
  typedef struct {
    int step;
    int matched;
    bit apart;
  } attempt_t;

  // A transition bin: one name for every sequence of `sequences`.
  typedef struct {
    string name;
    coverage_bin_kind kind;
    int construct;
    bit gated;
    longint count;
    int first_index;
  } transition_bin_t;

  local key_t sign_flip;
  local value_bin_t value_bins[$];
  local longint per_value_counts[int][key_t];
  local transition_bin_t transition_bins[$];
  local step_t sequences[int][$][$];
  local attempt_t attempts[int][$][$];
  local bit default_sequence_present;
  local int default_sequence_construct;
  local bit default_sequence_gated = 1;
  local string default_sequence_name;
  local longint default_sequence_count;
  local bit has_sample;
  // Whether the source writes bins that count, whatever values are left them.
  local bit declares_counting;
  local int counting;
  local string enum_names[key_t];
  // The bins being given: their name, or none for the values a cross selects
  // by, what they count toward, whether they are one bin (0), one per value (1)
  // or a fixed number (2), how many, whether they are `wildcard` bins, and the
  // range list so far.
  local string pending_name;
  local bit pending_wildcard;
  local int pending_construct;
  local coverage_bin_kind pending_kind;
  local coverage_bin_array pending_array;
  local int pending_count;
  local bounded_pattern_t pending[$];
  local bit filtering;
  local bit kept_values[key_t];
  local step_t pending_steps[$];
  local step_t pending_sequences[$][$];

  function new(covergroup_instance group, string name, int position);
    super.new(group, name, position);
    sign_flip = (T'(-1) < T'(0)) ? key_t'(1) << ($bits(T) - 1) : '0;
  endfunction

  local function key_t key_of(T value);
    return key_t'(value) ^ sign_flip;
  endfunction

  local function T value_of(key_t key);
    return T'(key ^ sign_flip);
  endfunction

  local function string spell(key_t key);
    if (enum_names.exists(key)) return enum_names[key];
    return $sformatf("%0d", value_of(key));
  endfunction

  local function bounded_pattern_t range_of(key_t lo, key_t hi);
    return '{lo, hi, '0, '0};
  endfunction

  local function key_t bits_below(int position);
    key_t ones = '1;
    return ~(ones << position);
  endfunction

  // The least key from `from` up whose known bits are `pattern`'s, whatever
  // its bounds, where there is one. Above the highest known bit `from` gets
  // wrong, the key keeps `from`'s bits; at that bit it either raises `from` by
  // taking the known bit, or must carry into the lowest unknown bit above it
  // that `from` leaves 0. Below, it takes the least the pattern allows.
  local function bit least_matching(bounded_pattern_t pattern, key_t from, output key_t least);
    for (int i = $bits(T) - 1; i >= 0; i--) begin
      if (!pattern.known[i] || from[i] == pattern.bits[i]) continue;
      if (pattern.bits[i]) begin
        least = (from & ~bits_below(i + 1)) | (pattern.bits & bits_below(i + 1));
        return 1;
      end
      for (int j = i + 1; j < $bits(T); j++) begin
        if (pattern.known[j] || from[j]) continue;
        least = (from & ~bits_below(j + 1)) | (key_t'(1) << j) | (pattern.bits & bits_below(j));
        return 1;
      end
      return 0;
    end
    least = from;
    return 1;
  endfunction

  // The least value of `piece` from `from` up, where there is one.
  local function bit least_in(bounded_pattern_t piece, key_t from, output key_t least);
    if (!least_matching(piece, from > piece.lo ? from : piece.lo, least)) return 0;
    return least <= piece.hi;
  endfunction

  local function bit holds_any(bounded_pattern_t piece);
    key_t least;
    return least_in(piece, piece.lo, least);
  endfunction

  // How many keys up to `last` have `pattern`'s known bits, whatever its
  // bounds: walking down `last`'s bits, every key that agrees with it above a
  // 1 and has a 0 there is below it, and those are as many as the unknown
  // bits below that 1 allow.
  local function size_t count_through(bounded_pattern_t pattern, key_t last);
    size_t count = 0;
    int unknown_below = $countones(~pattern.known);
    for (int i = $bits(T) - 1; i >= 0; i--) begin
      if (!pattern.known[i]) unknown_below--;
      if (last[i]) begin
        if (!pattern.known[i] || !pattern.bits[i]) count += size_t'(1) << unknown_below;
        if (pattern.known[i] && !pattern.bits[i]) return count;
      end else if (pattern.known[i] && pattern.bits[i]) begin
        return count;
      end
    end
    return count + 1;
  endfunction

  // A piece knowing no bit is a range, counted by its length: every sample of
  // a bin per value counts the values below its own, and a range is then
  // counted without a walk over its bits.
  local function size_t count_of(bounded_pattern_t piece);
    if (piece.lo > piece.hi) return 0;
    if (piece.known == '0) return size_t'(piece.hi) - size_t'(piece.lo) + 1;
    return count_through(piece, piece.hi) - (piece.lo == '0 ? 0 : count_through(piece, piece.lo - 1));
  endfunction

  // The values both pieces hold, where there are any.
  local function bit intersection(bounded_pattern_t a, bounded_pattern_t b,
                                  output bounded_pattern_t common);
    if (((a.bits ^ b.bits) & a.known & b.known) != '0) return 0;
    common.lo = a.lo > b.lo ? a.lo : b.lo;
    common.hi = a.hi < b.hi ? a.hi : b.hi;
    if (common.lo > common.hi) return 0;
    common.known = a.known | b.known;
    common.bits = a.bits | b.bits;
    return holds_any(common);
  endfunction

  local function void keep_if_any(ref bounded_pattern_t values[$], input bounded_pattern_t piece);
    if (holds_any(piece)) values.push_back(piece);
  endfunction

  // The values of `from` that `removed` does not hold, as disjoint pieces:
  // those below its bounds, those above them, and, within them, for each bit
  // `removed` knows and `from` does not, those differing from `removed` there
  // while agreeing with it on every such bit above.
  local function void difference(bounded_pattern_t from, bounded_pattern_t removed,
                                 ref bounded_pattern_t left[$]);
    bounded_pattern_t common;
    bounded_pattern_t agreeing;
    if (!intersection(from, removed, common)) begin
      left.push_back(from);
      return;
    end
    if (removed.lo > from.lo) keep_if_any(left, '{from.lo, removed.lo - 1, from.known, from.bits});
    if (removed.hi < from.hi) keep_if_any(left, '{removed.hi + 1, from.hi, from.known, from.bits});
    agreeing = '{common.lo, common.hi, from.known, from.bits};
    for (int i = $bits(T) - 1; i >= 0; i--) begin
      bounded_pattern_t differing;
      if (!removed.known[i] || from.known[i]) continue;
      differing = agreeing;
      differing.known[i] = 1;
      differing.bits[i] = !removed.bits[i];
      keep_if_any(left, differing);
      agreeing.known[i] = 1;
      agreeing.bits[i] = removed.bits[i];
    end
  endfunction

  // The values of `values` that `removed` does not hold. `removed` is in order
  // of its lower bounds, so the pieces of it whose bounds reach a piece of
  // `values` begin at the first whose greatest upper bound so far reaches it,
  // and end before the first starting past it; only those are taken away.
  local function void subtract(ref bounded_pattern_t values[$], input bounded_pattern_t removed[$]);
    bounded_pattern_t left[$];
    key_t reach[$];
    foreach (removed[r])
      reach.push_back(r == 0 || removed[r].hi > reach[r - 1] ? removed[r].hi : reach[r - 1]);
    foreach (values[v]) begin
      bounded_pattern_t remaining[$];
      int first = 0;
      int past = removed.size();
      while (first < past) begin
        int middle = (first + past) / 2;
        if (reach[middle] < values[v].lo) first = middle + 1;
        else past = middle;
      end
      remaining.push_back(values[v]);
      for (int r = first; r < removed.size() && removed[r].lo <= values[v].hi; r++) begin
        bounded_pattern_t cut[$];
        foreach (remaining[k]) difference(remaining[k], removed[r], cut);
        remaining = cut;
      end
      foreach (remaining[k]) left.push_back(remaining[k]);
    end
    values = left;
  endfunction

  // Keeps of `values` only what `kept` also holds.
  local function void keep_common(ref bounded_pattern_t values[$], input bounded_pattern_t kept[$]);
    bounded_pattern_t common_values[$];
    foreach (values[v]) begin
      foreach (kept[k]) begin
        bounded_pattern_t common;
        if (intersection(values[v], kept[k], common)) common_values.push_back(common);
      end
    end
    values = common_values;
  endfunction

  local function bit overlap(input bounded_pattern_t a[$], input bounded_pattern_t b[$]);
    bounded_pattern_t common;
    foreach (a[i]) foreach (b[j]) if (intersection(a[i], b[j], common)) return 1;
    return 0;
  endfunction

  // Makes the pieces disjoint, and joins two of one pattern whose bounds touch
  // or overlap. Taken in order of their lower bounds, a piece starting past
  // every upper bound taken so far shares no value with what was taken, so
  // only pieces whose bounds overlap are subtracted from one another.
  local function void normalize(ref bounded_pattern_t values[$]);
    bounded_pattern_t sorted[$] = values;
    key_t reach;
    sorted.sort(p) with (p.lo);
    values.delete();
    foreach (sorted[i]) begin
      bounded_pattern_t fresh[$];
      keep_if_any(fresh, sorted[i]);
      if (values.size() > 0 && sorted[i].lo <= reach) subtract(fresh, values);
      foreach (fresh[j]) begin
        if (values.size() == 0 || fresh[j].hi > reach) reach = fresh[j].hi;
        if (values.size() > 0 && values[$].known == fresh[j].known &&
            values[$].bits == fresh[j].bits &&
            (values[$].hi == '1 || fresh[j].lo <= values[$].hi + 1)) begin
          if (fresh[j].hi > values[$].hi) values[$].hi = fresh[j].hi;
        end else begin
          values.push_back(fresh[j]);
        end
      end
    end
  endfunction

  local function bit contains(input bounded_pattern_t values[$], key_t key);
    foreach (values[i])
      if (key >= values[i].lo && key <= values[i].hi && (key & values[i].known) == values[i].bits)
        return 1;
    return 0;
  endfunction

  // How many values disjoint pieces hold.
  local function size_t size_of(input bounded_pattern_t values[$]);
    size_t total = 0;
    foreach (values[i]) total += count_of(values[i]);
    return total;
  endfunction

  // How many values of disjoint pieces are below `key`: its place among them,
  // ascending.
  local function size_t count_below(input bounded_pattern_t values[$], key_t key);
    size_t below = 0;
    if (key == '0) return 0;
    foreach (values[i]) begin
      bounded_pattern_t part = values[i];
      if (part.hi >= key) part.hi = key - 1;
      below += count_of(part);
    end
    return below;
  endfunction

  // The value at `position` among disjoint pieces' values, ascending: the
  // greatest key with no more values below it than `position`.
  local function key_t key_at(input bounded_pattern_t values[$], size_t position);
    key_t key = '0;
    for (int i = $bits(T) - 1; i >= 0; i--) begin
      key_t higher = key | (key_t'(1) << i);
      if (count_below(values, higher) <= position) key = higher;
    end
    return key;
  endfunction

  // Every value disjoint pieces hold, ascending: each piece's own in order,
  // then sorted together.
  local function void list_keys(input bounded_pattern_t values[$], ref key_t keys[$]);
    keys.delete();
    foreach (values[i]) begin
      key_t key;
      bit more = least_in(values[i], values[i].lo, key);
      while (more) begin
        keys.push_back(key);
        if (key == values[i].hi) break;
        more = least_in(values[i], key + 1, key);
      end
    end
    keys.sort();
  endfunction

  // Opens the bins one `bins`, `ignore_bins` or `illegal_bins` construct
  // makes (LRM 19.5.1), `count` of them where the construct gives a number.
  // Its range list is then given one element at a time, each value in the type
  // it is written in and resolved to the coverpoint's here (LRM 19.5.7). Each
  // construct of the coverpoint is numbered by its place among them in the
  // source.
  function void begin_bins(int construct, string bin_name, coverage_bin_kind kind,
                           coverage_bin_array array_kind, int count);
    pending_construct = construct;
    pending_name = bin_name;
    pending_wildcard = 0;
    if (kind == COVERAGE_BINS) declares_counting = 1;
    pending_kind = kind;
    pending_array = array_kind;
    pending_count = count;
    pending.delete();
  endfunction

  // The bins being given are `wildcard` bins, whose values' x, z and ? bits
  // stand for either bit before anything else reads them (LRM 19.5.4, 19.5.7).
  function void mark_wildcard();
    pending_wildcard = 1;
  endfunction

  // Says that the element just given holds values the coverpoint's type does
  // not, which are no part of the bins (LRM 19.5.7).
  local function void report_left_out();
    if (pending_name == "")
      $warning("'intersect' lists values that no bin of coverpoint '%s' holds; they are left out", name);
    else
      $warning("bins '%s' of coverpoint '%s' list values that can never count; they are left out", pending_name, name);
  endfunction

  // How many bits `bits` holds above those the coverpoint's type does.
  local static function int bits_above(coverage_value_bits bits);
    return bits.size() > $bits(T) ? bits.size() - $bits(T) : 0;
  endfunction

  // The bits of a value at the coverpoint's width, a narrower one extended by
  // `sign`.
  local static function pattern_t cast_bits(coverage_value_bits bits, bit sign);
    for (int i = 0; i < $bits(T); i++)
      cast_bits[i] = i < bits.size() ? bits[bits.size() - 1 - i] : sign;
  endfunction

  // Where the number a value writes lies against those the type holds, and the
  // key of its cast.
  local function coverage_place place_of(coverage_value_bits bits, bit is_signed, output key_t key);
    bit negative = is_signed && bits[0];
    coverage_place outside = negative ? COVERAGE_BELOW_TYPE : COVERAGE_ABOVE_TYPE;
    pattern_t cast = cast_bits(bits, negative);
    key = key_of(T'(cast));
    if (negative && sign_flip == '0) return outside;
    if (sign_flip != '0 && cast[$bits(T)-1] != negative) return outside;
    for (int i = 0; i < bits_above(bits); i++) if (bits[i] != negative) return outside;
    return COVERAGE_WITHIN_TYPE;
  endfunction

  // Adds the values `bits` stands for that equal their cast to the coverpoint's
  // type, each bit that is x or z standing for both, and says in `left_out`
  // whether there are others. Bits the cast drops, and the one it makes a
  // sign, have to be the value's own sign; a sign standing for both is two
  // values' worth of bits, since every bit above the type's follows it.
  local function void add_pattern(coverage_value_bits bits, bit is_signed, inout bit left_out);
    bit negative = 0;
    pattern_t cast;
    key_t known;
    if (is_signed) begin
      if ($isunknown(bits[0])) begin
        for (int sign = 0; sign < 2; sign++) begin
          bits[0] = sign[0];
          add_pattern(bits, is_signed, left_out);
        end
        return;
      end
      negative = bits[0];
    end
    if (negative && sign_flip == '0) begin
      left_out = 1;
      return;
    end
    for (int i = 0; i < bits_above(bits); i++) begin
      if (bits[i] === negative) continue;
      left_out = 1;
      if (!$isunknown(bits[i])) return;
    end
    cast = cast_bits(bits, negative);
    if (is_signed && sign_flip != '0 && cast[$bits(T)-1] !== negative) begin
      left_out = 1;
      if (!$isunknown(cast[$bits(T)-1])) return;
      cast[$bits(T)-1] = negative;
    end
    for (int i = 0; i < $bits(T); i++) known[i] = !$isunknown(cast[i]);
    if (known == '1) pending.push_back(range_of(key_of(T'(cast)), key_of(T'(cast))));
    else pending.push_back('{'0, '1, known, key_of(T'(cast)) & known});
  endfunction

  // A single value: no part of the bins where the type does not hold it, or
  // where it has an x or z bit no wildcard gives a meaning.
  function void add_value(coverage_value_bits bits, bit is_signed);
    bit left_out = !pending_wildcard && $isunknown(bits);
    if (!left_out) add_pattern(bits, is_signed, left_out);
    if (left_out) report_left_out();
  endfunction

  // The whole number a real end of a range reaches to within the range, at a
  // width holding every finite real.
  static function logic signed [1024:0] whole_number(real value, bit upward);
    return upward ? $ceil(value) : $floor(value);
  endfunction

  // A single real value, which no integral type holds where it has a fraction.
  function void add_real_value(real value);
    logic signed [1024:0] whole = whole_number(value, 0);
    if (value != $floor(value)) report_left_out();
    else add_value({>>{whole}}, 1);
  endfunction

  // Resolves one end of a range: the key of its cast, where its number lies
  // against those the type holds, and whether it is unsigned and equals its
  // cast. An unsigned operand makes `==` compare bits (LRM 11.8.1), so it does
  // wherever the cast drops no 1, though a signed type then reads another
  // number. A wildcard bin's end is the least value it stands for, or the
  // `greatest`; in any other bin an x or z bit has no meaning, and the answer
  // is 0, the range left out.
  local function bit resolve_end(coverage_value_bits bits, bit is_signed, bit greatest,
                                 output key_t key, output coverage_place place,
                                 output bit same_bits);
    if (!pending_wildcard && $isunknown(bits)) begin
      report_left_out();
      return 0;
    end
    foreach (bits[i])
      if ($isunknown(bits[i])) bits[i] = (i == 0 && is_signed) ? !greatest : greatest;
    place = place_of(bits, is_signed, key);
    same_bits = !is_signed;
    for (int i = 0; i < bits_above(bits); i++) if (bits[i]) same_bits = 0;
    return 1;
  endfunction

  // Adds the values between two ends that the type holds, which are none where
  // both ends lie on one side of it or stand in the wrong order.
  local function void add_between(coverage_place lo_place, key_t lo, coverage_place hi_place,
                                  key_t hi);
    if (lo_place == COVERAGE_ABOVE_TYPE || hi_place == COVERAGE_BELOW_TYPE) begin
      if (lo_place == hi_place) report_left_out();
      return;
    end
    pending.push_back(range_of(lo_place == COVERAGE_BELOW_TYPE ? '0 : lo,
                               hi_place == COVERAGE_ABOVE_TYPE ? '1 : hi));
    if (lo_place != COVERAGE_WITHIN_TYPE || hi_place != COVERAGE_WITHIN_TYPE) report_left_out();
  endfunction

  // A range, whose values the type does not hold are no part of the bins. Of
  // one with two unsigned ends that equal their casts, so does every value
  // between, and each is cast: a signed type reads those past its greatest as
  // negative, which makes the range two.
  function void add_range(coverage_value_bits lo, bit lo_signed, coverage_value_bits hi,
                          bit hi_signed);
    coverage_place lo_place;
    coverage_place hi_place;
    key_t lo_key;
    key_t hi_key;
    bit lo_same_bits;
    bit hi_same_bits;
    if (!resolve_end(lo, lo_signed, 0, lo_key, lo_place, lo_same_bits)) return;
    if (!resolve_end(hi, hi_signed, 1, hi_key, hi_place, hi_same_bits)) return;
    if (!lo_same_bits || !hi_same_bits) begin
      add_between(lo_place, lo_key, hi_place, hi_key);
    end else if ((lo_key ^ sign_flip) <= (hi_key ^ sign_flip)) begin
      if (lo_key <= hi_key) begin
        pending.push_back(range_of(lo_key, hi_key));
      end else begin
        pending.push_back(range_of(lo_key, '1));
        pending.push_back(range_of('0, hi_key));
      end
    end
  endfunction

  // A range one of whose ends is `$`: the least or the greatest value of the
  // coverpoint's type (LRM 19.5.1). The other end is a value cast to that type
  // where it equals its cast.
  function void add_range_from_least(coverage_value_bits hi, bit is_signed);
    coverage_place place;
    key_t key;
    bit same_bits;
    if (!resolve_end(hi, is_signed, 1, key, place, same_bits)) return;
    add_between(COVERAGE_WITHIN_TYPE, '0, same_bits ? COVERAGE_WITHIN_TYPE : place, key);
  endfunction

  function void add_range_to_greatest(coverage_value_bits lo, bit is_signed);
    coverage_place place;
    key_t key;
    bit same_bits;
    if (!resolve_end(lo, is_signed, 0, key, place, same_bits)) return;
    add_between(same_bits ? COVERAGE_WITHIN_TYPE : place, key, COVERAGE_WITHIN_TYPE, '1);
  endfunction

  // Every value of the coverpoint, for a bin naming the coverpoint itself
  // (LRM 19.5.1.1).
  function void add_every_value();
    pending.push_back(range_of('0, '1));
  endfunction

  // The values of the range list just given, in its order, each element's own
  // ascending, for a `with` filter (LRM 19.5.1.1) to be evaluated over, each
  // one's answer handed back by `keep_value`.
  function values_t pending_values();
    values_t listed;
    foreach (pending[i]) begin
      bounded_pattern_t element[$];
      key_t keys[$];
      element.push_back(pending[i]);
      list_keys(element, keys);
      foreach (keys[k]) listed.push_back(value_of(keys[k]));
    end
    return listed;
  endfunction

  function void keep_value(T value, bit kept);
    filtering = 1;
    if (kept) kept_values[key_of(value)] = 1;
  endfunction

  // The bins the construct makes. A `with` filter drops what it does not keep
  // before the values are distributed among the bins, or after where the
  // type's `distribute_first` says so (LRM 19.5.1.1, 19.7.1).
  function void end_bins();
    covergroup_type group_type = coverage_registry::type_at(type_id);
    if (!filtering) begin
      make_value_bins(pending_name, pending_kind, pending_array, pending_count, pending);
    end else if (group_type.type_option.distribute_first) begin
      bounded_pattern_t kept[$];
      int first = value_bins.size();
      make_value_bins(pending_name, pending_kind, pending_array, pending_count, pending);
      foreach (kept_values[key]) kept.push_back(range_of(key, key));
      normalize(kept);
      for (int i = first; i < value_bins.size(); i++) keep_common(value_bins[i].values, kept);
    end else begin
      bounded_pattern_t listed[$];
      values_t candidates = pending_values();
      foreach (candidates[i])
        if (kept_values.exists(key_of(candidates[i])))
          listed.push_back(range_of(key_of(candidates[i]), key_of(candidates[i])));
      make_value_bins(pending_name, pending_kind, pending_array, pending_count, listed);
    end
    pending.delete();
    kept_values.delete();
    filtering = 0;
  endfunction

  // A bin of the values `elements` lists (LRM 19.5.1). An array of a fixed
  // number of bins takes the values in the list's order, each element's own
  // ascending, B to a bin and the rest to the last; an open array is a bin per
  // distinct value.
  local function void make_value_bins(string bin_name, coverage_bin_kind kind,
                                      coverage_bin_array array_kind, int count,
                                      bounded_pattern_t elements[$]);
    if (array_kind == COVERAGE_FIXED_BINS && kind == COVERAGE_BINS) begin
      size_t total = 0;
      size_t each;
      foreach (elements[i]) total += count_of(elements[i]);
      each = total / count;
      if (each == 0) each = 1;
      for (int b = 0; b < count; b++) begin
        value_bin_t bin;
        size_t first = size_t'(b) * each;
        size_t last = (b == count - 1) ? total : first + each;
        if (last > total) last = total;
        bin.name = $sformatf("%s[%0d]", bin_name, b);
        bin.kind = kind;
        bin.construct = pending_construct;
        bin.gated = 1;
        if (first < total) take_positions(elements, first, last, bin.values);
        normalize(bin.values);
        value_bins.push_back(bin);
      end
      return;
    end
    begin
      value_bin_t bin;
      bin.name = bin_name;
      bin.kind = kind;
      bin.construct = pending_construct;
      bin.gated = 1;
      bin.per_value = array_kind != COVERAGE_ONE_BIN && kind == COVERAGE_BINS;
      bin.values = elements;
      normalize(bin.values);
      value_bins.push_back(bin);
    end
  endfunction

  // The values at positions [first, last) of a list of elements, each
  // element's own ascending. Those of one element are that element cut at the
  // first and the last of them.
  local function void take_positions(input bounded_pattern_t elements[$], size_t first,
                                     size_t last, ref bounded_pattern_t taken[$]);
    size_t position = 0;
    foreach (elements[i]) begin
      size_t from = position;
      size_t to = position + count_of(elements[i]);
      if (to > from && to > first && from < last) begin
        bounded_pattern_t element[$];
        size_t lo = (first > from) ? first - from : 0;
        size_t hi = ((last < to) ? last : to) - from - 1;
        element.push_back(elements[i]);
        taken.push_back('{key_at(element, lo), key_at(element, hi), elements[i].known,
                          elements[i].bits});
      end
      position = to;
    end
  endfunction

  // The bin that catches every value no other bin of the coverpoint has
  // (LRM 19.5); it counts toward nothing.
  function void add_default_bin(int construct, string bin_name, bit per_value);
    value_bin_t bin;
    bin.name = bin_name;
    bin.kind = COVERAGE_DEFAULT_BINS;
    bin.construct = construct;
    bin.per_value = per_value;
    bin.gated = 1;
    value_bins.push_back(bin);
  endfunction

  // A transition bin of its sequences (LRM 19.5.2), each a list of steps.
  local function void add_transition_bin(string bin_name, coverage_bin_kind kind,
                                         step_t bin_sequences[$][$]);
    transition_bin_t bin;
    bin.name = bin_name;
    bin.kind = kind;
    bin.construct = pending_construct;
    bin.gated = 1;
    sequences[transition_bins.size()] = bin_sequences;
    attempts[transition_bins.size()] = {};
    foreach (bin_sequences[s]) attempts[transition_bins.size()].push_back({});
    transition_bins.push_back(bin);
  endfunction

  // Opens the bins one transition construct makes (LRM 19.5.2): one bin for
  // every sequence of its list, or with `per_sequence` (`b[]`), one bin for
  // each sequence of values the list stands for. Each sequence is then given
  // step by step, each step's values as a range list.
  function void begin_transition_bins(int construct, string bin_name, coverage_bin_kind kind,
                                     bit per_sequence);
    pending_construct = construct;
    pending_name = bin_name;
    pending_kind = kind;
    pending_array = per_sequence ? COVERAGE_BIN_PER_VALUE : COVERAGE_ONE_BIN;
    pending_wildcard = 0;
    if (kind == COVERAGE_BINS) declares_counting = 1;
    pending_sequences.delete();
  endfunction

  function void begin_sequence();
    pending_steps.delete();
  endfunction

  function void begin_step();
    pending.delete();
  endfunction

  function void end_step(coverage_repetition repetition, int least, int most);
    step_t made;
    made.values = pending;
    normalize(made.values);
    made.repetition = repetition;
    made.least = least;
    made.most = most;
    pending_steps.push_back(made);
    pending.delete();
  endfunction

  // A sequence holding a step no value takes is no sequence of the bin, as a
  // value the type does not hold is no value of one (LRM 19.5.7), and neither
  // is one that never reaches a second sample, which is no transition (LRM
  // 19.5.2).
  function void end_sequence();
    foreach (pending_steps[i])
      if (pending_steps[i].values.size() == 0 && pending_steps[i].least > 0) return;
    if (is_transition(pending_steps, pending_steps.size() - 1))
      pending_sequences.push_back(pending_steps);
  endfunction

  // Whether the steps up to `last` can take two samples, the fewest a
  // transition has (LRM 19.5.2).
  local function bit is_transition(step_t steps[$], int last);
    longint longest = 0;
    for (int i = 0; i <= last; i++) begin
      bit occurs = steps[i].values.size() > 0 && steps[i].most > 0;
      if (occurs) longest += steps[i].most;
      // Other values may come before a match of a goto or a nonconsecutive
      // repetition, and between a nonconsecutive one and what follows it.
      if (occurs && steps[i].repetition == COVERAGE_GOTO) longest++;
      if ((occurs || i < last) && steps[i].repetition == COVERAGE_NONCONSECUTIVE) longest++;
    end
    return longest > 1;
  endfunction

  function void end_transition_bins();
    if (pending_array == COVERAGE_BIN_PER_VALUE) begin
      key_t concrete[$][$];
      // A sequence the list names in several ways is one bin.
      bit made[string];
      foreach (pending_sequences[s]) begin
        steps_t shapes[$];
        shapes_of(pending_sequences[s], 0, {}, shapes);
        foreach (shapes[k]) list_sequences(shapes[k], 0, {}, concrete);
      end
      foreach (concrete[c]) begin
        string bin_name = $sformatf("%s[%s]", pending_name, spell_sequence(concrete[c]));
        if (made.exists(bin_name)) continue;
        made[bin_name] = 1;
        add_transition_bin(bin_name, pending_kind, '{steps_of(concrete[c])});
      end
    end else begin
      add_transition_bin(pending_name, pending_kind, pending_sequences);
    end
    pending_sequences.delete();
  endfunction

  // Every sequence of values a shape stands for, one of its step's values at
  // each sample.
  local function void list_sequences(steps_t shape, int at, key_t prefix[$], ref key_t out[$][$]);
    key_t keys[$];
    if (at == shape.size()) begin
      out.push_back(prefix);
      return;
    end
    list_keys(shape[at].values, keys);
    foreach (keys[i]) list_sequences(shape, at + 1, {prefix, keys[i]}, out);
  endfunction

  // Every shape a sequence of steps of bounded length takes: each step
  // repeated each number of times it may repeat, as one step a sample. A shape
  // of fewer than two samples is no transition (LRM 19.5.2).
  local function void shapes_of(step_t steps[$], int at, steps_t prefix, ref steps_t out[$]);
    step_t once;
    if (at == steps.size()) begin
      if (prefix.size() > 1) out.push_back(prefix);
      return;
    end
    once = steps[at];
    once.repetition = COVERAGE_ONCE;
    once.least = 1;
    once.most = 1;
    for (int times = steps[at].least; times <= steps[at].most; times++) begin
      steps_t longer = prefix;
      for (int k = 0; k < times; k++) longer.push_back(once);
      shapes_of(steps, at + 1, longer, out);
    end
  endfunction

  local function bit bounded(step_t steps[$]);
    foreach (steps[i])
      if (steps[i].repetition == COVERAGE_GOTO || steps[i].repetition == COVERAGE_NONCONSECUTIVE)
        return 0;
    return 1;
  endfunction

  local function steps_t steps_of(key_t values[$]);
    foreach (values[i]) begin
      step_t one;
      one.values.push_back(range_of(values[i], values[i]));
      one.repetition = COVERAGE_ONCE;
      one.least = 1;
      one.most = 1;
      steps_of.push_back(one);
    end
  endfunction

  local function string spell_sequence(key_t values[$]);
    string spelled;
    foreach (values[i]) spelled = {spelled, i > 0 ? "=>" : "", spell(values[i])};
    return spelled;
  endfunction

  // The sequences of `shape` in which `excluded` does not occur from the
  // sample `start` on: for each step of the occurrence, those that leave it
  // there after staying in it at every step before.
  local function void without_occurrence(steps_t shape, steps_t excluded, int start,
                                         ref steps_t left[$]);
    steps_t staying = shape;
    for (int i = 0; i < excluded.size(); i++) begin
      bounded_pattern_t leaving[$] = staying[start + i].values;
      subtract(leaving, excluded[i].values);
      if (leaving.size() > 0) begin
        steps_t leaves = staying;
        leaves[start + i].values = leaving;
        left.push_back(leaves);
      end
      keep_common(staying[start + i].values, excluded[i].values);
      if (staying[start + i].values.size() == 0) return;
    end
  endfunction

  // The sequences of `shape` in which `excluded` occurs nowhere.
  local function void without_excluded(steps_t shape, steps_t excluded, ref steps_t left[$]);
    steps_t current[$];
    current.push_back(shape);
    for (int start = 0; start + excluded.size() <= shape.size(); start++) begin
      steps_t next[$];
      foreach (current[c]) without_occurrence(current[c], excluded, start, next);
      current = next;
    end
    foreach (current[c]) left.push_back(current[c]);
  endfunction

  // Removes from every counting transition bin of bounded sequences each
  // sequence that cannot be matched without matching an ignored or illegal
  // one (LRM 19.5.5, 19.5.6). What is kept is a sequence of steps of one
  // sample each, each a set of values.
  local function void remove_excluded_sequences();
    steps_t excluded[$];
    foreach (sequences[t, s])
      if (transition_bins[t].kind != COVERAGE_BINS && bounded(sequences[t][s]))
        shapes_of(sequences[t][s], 0, {}, excluded);
    if (excluded.size() == 0) return;
    foreach (transition_bins[t]) begin
      steps_t kept[$];
      if (transition_bins[t].kind != COVERAGE_BINS) continue;
      for (int s = 0; s < sequences[t].size(); s++) begin
        steps_t shapes[$];
        if (!bounded(sequences[t][s])) begin
          kept.push_back(sequences[t][s]);
          continue;
        end
        shapes_of(sequences[t][s], 0, {}, shapes);
        foreach (excluded[e]) begin
          steps_t left[$];
          foreach (shapes[k]) without_excluded(shapes[k], excluded[e], left);
          shapes = left;
        end
        foreach (shapes[k]) kept.push_back(shapes[k]);
      end
      sequences[t] = kept;
      attempts[t] = {};
      foreach (kept[s]) attempts[t].push_back({});
    end
  endfunction

  function void add_default_sequence_bin(int construct, string bin_name);
    default_sequence_present = 1;
    default_sequence_construct = construct;
    default_sequence_name = bin_name;
  endfunction

  // A bin per value of the coverpoint's enumeration type (LRM 19.5.3), named
  // by the value's name; handed in place of the bins the type's width gives.
  function void name_enumeration_value(T value, string value_name);
    enum_names[key_of(value)] = value_name;
  endfunction

  // Removes what is ignored or illegal from every bin that counts (LRM 19.5.5,
  // 19.5.6), after values were distributed; makes the bins the type gives where
  // the source wrote none that count (LRM 19.5.3); and numbers the bins that
  // count, which a cross reads.
  function void finish();
    bounded_pattern_t excluded[$];
    foreach (value_bins[i]) begin
      if (value_bins[i].kind == COVERAGE_IGNORE_BINS || value_bins[i].kind == COVERAGE_ILLEGAL_BINS)
        for (int j = 0; j < value_bins[i].values.size(); j++)
          excluded.push_back(value_bins[i].values[j]);
    end
    normalize(excluded);
    if (!declares_counting) add_automatic_bins();
    foreach (value_bins[i]) if (value_bins[i].kind == COVERAGE_BINS) subtract(value_bins[i].values, excluded);
    remove_excluded_sequences();
    if (option.detect_overlap) report_overlaps();
    counting = 0;
    foreach (value_bins[i]) begin
      if (value_bins[i].kind != COVERAGE_BINS) continue;
      value_bins[i].first_index = counting;
      counting += value_bins[i].per_value ? int'(size_of(value_bins[i].values)) : 1;
    end
    foreach (transition_bins[i]) begin
      if (transition_bins[i].kind != COVERAGE_BINS) continue;
      transition_bins[i].first_index = counting;
      counting++;
    end
  endfunction

  local function void add_automatic_bins();
    if (enum_names.size() > 0) begin
      foreach (enum_names[key]) begin
        value_bin_t bin;
        bin.name = $sformatf("auto[%s]", enum_names[key]);
        bin.kind = COVERAGE_BINS;
        bin.construct = -1;
        bin.gated = 1;
        bin.values.push_back(range_of(key, key));
        value_bins.push_back(bin);
      end
      return;
    end
    begin
      size_t values = size_t'(1) << $bits(T);
      size_t made = (option.auto_bin_max > 0 && size_t'(option.auto_bin_max) < values) ?
          size_t'(option.auto_bin_max) : values;
      size_t each = values / made;
      for (size_t b = 0; b < made; b++) begin
        value_bin_t bin;
        key_t lo = key_t'(b * each);
        key_t hi = (b == made - 1) ? '1 : key_t'((b + 1) * each - 1);
        bin.name = (lo == hi) ? $sformatf("auto[%s]", spell(lo)) :
            $sformatf("auto[%s:%s]", spell(lo), spell(hi));
        bin.kind = COVERAGE_BINS;
        bin.construct = -1;
        bin.gated = 1;
        bin.values.push_back(range_of(lo, hi));
        value_bins.push_back(bin);
      end
    end
  endfunction

  local function void report_overlaps();
    for (int a = 0; a < value_bins.size(); a++) begin
      if (value_bins[a].kind != COVERAGE_BINS) continue;
      for (int b = a + 1; b < value_bins.size(); b++) begin
        if (value_bins[b].kind != COVERAGE_BINS) continue;
        if (overlap(value_bins[a].values, value_bins[b].values))
          $warning("bins '%s' and '%s' of coverpoint '%s' cover a value in common", value_bins[a].name, value_bins[b].name, name);
      end
    end
  endfunction

  // Whether the `iff` of the construct numbered `construct` held at this sample
  // (LRM 19.5.1); it guards every bin the construct made.
  function void gate(int construct, bit open);
    foreach (value_bins[i]) if (value_bins[i].construct == construct) value_bins[i].gated = open;
    foreach (transition_bins[i])
      if (transition_bins[i].construct == construct) transition_bins[i].gated = open;
    if (default_sequence_present && default_sequence_construct == construct)
      default_sequence_gated = open;
  endfunction

  // Counts one sampled value (LRM 19.5).
  function void sample(T value);
    bit in_any = 0;
    key_t key;
    hits.delete();
    if (!collecting) return;
    if ($isunknown(value)) begin
      foreach (value_bins[i])
        if (value_bins[i].kind == COVERAGE_DEFAULT_BINS && !value_bins[i].per_value &&
            value_bins[i].gated) value_bins[i].count++;
      return;
    end
    key = key_of(value);
    foreach (value_bins[i]) begin
      if (value_bins[i].kind == COVERAGE_ILLEGAL_BINS && contains(value_bins[i].values, key)) begin
        $error("the value %s of coverpoint '%s' is in its illegal bin '%s'", spell(key), name, value_bins[i].name);
        return;
      end
    end
    foreach (value_bins[i]) begin
      if (value_bins[i].kind == COVERAGE_DEFAULT_BINS) continue;
      if (!contains(value_bins[i].values, key)) continue;
      in_any = 1;
      if (value_bins[i].kind != COVERAGE_BINS || !value_bins[i].gated) continue;
      if (value_bins[i].per_value) begin
        per_value_counts[i][key]++;
        hits.push_back(value_bins[i].first_index + int'(count_below(value_bins[i].values, key)));
      end else begin
        value_bins[i].count++;
        hits.push_back(value_bins[i].first_index);
      end
    end
    sample_transitions(key);
    if (!in_any) begin
      foreach (value_bins[i]) begin
        if (value_bins[i].kind != COVERAGE_DEFAULT_BINS || !value_bins[i].gated) continue;
        if (value_bins[i].per_value) per_value_counts[i][key]++;
        else value_bins[i].count++;
      end
    end
  endfunction

  // Advances every attempt at every sequence by one sampled value, starts a
  // new one, and counts each bin a sequence of which completed (at most once a
  // sample, LRM 19.5.2).
  local function void sample_transitions(key_t key);
    bit any_completed = 0;
    bit remains_pending = 0;
    foreach (transition_bins[t]) begin
      bit completed = 0;
      for (int s = 0; s < sequences[t].size(); s++) begin
        attempt_t next[$];
        bit alone;
        for (int a = 0; a < attempts[t][s].size(); a++)
          advance(sequences[t][s], attempts[t][s][a], key, next, completed);
        if (next.size() > 0) remains_pending = 1;
        // An attempt this value begins completes nothing with it, since one
        // value is no transition.
        advance(sequences[t][s], '{0, 0, 0}, key, next, alone);
        attempts[t][s] = next;
      end
      if (!completed || !transition_bins[t].gated || !collecting) continue;
      case (transition_bins[t].kind)
        COVERAGE_ILLEGAL_BINS:
          $error("a sequence of values of coverpoint '%s' is in its illegal bin '%s'", name, transition_bins[t].name);
        COVERAGE_BINS: begin
          transition_bins[t].count++;
          any_completed = 1;
          hits.push_back(transition_bins[t].first_index);
        end
        default: ;
      endcase
    end
    if (default_sequence_present && default_sequence_gated && has_sample && !any_completed && !remains_pending)
      default_sequence_count++;
    has_sample = 1;
  endfunction

  // Where one attempt can go on taking `key`: in its step, or in a later one
  // once every step before that has matched often enough. A goto repetition is
  // left only straight after a match, a nonconsecutive one at any later value
  // (LRM 19.5.2).
  local function void advance(input step_t steps[$], attempt_t at, key_t key,
                              ref attempt_t next[$], ref bit done);
    forever begin
      step_t now = steps[at.step];
      bit is_last = at.step == steps.size() - 1;
      bit more = at.matched < now.most;
      if (contains(now.values, key)) begin
        if (more) begin
          if (at.matched + 1 >= now.least && may_end_after(steps, at.step)) done = 1;
          if (at.matched + 1 < now.most || !is_last)
            keep(next, attempt_t'{at.step, at.matched + 1, 0});
        end
      end else if ((now.repetition == COVERAGE_GOTO && more) ||
                   (now.repetition == COVERAGE_NONCONSECUTIVE && (more || !is_last))) begin
        keep(next, attempt_t'{at.step, at.matched, 1});
      end
      if (is_last || at.matched < now.least) return;
      if (at.apart && now.repetition != COVERAGE_NONCONSECUTIVE) return;
      at = '{at.step + 1, 0, 0};
    end
  endfunction

  // Whether a sequence may end in its step `at`, every later one absent.
  local function bit may_end_after(input step_t steps[$], int at);
    for (int i = at + 1; i < steps.size(); i++) if (steps[i].least > 0) return 0;
    return 1;
  endfunction

  local function void keep(ref attempt_t next[$], input attempt_t at);
    foreach (next[i]) if (next[i] == at) return;
    next.push_back(at);
  endfunction

  virtual function int normal_bin_count();
    return counting;
  endfunction

  virtual function string normal_bin_name(int index);
    foreach (value_bins[i]) begin
      int width;
      if (value_bins[i].kind != COVERAGE_BINS) continue;
      width = value_bins[i].per_value ? int'(size_of(value_bins[i].values)) : 1;
      if (index < value_bins[i].first_index + width && index >= value_bins[i].first_index) begin
        if (!value_bins[i].per_value) return value_bins[i].name;
        return $sformatf("%s[%s]", value_bins[i].name,
                         spell(key_at(value_bins[i].values, index - value_bins[i].first_index)));
      end
    end
    foreach (transition_bins[i])
      if (transition_bins[i].kind == COVERAGE_BINS && transition_bins[i].first_index == index)
        return transition_bins[i].name;
    return "";
  endfunction

  virtual function void bins_of_construct(int construct, ref int indices[$]);
    foreach (value_bins[i]) begin
      int width;
      if (value_bins[i].kind != COVERAGE_BINS || value_bins[i].construct != construct)
        continue;
      width = value_bins[i].per_value ? int'(size_of(value_bins[i].values)) : 1;
      for (int w = 0; w < width; w++) indices.push_back(value_bins[i].first_index + w);
    end
    foreach (transition_bins[i])
      if (transition_bins[i].kind == COVERAGE_BINS && transition_bins[i].construct == construct)
        indices.push_back(transition_bins[i].first_index);
  endfunction

  // Opens a range list a cross's select expression intersects this
  // coverpoint's bins with (LRM 19.6.1), given as a bin's is.
  function void begin_selection();
    pending_name = "";
    pending_wildcard = 0;
    pending.delete();
  endfunction

  // The counting bins with a value in the range list just given.
  function coverage_bin_numbers selected_bins();
    coverage_bin_numbers indices;
    for (int index = 0; index < counting; index++) begin
      bounded_pattern_t own[$];
      values_of_bin(index, own);
      if (overlap(own, pending)) indices.push_back(index);
    end
    pending.delete();
    return indices;
  endfunction

  // The values of one counting bin, disjoint; a transition bin's are the
  // values its sequences end on (LRM 19.6.1).
  local function void values_of_bin(int index, ref bounded_pattern_t values[$]);
    foreach (value_bins[i]) begin
      int width;
      if (value_bins[i].kind != COVERAGE_BINS) continue;
      width = value_bins[i].per_value ? int'(size_of(value_bins[i].values)) : 1;
      if (index >= value_bins[i].first_index && index < value_bins[i].first_index + width) begin
        if (value_bins[i].per_value) begin
          key_t key = key_at(value_bins[i].values, index - value_bins[i].first_index);
          values.push_back(range_of(key, key));
        end else begin
          values = value_bins[i].values;
        end
        return;
      end
    end
    foreach (transition_bins[t]) begin
      if (transition_bins[t].kind != COVERAGE_BINS || transition_bins[t].first_index != index)
        continue;
      for (int s = 0; s < sequences[t].size(); s++)
        for (int at = sequences[t][s].size() - 1; at >= 0; at--) begin
          if (sequences[t][s][at].most > 0 && is_transition(sequences[t][s], at))
            for (int k = 0; k < sequences[t][s][at].values.size(); k++)
              values.push_back(sequences[t][s][at].values[k]);
          if (sequences[t][s][at].least > 0) break;
        end
      normalize(values);
      return;
    end
  endfunction

  // The values of one counting bin, in order, for a cross's `with` filter
  // evaluated over them (LRM 19.6.1.2).
  function values_t values_in_bin(int index);
    values_t listed;
    bounded_pattern_t own[$];
    key_t keys[$];
    values_of_bin(index, own);
    list_keys(own, keys);
    foreach (keys[k]) listed.push_back(value_of(keys[k]));
    return listed;
  endfunction

  virtual function longint bin_size(int index);
    bounded_pattern_t own[$];
    size_t size;
    values_of_bin(index, own);
    size = size_of(own);
    return size > size_t'(64'h7FFF_FFFF_FFFF_FFFF) ? -1 : longint'(size);
  endfunction

  // The counting bins holding a value, and how the value is spelled, for a
  // cross's set expression (LRM 19.6.1.4).
  function coverage_bin_numbers numbers_containing(T value);
    coverage_bin_numbers numbers;
    key_t key = key_of(value);
    for (int index = 0; index < counting; index++) begin
      bounded_pattern_t own[$];
      values_of_bin(index, own);
      if (contains(own, key)) numbers.push_back(index);
    end
    return numbers;
  endfunction

  function string text_of(T value);
    return spell(key_of(value));
  endfunction

  virtual function void parts(output int covered, output int total);
    covered = 0;
    total = 0;
    foreach (value_bins[i]) begin
      if (value_bins[i].kind != COVERAGE_BINS) continue;
      if (value_bins[i].per_value) begin
        total += int'(size_of(value_bins[i].values));
      end else if (value_bins[i].values.size() > 0) begin
        total++;
        if (value_bins[i].count >= option.at_least) covered++;
      end
    end
    foreach (per_value_counts[i, key])
      if (value_bins[i].kind == COVERAGE_BINS && value_bins[i].per_value &&
          per_value_counts[i][key] >= option.at_least)
        covered++;
    foreach (transition_bins[i]) begin
      if (transition_bins[i].kind != COVERAGE_BINS || sequences[i].size() == 0) continue;
      total++;
      if (transition_bins[i].count >= option.at_least) covered++;
    end
  endfunction

  virtual function void counts_by_name(ref longint counts[string]);
    foreach (value_bins[i]) begin
      if (value_bins[i].kind != COVERAGE_BINS) continue;
      if (value_bins[i].per_value) begin
        key_t keys[$];
        list_keys(value_bins[i].values, keys);
        foreach (keys[k]) begin
          string bin_name = $sformatf("%s[%s]", value_bins[i].name, spell(keys[k]));
          longint count = per_value_counts.exists(i) && per_value_counts[i].exists(keys[k]) ?
              per_value_counts[i][keys[k]] : 0;
          counts[bin_name] = counts.exists(bin_name) ? counts[bin_name] + count : count;
        end
      end else if (value_bins[i].values.size() > 0) begin
        counts[value_bins[i].name] = counts.exists(value_bins[i].name) ?
            counts[value_bins[i].name] + value_bins[i].count : value_bins[i].count;
      end
    end
    foreach (transition_bins[i]) begin
      if (transition_bins[i].kind != COVERAGE_BINS || sequences[i].size() == 0) continue;
      counts[transition_bins[i].name] = counts.exists(transition_bins[i].name) ?
          counts[transition_bins[i].name] + transition_bins[i].count : transition_bins[i].count;
    end
  endfunction
endclass

// A coverpoint of a real expression (LRM 19.5.1): its bins hold values and
// intervals, never transitions, and none are made for it automatically.
class real_coverpoint extends coverage_coverpoint;
  // A value or an interval; an end is in it unless that end is open.
  typedef struct {
    real lo;
    real hi;
    bit hi_open;
    string label;
  } interval_t;

  typedef struct {
    string name;
    coverage_bin_kind kind;
    int construct;
    bit gated;
    interval_t parts[$];
    longint count;
  } real_bin_t;

  local real_bin_t real_bins[$];
  local string pending_name;
  local int pending_construct;
  local coverage_bin_kind pending_kind;
  local coverage_bin_array pending_array;
  local int pending_count;
  local interval_t pending[$];
  local int counting;

  function new(covergroup_instance group, string name, int position);
    super.new(group, name, position);
  endfunction

  static function string spell(real value);
    if (value == $floor(value) && value < 1.0e15 && value > -1.0e15) return $sformatf("%0.1f", value);
    return $sformatf("%0g", value);
  endfunction

  local function real interval_size();
    covergroup_type group_type = coverage_registry::type_at(type_id);
    return group_type.coverpoint_type_options[position].real_interval;
  endfunction

  // The bins being given: their name, what they count toward, how many bins
  // the construct makes -- one per value and interval for `b[]` -- and how
  // many it gives; and the number of the construct giving them, by its place
  // among the coverpoint's constructs in the source.
  function void begin_bins(int construct, string bin_name, coverage_bin_kind kind,
                           coverage_bin_array array_kind, int count);
    pending_construct = construct;
    pending_name = bin_name;
    pending_kind = kind;
    pending_array = array_kind;
    pending_count = count;
  endfunction

  // An element of the range list being given: a single value, or a range,
  // which is divided into intervals of `real_interval` unless an end of it is
  // given as `$` (LRM 19.5.1).
  function void add_value(real value);
    pending.push_back('{value, value, 0, spell(value)});
  endfunction

  function void add_range(real lo, real hi);
    real size = interval_size();
    if (lo > hi) return;
    if (size <= 0.0 || hi - lo <= size) begin
      pending.push_back('{lo, hi, 0, $sformatf("%s:%s]", spell(lo), spell(hi))});
      return;
    end
    for (real at = lo; at < hi; at += size) begin
      if (at + size >= hi) pending.push_back('{at, hi, 0, $sformatf("%s:%s]", spell(at), spell(hi))});
      else pending.push_back('{at, at + size, 1, $sformatf("%s:%s)", spell(at), spell(at + size))});
    end
  endfunction

  function void add_range_from_least(real hi);
    pending.push_back('{-infinity(), hi, 0, $sformatf("$:%s]", spell(hi))});
  endfunction

  function void add_range_to_greatest(real lo);
    pending.push_back('{lo, infinity(), 0, $sformatf("%s:$]", spell(lo))});
  endfunction

  function void add_every_value();
    pending.push_back('{-infinity(), infinity(), 0, "$:$]"});
  endfunction

  local static function real infinity();
    return $bitstoreal(64'h7FF0_0000_0000_0000);
  endfunction

  // The bins the pending range list makes (LRM 19.5.1): one, one per value
  // and interval with identical intervals merged, or a fixed number sharing
  // the items in order.
  function void end_bins();
    if (pending_array == COVERAGE_BIN_PER_VALUE && pending_kind == COVERAGE_BINS) begin
      string seen[string];
      foreach (pending[i]) begin
        real_bin_t bin;
        bin.name = (pending[i].lo == pending[i].hi) ? $sformatf("%s[%s]", pending_name, pending[i].label) :
            $sformatf("%s[%s", pending_name, pending[i].label);
        if (seen.exists(bin.name)) continue;
        seen[bin.name] = "";
        bin.kind = pending_kind;
        bin.construct = pending_construct;
        bin.gated = 1;
        bin.parts.push_back(pending[i]);
        real_bins.push_back(bin);
      end
    end else if (pending_array == COVERAGE_FIXED_BINS && pending_kind == COVERAGE_BINS) begin
      int each = pending.size() / pending_count;
      if (each == 0) each = 1;
      for (int b = 0; b < pending_count; b++) begin
        real_bin_t bin;
        int first = b * each;
        int last = (b == pending_count - 1) ? pending.size() : first + each;
        if (last > pending.size()) last = pending.size();
        bin.name = $sformatf("%s[%0d]", pending_name, b);
        bin.kind = pending_kind;
        bin.construct = pending_construct;
        bin.gated = 1;
        for (int i = first; i < last; i++) bin.parts.push_back(pending[i]);
        real_bins.push_back(bin);
      end
    end else begin
      real_bin_t bin;
      bin.name = pending_name;
      bin.kind = pending_kind;
      bin.construct = pending_construct;
      bin.gated = 1;
      bin.parts = pending;
      real_bins.push_back(bin);
    end
    pending.delete();
  endfunction

  // A default bin of a real coverpoint is never an array of bins (LRM
  // 19.5.1), which the front end enforces.
  function void add_default_bin(int construct, string bin_name, bit per_value);
    real_bin_t bin;
    bin.name = bin_name;
    bin.kind = COVERAGE_DEFAULT_BINS;
    bin.construct = construct;
    bin.gated = 1;
    real_bins.push_back(bin);
  endfunction

  function void finish();
    counting = 0;
    foreach (real_bins[i]) if (real_bins[i].kind == COVERAGE_BINS) counting++;
  endfunction

  // Whether the `iff` of the construct numbered `construct` held at this sample
  // (LRM 19.5.1); it guards every bin the construct made.
  function void gate(int construct, bit open);
    foreach (real_bins[i]) if (real_bins[i].construct == construct) real_bins[i].gated = open;
  endfunction

  local static function bit holds(input interval_t parts[$], real value);
    foreach (parts[i])
      if (value >= parts[i].lo && (parts[i].hi_open ? value < parts[i].hi : value <= parts[i].hi))
        return 1;
    return 0;
  endfunction

  local function bit excluded(real value);
    foreach (real_bins[i])
      if ((real_bins[i].kind == COVERAGE_IGNORE_BINS || real_bins[i].kind == COVERAGE_ILLEGAL_BINS) &&
          holds(real_bins[i].parts, value))
        return 1;
    return 0;
  endfunction

  function void sample(real value);
    bit in_any = 0;
    int index = 0;
    hits.delete();
    if (!collecting) return;
    foreach (real_bins[i]) begin
      if (real_bins[i].kind == COVERAGE_ILLEGAL_BINS && holds(real_bins[i].parts, value)) begin
        $error("the value %s of coverpoint '%s' is in its illegal bin '%s'", spell(value), name, real_bins[i].name);
        return;
      end
    end
    foreach (real_bins[i]) begin
      if (real_bins[i].kind == COVERAGE_DEFAULT_BINS) continue;
      if (holds(real_bins[i].parts, value)) begin
        in_any = 1;
        if (real_bins[i].kind == COVERAGE_BINS && real_bins[i].gated && !excluded(value)) begin
          real_bins[i].count++;
          hits.push_back(index);
        end
      end
      if (real_bins[i].kind == COVERAGE_BINS) index++;
    end
    if (!in_any)
      foreach (real_bins[i])
        if (real_bins[i].kind == COVERAGE_DEFAULT_BINS && real_bins[i].gated) real_bins[i].count++;
  endfunction

  virtual function int normal_bin_count();
    return counting;
  endfunction

  virtual function string normal_bin_name(int index);
    int at = 0;
    foreach (real_bins[i]) begin
      if (real_bins[i].kind != COVERAGE_BINS) continue;
      if (at == index) return real_bins[i].name;
      at++;
    end
    return "";
  endfunction

  virtual function void bins_of_construct(int construct, ref int indices[$]);
    int at = 0;
    foreach (real_bins[i]) begin
      if (real_bins[i].kind != COVERAGE_BINS) continue;
      if (real_bins[i].construct == construct) indices.push_back(at);
      at++;
    end
  endfunction

  // Opens a range list a cross's select expression intersects this
  // coverpoint's bins with (LRM 19.6.1), given as a bin's is.
  function void begin_selection();
    pending.delete();
  endfunction

  // The counting bins with a value in the range list just given.
  function coverage_bin_numbers selected_bins();
    coverage_bin_numbers indices;
    int at = 0;
    foreach (real_bins[i]) begin
      bit meets = 0;
      if (real_bins[i].kind != COVERAGE_BINS) continue;
      for (int p = 0; p < real_bins[i].parts.size(); p++) foreach (pending[q])
        if (real_bins[i].parts[p].lo <= pending[q].hi && pending[q].lo <= real_bins[i].parts[p].hi) meets = 1;
      if (meets) indices.push_back(at);
      at++;
    end
    pending.delete();
    return indices;
  endfunction

  // A bin holds as many values as it lists single values, and more than can
  // be counted where it holds an interval.
  virtual function longint bin_size(int index);
    int at = 0;
    foreach (real_bins[i]) begin
      longint size = 0;
      if (real_bins[i].kind != COVERAGE_BINS) continue;
      if (at++ != index) continue;
      for (int p = 0; p < real_bins[i].parts.size(); p++) begin
        if (real_bins[i].parts[p].lo != real_bins[i].parts[p].hi) return -1;
        size++;
      end
      return size;
    end
    return 0;
  endfunction

  function coverage_bin_numbers numbers_containing(real value);
    coverage_bin_numbers numbers;
    int at = 0;
    foreach (real_bins[i]) begin
      if (real_bins[i].kind != COVERAGE_BINS) continue;
      if (holds(real_bins[i].parts, value)) numbers.push_back(at);
      at++;
    end
    return numbers;
  endfunction

  function string text_of(real value);
    return spell(value);
  endfunction

  virtual function void parts(output int covered, output int total);
    covered = 0;
    total = 0;
    foreach (real_bins[i]) begin
      if (real_bins[i].kind != COVERAGE_BINS || real_bins[i].parts.size() == 0) continue;
      total++;
      if (real_bins[i].count >= option.at_least) covered++;
    end
  endfunction

  virtual function void counts_by_name(ref longint counts[string]);
    foreach (real_bins[i]) begin
      if (real_bins[i].kind != COVERAGE_BINS || real_bins[i].parts.size() == 0) continue;
      counts[real_bins[i].name] = counts.exists(real_bins[i].name) ?
          counts[real_bins[i].name] + real_bins[i].count : real_bins[i].count;
    end
  endfunction
endclass

// A set of bin tuples of a cross (LRM 19.6.1), each tuple numbered by the
// cross.
class coverage_selection;
  bit tuples[longint];

  function coverage_selection both(coverage_selection other);
    coverage_selection made = new;
    foreach (tuples[t]) if (other.tuples.exists(t)) made.tuples[t] = 1;
    return made;
  endfunction

  function coverage_selection either(coverage_selection other);
    coverage_selection made = new;
    made.tuples = tuples;
    foreach (other.tuples[t]) made.tuples[t] = 1;
    return made;
  endfunction
endclass

// A cross of coverpoints (LRM 19.6): its bins are the tuples of the crossed
// coverpoints' counting bins, the user's bins each a set of them, and the
// tuples no user bin holds, unless the option says otherwise.
class coverage_cross extends coverage_item;
  typedef struct {
    string name;
    coverage_bin_kind kind;
    bit gated;
    coverage_selection selection;
    longint count;
  } user_bin_t;

  cross_option option;
  local coverage_coverpoint dimensions[$];
  local user_bin_t user_bins[$];
  local bit held_by_user_bin[longint];
  local longint automatic_counts[longint];
  local longint product;
  local int retained;
  local longint satisfied[longint];
  local longint offered[longint];
  local bit listed[longint][string];
  local coverage_bin_numbers pending_components[$];
  local string pending_text;
  local coverage_selection filtering;

  function new(covergroup_instance group, string name, int position);
    super.new(group, name, position);
    option.weight = 1;
    option.goal = 100;
    option.comment = "";
    option.at_least = group.option.at_least;
    option.cross_num_print_missing = group.option.cross_num_print_missing;
    option.cross_retain_auto_bins = group.option.cross_retain_auto_bins;
  endfunction

  virtual function int weight();
    return option.weight;
  endfunction

  virtual function int goal();
    return option.goal;
  endfunction

  virtual function int at_least();
    return option.at_least;
  endfunction

  // A crossed coverpoint, in the order the cross lists them; every one is
  // given before any bin is.
  function void cross_coverpoint(coverage_coverpoint crossed);
    dimensions.push_back(crossed);
    product = 1;
    foreach (dimensions[d]) product *= dimensions[d].normal_bin_count();
  endfunction

  function int component(longint tuple, int dimension);
    for (int d = dimensions.size() - 1; d > dimension; d--)
      tuple /= dimensions[d].normal_bin_count();
    return int'(tuple % dimensions[dimension].normal_bin_count());
  endfunction

  // Every tuple whose component in one dimension is one of `numbers` (a
  // select condition, LRM 19.6.1).
  function coverage_selection select_numbers(int dimension, coverage_bin_numbers numbers);
    coverage_selection made = new;
    bit wanted[int];
    foreach (numbers[i]) wanted[numbers[i]] = 1;
    for (longint tuple = 0; tuple < product; tuple++)
      if (wanted.exists(component(tuple, dimension))) made.tuples[tuple] = 1;
    return made;
  endfunction

  // Every tuple `selected` does not hold (`!`, LRM 19.6.1).
  function coverage_selection select_outside(coverage_selection selected);
    coverage_selection made = new;
    for (longint tuple = 0; tuple < product; tuple++)
      if (!selected.tuples.exists(tuple)) made.tuples[tuple] = 1;
    return made;
  endfunction

  // The numbers in both lists.
  static function coverage_bin_numbers both_numbers(coverage_bin_numbers first,
                                                    coverage_bin_numbers second);
    coverage_bin_numbers common;
    bit listed[int];
    foreach (second[i]) listed[second[i]] = 1;
    foreach (first[i]) if (listed.exists(first[i])) common.push_back(first[i]);
    return common;
  endfunction

  // Every tuple (the cross named as a select expression, LRM 19.6.1.2).
  function coverage_selection select_all();
    coverage_selection made = new;
    for (longint tuple = 0; tuple < product; tuple++) made.tuples[tuple] = 1;
    return made;
  endfunction

  // A select expression's `with` filter or a set expression (LRM 19.6.1.2,
  // 19.6.1.4) keeps, of the tuples `candidates` holds, those with at least
  // `least` value tuples satisfying it, or with every one where `least` is
  // negative (`matches $`).
  function void begin_filter(coverage_selection candidates);
    filtering = candidates;
    satisfied.delete();
    offered.delete();
    listed.delete();
    pending_components.delete();
    pending_text = "";
  endfunction

  function coverage_tuples candidate_tuples();
    coverage_tuples tuples;
    foreach (filtering.tuples[t]) tuples.push_back(t);
    return tuples;
  endfunction

  // One value tuple of a candidate, and whether it satisfies a `with` filter.
  function void offer(longint tuple, bit holds);
    offered[tuple] = offered.exists(tuple) ? offered[tuple] + 1 : 1;
    if (holds) satisfied[tuple] = satisfied.exists(tuple) ? satisfied[tuple] + 1 : 1;
  endfunction

  // One component of a value tuple a set expression lists: the bins of its
  // dimension holding it, and how it is spelled, so that a value tuple listed
  // twice counts once.
  function void value_component(coverage_bin_numbers numbers, string text);
    pending_components.push_back(numbers);
    pending_text = {pending_text, text, ","};
  endfunction

  // The value tuple whose components were just given, counted toward every
  // candidate tuple whose bins hold it.
  function void end_value_tuple();
    longint tuples[$];
    tuples.push_back(0);
    foreach (pending_components[d]) begin
      longint grown[$];
      foreach (tuples[t])
        for (int n = 0; n < pending_components[d].size(); n++)
          grown.push_back(tuples[t] * dimensions[d].normal_bin_count() + pending_components[d][n]);
      tuples = grown;
    end
    foreach (tuples[t]) begin
      if (!filtering.tuples.exists(tuples[t])) continue;
      if (listed.exists(tuples[t]) && listed[tuples[t]].exists(pending_text)) continue;
      listed[tuples[t]][pending_text] = 1;
      satisfied[tuples[t]] = satisfied.exists(tuples[t]) ? satisfied[tuples[t]] + 1 : 1;
    end
    pending_components.delete();
    pending_text = "";
  endfunction

  // How many value tuples a tuple's bins hold, or -1 where one of them holds
  // more than can be counted.
  local function longint value_tuple_count(longint tuple);
    longint count = 1;
    foreach (dimensions[d]) begin
      longint size = dimensions[d].bin_size(component(tuple, d));
      if (size < 0) return -1;
      count *= size;
    end
    return count;
  endfunction

  function coverage_selection end_filter(longint least);
    coverage_selection made = new;
    foreach (satisfied[t]) begin
      longint needed = least >= 0 ? least : offered.exists(t) ? offered[t] : value_tuple_count(t);
      if (needed >= 0 && satisfied[t] >= needed) made.tuples[t] = 1;
    end
    return made;
  endfunction

  function void add_bin(string bin_name, coverage_bin_kind kind, coverage_selection selection);
    user_bin_t bin;
    bin.name = bin_name;
    bin.kind = kind;
    bin.gated = 1;
    bin.selection = selection;
    user_bins.push_back(bin);
  endfunction

  function void finish();
    held_by_user_bin.delete();
    foreach (user_bins[b]) begin
      coverage_selection selection = user_bins[b].selection;
      foreach (selection.tuples[t]) held_by_user_bin[t] = 1;
    end
    retained = 0;
    if (option.cross_retain_auto_bins || user_bins.size() == 0)
      retained = int'(product - held_by_user_bin.size());
  endfunction

  // Whether the `iff` of the construct numbered `construct` held at this sample
  // (LRM 19.6.1). Each construct of a cross makes one bin, in the order the
  // source declares them, so the number is the bin's place.
  function void gate(int construct, bit open);
    user_bins[construct].gated = open;
  endfunction

  local function bit retains(longint tuple);
    return (option.cross_retain_auto_bins || user_bins.size() == 0) &&
        !held_by_user_bin.exists(tuple);
  endfunction

  // Counts the tuples the crossed coverpoints' last samples make (LRM 19.6).
  function void sample();
    longint tuples[$];
    if (!collecting) return;
    tuples.push_back(0);
    foreach (dimensions[d]) begin
      longint grown[$];
      foreach (tuples[t])
        for (int h = 0; h < dimensions[d].hits.size(); h++)
          grown.push_back(tuples[t] * dimensions[d].normal_bin_count() + dimensions[d].hits[h]);
      tuples = grown;
    end
    foreach (tuples[t]) begin
      bit illegal = 0;
      bit ignored = 0;
      foreach (user_bins[b]) begin
        if (!user_bins[b].selection.tuples.exists(tuples[t])) continue;
        if (user_bins[b].kind == COVERAGE_ILLEGAL_BINS) illegal = 1;
        if (user_bins[b].kind == COVERAGE_IGNORE_BINS) ignored = 1;
      end
      if (illegal) begin
        $error("a combination of values crossed by '%s' is in its illegal bins", name);
        continue;
      end
      if (ignored) continue;
      foreach (user_bins[b])
        if (user_bins[b].kind == COVERAGE_BINS && user_bins[b].gated &&
            user_bins[b].selection.tuples.exists(tuples[t]))
          user_bins[b].count++;
      if (retains(tuples[t]))
        automatic_counts[tuples[t]] = automatic_counts.exists(tuples[t]) ?
            automatic_counts[tuples[t]] + 1 : 1;
    end
  endfunction

  local function string tuple_name(longint tuple);
    string spelled = "<";
    foreach (dimensions[d]) begin
      if (d > 0) spelled = {spelled, ","};
      spelled = {spelled, dimensions[d].normal_bin_name(component(tuple, d))};
    end
    return {spelled, ">"};
  endfunction

  // Coverage over the retained tuples and the user's counting bins (LRM
  // 19.11.2).
  virtual function void parts(output int covered, output int total);
    covered = 0;
    total = retained;
    foreach (automatic_counts[t]) if (automatic_counts[t] >= option.at_least) covered++;
    foreach (user_bins[b]) begin
      if (user_bins[b].kind != COVERAGE_BINS) continue;
      total++;
      if (user_bins[b].count >= option.at_least) covered++;
    end
  endfunction

  virtual function void counts_by_name(ref longint counts[string]);
    for (longint tuple = 0; tuple < product; tuple++) begin
      string bin_name;
      longint count;
      if (!retains(tuple)) continue;
      bin_name = tuple_name(tuple);
      count = automatic_counts.exists(tuple) ? automatic_counts[tuple] : 0;
      counts[bin_name] = counts.exists(bin_name) ? counts[bin_name] + count : count;
    end
    foreach (user_bins[b]) begin
      if (user_bins[b].kind != COVERAGE_BINS) continue;
      counts[user_bins[b].name] = counts.exists(user_bins[b].name) ?
          counts[user_bins[b].name] + user_bins[b].count : user_bins[b].count;
    end
  endfunction

  virtual function bit is_cross();
    return 1;
  endfunction

  virtual function void write_database(int fd);
    longint counts[string];
    counts_by_name(counts);
    $fdisplay(fd, "        <cross name=\"%s\" key=\"0\">", coverage_registry::escaped(name));
    $fdisplay(fd, "          <options weight=\"%0d\" goal=\"%0d\" at_least=\"%0d\"/>",
              weight(), goal(), at_least());
    foreach (dimensions[d])
      $fdisplay(fd, "          <crossExpr>%s</crossExpr>",
                coverage_registry::escaped(dimensions[d].name));
    foreach (counts[b]) begin
      $fdisplay(fd, "          <crossBin name=\"%s\" key=\"0\">", coverage_registry::escaped(b));
      $fdisplay(fd, "            <index>-1</index>");
      $fdisplay(fd, "            <contents coverageCount=\"%0d\"/>", counts[b]);
      $fdisplay(fd, "          </crossBin>");
    end
    $fdisplay(fd, "        </cross>");
  endfunction
endclass

// One instance of a covergroup (LRM 19.3): its options, its coverpoints and
// crosses, and whether it collects. What it counted is kept by its type after
// the object holding it ends.
class covergroup_instance;
  covergroup_option option;
  covergroup_type_id type_id;
  // Its coverpoints and crosses that count toward it, by their places among
  // every item of the covergroup's lineage.
  coverage_item items[int];
  bit collecting = 1;
  // Told where a block the instance is sampled at begins or ends, for a
  // covergroup a class embeds (LRM 19.3).
  event block_event;
  local bit strobe_pending;

  function new(covergroup_type_id type_id, string name);
    this.type_id = type_id;
    option.name = name;
    option.weight = 1;
    option.goal = 100;
    option.comment = "";
    option.at_least = 1;
    option.auto_bin_max = 64;
    option.cross_num_print_missing = 0;
    option.cross_retain_auto_bins = 1;
    option.detect_overlap = 0;
    option.per_instance = 0;
    option.get_inst_coverage = 0;
  endfunction

  function void add(int position, coverage_item item);
    items[position] = item;
  endfunction

  function void set_inst_name(string name);
    option.name = name;
  endfunction

  function void start();
    collecting = 1;
  endfunction

  function void stop();
    collecting = 0;
  endfunction

  // The weighted average of the coverage of its coverpoints and crosses (LRM
  // 19.11), counting bins in `covered` and `total`.
  function real coverage(output int covered, output int total);
    real weighted = 0.0;
    longint weights = 0;
    covered = 0;
    total = 0;
    foreach (items[i]) begin
      int item_covered;
      int item_total;
      items[i].parts(item_covered, item_total);
      covered += item_covered;
      total += item_total;
      if (item_total == 0 || items[i].weight() == 0) continue;
      weighted += items[i].weight() * 100.0 * item_covered / item_total;
      weights += items[i].weight();
    end
    if (weights == 0) begin
      covered = 0;
      total = 0;
      return option.weight == 0 ? 100.0 : 0.0;
    end
    return weighted / weights;
  endfunction

  // `get_inst_coverage` (LRM 19.8): this instance's coverage, or the type's
  // where the type merges instances and this one does not track its own
  // (Table 19-1).
  function real get_inst_coverage(ref int covered, ref int total);
    covergroup_type group_type = coverage_registry::type_at(type_id);
    if (group_type.type_option.merge_instances && !option.get_inst_coverage)
      return group_type.get_coverage(covered, total);
    return coverage(covered, total);
  endfunction

  function real inst_coverage();
    int covered;
    int total;
    return get_inst_coverage(covered, total);
  endfunction

  // Whether the instance is sampled once a time slot, in its Postponed
  // region, however often its event occurs there (LRM 19.7, `strobe`).
  function bit strobed();
    covergroup_type group_type = coverage_registry::type_at(type_id);
    return group_type.type_option.strobe;
  endfunction

  // Whether the event is the first of its time slot, which places the slot's
  // sample; the sample, once taken, lets the next slot's first event place
  // another.
  function bit claim_strobe();
    if (strobe_pending) return 0;
    strobe_pending = 1;
    return 1;
  endfunction

  function void strobe_taken();
    strobe_pending = 0;
  endfunction

  // This instance in the coverage database (LRM 19.9), its coverpoints before
  // its crosses as the interchange format orders them.
  function void write_database(int fd);
    covergroup_type group_type = coverage_registry::type_at(type_id);
    $fdisplay(fd, "      <cgInstance name=\"%s\" key=\"0\">", coverage_registry::escaped(option.name));
    $fwrite(fd, "        <options weight=\"%0d\" goal=\"%0d\" at_least=\"%0d\"",
            option.weight, option.goal, option.at_least);
    $fdisplay(fd, " per_instance=\"%s\" merge_instances=\"%s\"/>",
              coverage_registry::boolean(option.per_instance),
              coverage_registry::boolean(group_type.type_option.merge_instances));
    $fdisplay(fd, "        <cgId cgName=\"%s\" moduleName=\"%s\">",
              coverage_registry::escaped(group_type.name), coverage_registry::escaped(group_type.name));
    $fdisplay(fd, "          <cginstSourceId file=\"1\" line=\"1\" inlineCount=\"1\"/>");
    $fdisplay(fd, "          <cgSourceId file=\"1\" line=\"1\" inlineCount=\"1\"/>");
    $fdisplay(fd, "        </cgId>");
    foreach (items[i]) if (!items[i].is_cross()) items[i].write_database(fd);
    foreach (items[i]) if (items[i].is_cross()) items[i].write_database(fd);
    $fdisplay(fd, "      </cgInstance>");
  endfunction
endclass

// A covergroup type (LRM 19.11.3): its type options and every instance ever
// made of it, from which its cumulative coverage is computed.
class covergroup_type;
  string name;
  covergroup_type_id id;
  covergroup_type_option type_option;
  // The type options of each coverpoint and cross of the lineage and, for each
  // that counts toward the type, the name it is reported by, all by its place
  // among every item of the covergroup's lineage.
  coverpoint_type_option coverpoint_type_options[int];
  cross_type_option cross_type_options[int];
  string counted_item_names[int];
  covergroup_instance instances[$];
  // Counts read back from a database (LRM 19.9), by item and bin name.
  longint loaded[string][string];
  // Whether a covergroup of the run is of this type, rather than a database
  // read back alone having named it.
  bit declared;

  function new(string name, covergroup_type_id id);
    this.name = name;
    this.id = id;
    type_option.weight = 1;
    type_option.goal = 100;
    type_option.comment = "";
    type_option.strobe = 0;
    type_option.merge_instances = 0;
    type_option.distribute_first = 0;
    type_option.real_interval = 1.0;
  endfunction

  // An item of the lineage at `position`, which counts toward the type unless
  // an extension declares it replaced (LRM 19.4.1); a replaced one keeps its
  // options, which its bins are built by.
  function void declare_coverpoint(int position, string name);
    counted_item_names[position] = name;
    coverpoint_type_options[position].weight = 1;
    coverpoint_type_options[position].goal = 100;
    coverpoint_type_options[position].comment = "";
    coverpoint_type_options[position].real_interval = type_option.real_interval;
  endfunction

  function void declare_cross(int position, string name);
    counted_item_names[position] = name;
    cross_type_options[position].weight = 1;
    cross_type_options[position].goal = 100;
    cross_type_options[position].comment = "";
  endfunction

  // The item at `position`, of a covergroup the type extends, is replaced by
  // one of the type's own and no longer counts toward the type (LRM 19.4.1).
  function void declare_replaced(int position);
    counted_item_names.delete(position);
  endfunction

  // Whether the item at `position` counts toward the type.
  function bit counts(int position);
    return counted_item_names.exists(position);
  endfunction

  // The type weight of the item at `position` (LRM 19.7.1).
  local function int item_weight(int position);
    if (coverpoint_type_options.exists(position)) return coverpoint_type_options[position].weight;
    if (cross_type_options.exists(position)) return cross_type_options[position].weight;
    return 1;
  endfunction

  // The place of the counting item named `name`, which is how what a database
  // read back meets the items of this run (LRM 19.9); -1 where no item of the
  // type has that name.
  local function int place_named(string name);
    foreach (counted_item_names[k]) if (counted_item_names[k] == name) return k;
    return -1;
  endfunction

  function covergroup_instance make_instance();
    covergroup_instance made = new(id, $sformatf("%s_%0d", name, instances.size() + 1));
    instances.push_back(made);
    coverage_registry::instance_made();
    return made;
  endfunction

  // One item's coverage over every instance: the union of its bins by name,
  // a bin covered where its counts sum to the largest `at_least` of them
  // (merging), or the instances' coverages weighted by the item's own weight
  // in each (LRM 19.11.3).
  function real get_item_coverage(int position, ref int covered, ref int total);
    covered = 0;
    total = 0;
    if (type_option.merge_instances) begin
      longint counts[string];
      int least = 1;
      foreach (instances[i]) begin
        coverage_item found;
        if (!instances[i].items.exists(position)) continue;
        found = instances[i].items[position];
        found.counts_by_name(counts);
        if (found.at_least() > least) least = found.at_least();
      end
      if (counted_item_names.exists(position) && loaded.exists(counted_item_names[position])) begin
        longint read_back[string] = loaded[counted_item_names[position]];
        foreach (read_back[b]) counts[b] = counts.exists(b) ? counts[b] + read_back[b] : read_back[b];
      end
      foreach (counts[b]) begin
        total++;
        if (counts[b] >= least) covered++;
      end
      return coverage_item::ratio(covered, total, 1);
    end
    begin
      real weighted = 0.0;
      longint weights = 0;
      foreach (instances[i]) begin
        coverage_item found;
        int item_covered;
        int item_total;
        if (!instances[i].items.exists(position)) continue;
        found = instances[i].items[position];
        found.parts(item_covered, item_total);
        covered += item_covered;
        total += item_total;
        if (item_total == 0 || found.weight() == 0) continue;
        weighted += found.weight() * 100.0 * item_covered / item_total;
        weights += found.weight();
      end
      if (weights == 0) return 0.0;
      return weighted / weights;
    end
  endfunction

  // The coverage of an item a database read back that no item of this run is,
  // its bins merged by name (LRM 19.9, 19.11.3).
  local function real loaded_item_coverage(string item, ref int covered, ref int total);
    longint read_back[string] = loaded[item];
    covered = 0;
    total = 0;
    foreach (read_back[b]) begin
      total++;
      if (read_back[b] >= 1) covered++;
    end
    return coverage_item::ratio(covered, total, 1);
  endfunction

  // `get_coverage` (LRM 19.8, 19.11.3).
  function real get_coverage(ref int covered, ref int total);
    covered = 0;
    total = 0;
    if (type_option.merge_instances) begin
      real weighted = 0.0;
      longint weights = 0;
      foreach (counted_item_names[k]) begin
        int item_covered;
        int item_total;
        int weight = item_weight(k);
        real value = get_item_coverage(k, item_covered, item_total);
        covered += item_covered;
        total += item_total;
        if (item_total == 0 || weight == 0) continue;
        weighted += weight * value;
        weights += weight;
      end
      foreach (loaded[item]) begin
        int item_covered;
        int item_total;
        real value;
        if (place_named(item) >= 0) continue;
        value = loaded_item_coverage(item, item_covered, item_total);
        covered += item_covered;
        total += item_total;
        if (item_total == 0) continue;
        weighted += value;
        weights++;
      end
      if (weights == 0) begin
        covered = 0;
        total = 0;
        return type_option.weight == 0 ? 100.0 : 0.0;
      end
      return weighted / weights;
    end
    begin
      real weighted = 0.0;
      longint weights = 0;
      foreach (instances[i]) begin
        int inst_covered;
        int inst_total;
        real value = instances[i].coverage(inst_covered, inst_total);
        covered += inst_covered;
        total += inst_total;
        if (inst_total == 0 || instances[i].option.weight == 0) continue;
        weighted += instances[i].option.weight * value;
        weights += instances[i].option.weight;
      end
      if (loaded.size() > 0) begin
        int loaded_covered;
        int loaded_total;
        real value = loaded_coverage(loaded_covered, loaded_total);
        covered += loaded_covered;
        total += loaded_total;
        if (loaded_total > 0) begin
          weighted += value;
          weights++;
        end
      end
      if (weights == 0) begin
        covered = 0;
        total = 0;
        return type_option.weight == 0 ? 100.0 : 0.0;
      end
      return weighted / weights;
    end
  endfunction

  function real coverage();
    int covered;
    int total;
    return get_coverage(covered, total);
  endfunction

  // `get_coverage` of one coverpoint or cross over every instance.
  function real item_coverage(int position);
    int covered;
    int total;
    return get_item_coverage(position, covered, total);
  endfunction

  // What was read back from a database, as one instance of weight 1 whose
  // items weigh what this type gives them: a bin is covered where any run
  // that wrote it hit it.
  local function real loaded_coverage(ref int covered, ref int total);
    real weighted = 0.0;
    longint weights = 0;
    covered = 0;
    total = 0;
    foreach (loaded[item]) begin
      int item_covered = 0;
      int item_total = 0;
      int place = place_named(item);
      int weight = place >= 0 ? item_weight(place) : 1;
      longint read_back[string] = loaded[item];
      foreach (read_back[b]) begin
        item_total++;
        if (read_back[b] > 0) item_covered++;
      end
      covered += item_covered;
      total += item_total;
      if (item_total == 0 || weight == 0) continue;
      weighted += weight * 100.0 * item_covered / item_total;
      weights += weight;
    end
    if (weights == 0) return 0.0;
    return weighted / weights;
  endfunction

  // Counts read back for one bin, added to what earlier loads read.
  function void load(string item, string bin_name, longint count);
    loaded[item][bin_name] = loaded.exists(item) && loaded[item].exists(bin_name) ?
        loaded[item][bin_name] + count : count;
  endfunction

  // This type in the coverage database (LRM 19.9): every instance made of it,
  // and what was read back as one more.
  function void write_database(int fd, int instance_id);
    $fdisplay(fd, "  <instanceCoverages name=\"%s\" key=\"0\" instanceId=\"%0d\">",
              coverage_registry::escaped(name), instance_id);
    $fdisplay(fd, "    <id file=\"1\" line=\"1\" inlineCount=\"1\"/>");
    $fdisplay(fd, "    <covergroupCoverage>");
    foreach (instances[i]) instances[i].write_database(fd);
    if (loaded.size() > 0) begin
      $fdisplay(fd, "      <cgInstance name=\"%s\" key=\"0\">",
                coverage_registry::escaped({name, "_loaded"}));
      $fdisplay(fd, "        <options/>");
      $fdisplay(fd, "        <cgId cgName=\"%s\" moduleName=\"%s\">",
                coverage_registry::escaped(name), coverage_registry::escaped(name));
      $fdisplay(fd, "          <cginstSourceId file=\"1\" line=\"1\" inlineCount=\"1\"/>");
      $fdisplay(fd, "          <cgSourceId file=\"1\" line=\"1\" inlineCount=\"1\"/>");
      $fdisplay(fd, "        </cgId>");
      foreach (loaded[item]) begin
        longint read_back[string] = loaded[item];
        $fdisplay(fd, "        <coverpoint name=\"%s\" key=\"0\">", coverage_registry::escaped(item));
        $fdisplay(fd, "          <options/>");
        foreach (read_back[b]) begin
          $fdisplay(fd, "          <coverpointBin name=\"%s\" type=\"bins\" key=\"0\">",
                    coverage_registry::escaped(b));
          $fdisplay(fd, "            <range from=\"-1\" to=\"-1\">");
          $fdisplay(fd, "              <contents coverageCount=\"%0d\"/>", read_back[b]);
          $fdisplay(fd, "            </range>");
          $fdisplay(fd, "          </coverpointBin>");
        end
        $fdisplay(fd, "        </coverpoint>");
      end
      $fdisplay(fd, "      </cgInstance>");
    end
    $fdisplay(fd, "    </covergroupCoverage>");
    $fdisplay(fd, "  </instanceCoverages>");
  endfunction
endclass

// Every covergroup type of the run, and the database the run's coverage is
// written to at its end (LRM 19.9). Everything the run keeps of its coverage
// is held from here.
class coverage_registry;
  static covergroup_type types[$];
  // Each type, by the name it is reported by and a database holds it under.
  static covergroup_type_id id_of[string];
  static string database = "coverage.xml";
  static bit any_instance;
  static bit writing_scheduled;

  static function covergroup_type type_named(string name);
    if (!id_of.exists(name)) begin
      covergroup_type made = new(name, '{index: types.size()});
      id_of[name] = made.id;
      types.push_back(made);
    end
    return type_at(id_of[name]);
  endfunction

  // The record of a type of the run whose declaration is written `name`, asked
  // for once for each. Two types may be written alike, as a covergroup of a
  // class specialized with a class two instances of a module each declare is, so
  // each after the first is told apart by a count, and what a database read
  // back under the name becomes part of the type taking it.
  static function covergroup_type declare_type(string name);
    string own = name;
    covergroup_type made;
    for (int n = 2; id_of.exists(own) && type_at(id_of[own]).declared; n++)
      own = $sformatf("%s (%0d)", name, n);
    made = type_named(own);
    made.declared = 1;
    return made;
  endfunction

  static function covergroup_type type_at(covergroup_type_id id);
    return types[id.index];
  endfunction

  static function void instance_made();
    any_instance = 1;
  endfunction

  // `$get_coverage` (LRM 19.9): the types' coverage weighted by their type
  // weights, 100 where there is no type to weigh.
  static function real get_coverage();
    real weighted = 0.0;
    longint weights = 0;
    foreach (id_of[name]) begin
      covergroup_type group_type = type_at(id_of[name]);
      int covered;
      int total;
      real value = group_type.get_coverage(covered, total);
      if (total == 0 || group_type.type_option.weight == 0) continue;
      weighted += group_type.type_option.weight * value;
      weights += group_type.type_option.weight;
    end
    if (weights == 0) return 100.0;
    return weighted / weights;
  endfunction

  static function void set_coverage_db_name(string name);
    database = name;
  endfunction

  // Whether this is the first call of the run, so that the database is
  // written once whatever number of covergroup types the run declares.
  static function bit claim_database_writing();
    if (writing_scheduled) return 0;
    writing_scheduled = 1;
    return 1;
  endfunction

  // `value` as an XML Schema boolean.
  static function string boolean(bit value);
    return value ? "true" : "false";
  endfunction

  // `text` as an XML attribute value or character data.
  static function string escaped(string text);
    string out = "";
    for (int i = 0; i < text.len(); i++) begin
      case (text[i])
        "&": out = {out, "&amp;"};
        "<": out = {out, "&lt;"};
        ">": out = {out, "&gt;"};
        "\"": out = {out, "&quot;"};
        "'": out = {out, "&apos;"};
        default: out = {out, string'(text[i])};
      endcase
    end
    return out;
  endfunction

  local static function string unescaped(string text);
    string out = "";
    int i = 0;
    while (i < text.len()) begin
      if (text[i] == "&") begin
        int last = i;
        string entity;
        while (last < text.len() && text[last] != ";") last++;
        entity = text.substr(i, last);
        case (entity)
          "&amp;": out = {out, "&"};
          "&lt;": out = {out, "<"};
          "&gt;": out = {out, ">"};
          "&quot;": out = {out, "\""};
          "&apos;": out = {out, "'"};
          default: out = {out, entity};
        endcase
        i = last + 1;
      end else begin
        out = {out, string'(text[i])};
        i++;
      end
    end
    return out;
  endfunction

  // Where `pattern` first starts in `text`, or -1.
  local static function int position(string text, string pattern);
    for (int i = 0; i + pattern.len() <= text.len(); i++)
      if (text.substr(i, i + pattern.len() - 1) == pattern) return i;
    return -1;
  endfunction

  // The value of attribute `key` on the one element `line` holds, or "".
  local static function string attribute(string line, string key);
    string opening = {" ", key, "=\""};
    int first = position(line, opening);
    int last;
    if (first < 0) return "";
    first += opening.len();
    last = first;
    while (last < line.len() && line[last] != "\"") last++;
    return unescaped(line.substr(first, last - 1));
  endfunction

  // Writes the run's coverage to the database at the end of the run (LRM
  // 19.9), in the XML interchange format of Accellera's Unified Coverage
  // Interoperability Standard.
  static function void write_database();
    int fd;
    int id = 0;
    if (!any_instance) return;
    fd = $fopen(database, "w");
    if (fd == 0) begin
      $warning("cannot write the coverage database '%s'", database);
      return;
    end
    $fdisplay(fd, "<?xml version=\"1.0\" encoding=\"UTF-8\"?>");
    $fdisplay(fd, "<UCIS ucisVersion=\"1.0\" writtenBy=\"lyra\" writtenTime=\"1970-01-01T00:00:00\">");
    $fdisplay(fd, "  <sourceFiles fileName=\"%s\" id=\"1\"/>", escaped(database));
    $fwrite(fd, "  <historyNodes historyNodeId=\"0\" logicalName=\"%s\"", escaped(database));
    $fwrite(fd, " testStatus=\"true\" date=\"1970-01-01T00:00:00\" toolCategory=\"simulator\"");
    $fdisplay(fd, " ucisVersion=\"1.0\" vendorId=\"lyra\" vendorTool=\"lyra\" vendorToolVersion=\"1\"/>");
    foreach (id_of[name]) begin
      type_at(id_of[name]).write_database(fd, id);
      id++;
    end
    $fdisplay(fd, "</UCIS>");
    $fclose(fd);
  endfunction

  // `$load_coverage_db` (LRM 19.9): the counts a database holds, added to
  // each type's by the name of its coverpoint or cross and of the bin.
  static function void load_coverage_db(string name);
    int fd = $fopen(name, "r");
    string type_name = "";
    string item = "";
    string bin_name = "";
    string line;
    if (fd == 0) begin
      $warning("cannot read the coverage database '%s'", name);
      return;
    end
    while ($fgets(line, fd) != 0) begin
      if (position(line, "<instanceCoverages ") >= 0) begin
        type_name = attribute(line, "name");
      end else if (position(line, "<coverpoint ") >= 0 || position(line, "<cross ") >= 0) begin
        item = attribute(line, "name");
      end else if (position(line, "<coverpointBin ") >= 0 || position(line, "<crossBin ") >= 0) begin
        bin_name = attribute(line, "name");
      end else if (position(line, "coverageCount=") >= 0) begin
        longint count;
        if ($sscanf(attribute(line, "coverageCount"), "%d", count) == 1)
          type_named(type_name).load(item, bin_name, count);
      end
    end
    $fclose(fd);
  endfunction
endclass
