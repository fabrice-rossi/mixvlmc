#include <memory>
#include <vector>
#include <numeric>
#include "SuffixTree.h"
#include "dfs.h"
using namespace Rcpp;

//' @name SuffixTree
//' SuffixTree representation
//'
//' An instance of SuffixTree represents a compressed suffix tree.
//'
//' We build SuffixTree for IntegerVector, under the hypothesis that the integer
//' vector contains only non negative values. Negative values are used as
//' sentinels in the algorithm.
//'
//' @noRd
SuffixTree::SuffixTree(EdgeNode* _root)
    : root(_root),
      sentinel(-1),
      max_x(-1),
      has_total_count(false),
      has_counts(false),
      has_positions(false),
      full_explicit(false),
      has_reverse(false),
      max_depth(0),
      nb_ctx(0),
      first_value(-1),
      min_size(1),
      max_length(-1),
      cut_off(0) {}

SuffixTree::SuffixTree()
    : sentinel(-1),
      max_x(-1),
      has_total_count(false),
      has_counts(false),
      has_positions(false),
      full_explicit(false),
      has_reverse(false),
      max_depth(0),
      nb_ctx(0),
      first_value(-1),
      min_size(1),
      max_length(-1),
      cut_off(0) {
  root = new EdgeNode(nullptr, -1, -1);
}

SuffixTree::~SuffixTree() {
  delete root;
}

SuffixTree* SuffixTree::clone_from_root(EdgeNode* new_root,
                                        int _max_depth,
                                        int _nb_ctx,
                                        int _first_value) const {
  SuffixTree* nt = new SuffixTree(new_root);
  nt->x = x;
  nt->max_x = max_x;
  nt->has_total_count = has_total_count;
  nt->has_counts = has_counts;
  nt->has_positions = has_positions;
  nt->full_explicit = full_explicit;
  nt->has_reverse = false;
  nt->max_depth = _max_depth;
  nt->nb_ctx = _nb_ctx;
  nt->first_value = _first_value;
  return nt;
}

void SuffixTree::invalidate() {
  has_total_count = false;
  has_counts = false;
  has_positions = false;
  full_explicit = false;
  has_reverse = false;
  nb_ctx = 0;
  first_value = -1;
  min_size = 1;
  max_length = -1;
  cut_off = 0;
}

// the root does not fulfil the count constraint: as in the R backend, we
// keep a tree reduced to its root (which is the only context)
void SuffixTree::prune_to_root() {
  for(auto child : root->children) {
    delete child.second;
  }
  root->children.clear();
  max_depth = 0;
  nb_ctx = 1;
}

int SuffixTree::x_at(int pos) const {
  if(pos >= x.size()) {
    return sentinel;
  } else {
    return x[pos];
  }
}

void SuffixTree::insert(const IntegerVector& x_, int nb_vals) {
  invalidate();
  x = x_;
  max_x = -1;
  // we use a "virtual" sentinel to avoid modifying x
  int nx = x.size() + 1;
  // representation of the active position in the suffix tree
  // the parent node
  EdgeNode* active = root;
  // the active edge/node, as viewed from the active node
  int a_edge = -1;  // not a symbol
  // the position on the edge itself
  int a_length = 0;
  // the position on x
  int a_pos = 0;
  // how many suffix we need to insert in the tree (explicitly)
  int new_suffix = 0;
  // we consider x value by value
  for(int i = 0; i < nx; i++) {
    check_interrupt(i);
    int current_val = x_at(i);
    if(i < nx - 1 && current_val < 0) {
      // this should never happen, raise an exception
      // first clean up
      delete root;
      root = new EdgeNode(nullptr, -1, -1);
      stop("x cannot contain negative values");
    }
    if(current_val > max_x) {
      max_x = current_val;
      if(max_x >= nb_vals) {
        stop("x contains values larger than expected: value " +
             std::to_string(max_x) + ", expected maximum " +
             std::to_string(nb_vals - 1));
      }
    }
    // let us add a new suffix (ending with x[i])
    new_suffix++;
    // the last node inserted or confirmed
    EdgeNode* last = nullptr;
    while(new_suffix >= 1) {
      // we do not have an active edge so we set it tentatively to the current
      // value
      if(a_length == 0) {
        a_edge = current_val;
        a_pos = i;
      }
      // is there an ongoing edge?
      auto child = active->children.find(a_edge);
      if(child != active->children.end()) {
        // there is one
        EdgeNode* current = child->second;
        // make sure we are still inside the edge!
        if(current->edge_length(i) <= a_length) {
          // a_length is too large, we need to move the next node
          int el = current->edge_length(i);
          active = current;
          a_pos += el;
          // tentative edge, which may not exist
          a_edge = x_at(a_pos);
          a_length -= el;
          // back to the while loop (we do one step only)
        } else {
          // check the symbol
          if(x[current->start + a_length] == current_val) {
            // found, we just have to progress on the edge
            a_length++;
            if(active != root && last != nullptr) {
              // keep a suffix link
              last->setSuffix(active);
              last = active;
            }
            // we do not need to process the remaining suffixes, this will be
            // done during latter iteration
            break;
          } else {
            // the current edge does not contain x[i] at the current position
            // we need to insert a two new nodes and work on remaining
            // suffixes new edge node for the first part of the edge
            EdgeNode* break_node =
                new EdgeNode(active, current->start, current->start + a_length);
            // new edge node for the edge starting in x[i]
            EdgeNode* new_node = new EdgeNode(break_node, i, nx);
            break_node->children[current_val] = new_node;
            int end = current->start + a_length;
            if(end < nx - 1) {
              break_node->children[x_at(end)] = current;
            } else {
              break_node->children[sentinel] = current;
            }
            current->start = current->start + a_length;
            current->parent = break_node;
            active->children[a_edge] = break_node;
            if(last != nullptr) {
              // suffix node
              last->setSuffix(break_node);
            }
            last = break_node;
            // we did insert an explicit suffix
            new_suffix--;
            if(active == root && a_length > 0) {
              a_length--;
              a_pos = i - new_suffix + 1;
              a_edge = x_at(a_pos);
            } else {
              active = active->suffix;
              if(active == nullptr) {
                active = root;
              }
            }
          }
        }
      } else {
        // there is no edge starting with x[i] in the current node, so we add
        // it
        EdgeNode* new_node = new EdgeNode(active, i, nx);
        active->children[a_edge] = new_node;
        // this is an explicit insertion
        new_suffix--;
        if(active != root && last != nullptr) {
          last->setSuffix(active);
          last = active;
        }
        last = new_node;
        if(active == root && a_length > 0) {
          a_length--;
          a_pos = i - new_suffix + 1;
          a_edge = x_at(a_pos);
        } else {
          active = active->suffix;
          if(active == nullptr) {
            active = root;
          }
        }
      }
    }
  }
  max_x = nb_vals - 1;
}

// # nocov start
void SuffixTree::print_tree() const {
  root->print_tree("", x, x.size() + 1);
}
// # nocov end

// find the position of y in x expressed as a Position object.
// Returns a valid Position if y is found and an invalid one if not.
Position SuffixTree::find_subsequence(const IntegerVector& y) const {
  auto current = root;
  int y_pos = 0;
  while(y_pos < y.length()) {
    // try to progress along an edge
    auto child = current->children.find(y[y_pos]);
    if(child != current->children.end()) {
      current = child->second;
      int el = current->edge_length();
      int move = std::min(std::min(el, (int)(y.length() - y_pos)),
                          (int)(x.length() - current->start));
      for(int k = 1; k < move; k++) {
        if(y[y_pos + k] != x[current->start + k]) {
          // not found!
          return Position{};
        }
      }
      int new_from = y_pos + move;
      if(new_from == y.length()) {
        // found!
        return Position{current, move - 1};
      } else {
        // let's progress
        y_pos = new_from;
      }
    } else {
      // no edge -> not found
      return Position{};
    }
  }
  return Position{};  // default case
}

// # nocov start
void SuffixTree::print_context(const IntegerVector& y) const {
  Position pos = find_subsequence(y);
  if(pos.is_valid()) {
    Rcout << pos.node << " [" << pos.edge << "]  ~ " << pos.node->depth << "\n";
    if(pos.node->suffix != nullptr) {
      Rcout << "sf " << pos.node->suffix << "\n";
    }
    if(pos.node->counts != nullptr) {
      Rcout << counts_to_string(pos.node->counts) << "\n";
      Rcout << pos.node->total_count << "\n";
    }
    if(pos.node->reverse != nullptr) {
      for(auto rev : *(pos.node->reverse)) {
        Rcout << rev.first << " -> " << rev.second << "\n";
      }
    }
  } else {
    Rcout << "Not found\n";
  }
}
// # nocov end

// test whether a subsequence is a suffix or not
bool SuffixTree::is_suffix(const IntegerVector& y) const {
  Position where = find_subsequence(y);
  if(where.is_valid()) {
    // we need to be at the end of the edge followed by a negative node
    // or the end of the edge must be a sentinel
    int el = where.node->edge_length();
    if(where.edge == el - 1) {
      // end of the edge. Let's check for a sentinel node
      auto child = where.node->children.find(-1);
      if(child != where.node->children.end()) {
        // there is an edge with a sentinel
        return true;
      } else {
        return false;
      }
    } else if(where.edge == el - 2) {
      // is there a sentinel symbol?
      return where.node->end >= x.length();
    } else {
      // nope, too many remaining symbols
      return false;
    }
  } else {
    return false;
  }
}

int SuffixTree::count_occurrences(const IntegerVector& y) {
  if(!has_total_count) {
    root->compute_total_count();
    has_total_count = true;
  }
  Position where = find_subsequence(y);
  if(where.is_valid()) {
    return where.node->total_count;
  } else {
    return 0;
  }
}

// compute recursively the counts of the values
// that are before each instance of subsequence represented
// in the suffix tree using an additional first term
// compute total counts on the fly
void SuffixTree::compute_counts(int first, bool keep_position) {
  if(!has_counts) {
    root->compute_counts(first, x, keep_position, 0, max_depth);
    has_total_count = true;
    has_counts = true;
    has_positions = keep_position;
    if(keep_position) {
      add_initial_match(first);
    }
    first_value = first;
  }
}

void SuffixTree::add_initial_match(int first) {
  if(!has_positions) {
    stop("add_initial_match cannot be called directly");
  }
  // we find the nodes that encode sequences of the form first, x[0], x[1],
  // etc. and add -1 to the matched position of those nodes
  auto current = root;
  int x_pos = -1;
  while(x_pos < x.length()) {
    // try to progress along an edge
    int val = first;
    if(x_pos >= 0) {
      val = x[x_pos];
    }
    auto child = current->children.find(val);
    if(child != current->children.end()) {
      current = child->second;
      current->positions->push_back(-1);
      int el = current->edge_length();
      int move = std::min(el, (int)(x.length() - x_pos));
      // progress along the edge
      for(int k = 1; k < move; k++) {
        if(x[x_pos + k] != x_at(current->start + k)) {
          // we need to break the edge to avoid introducing fake matches
          EdgeNode* start_of_edge =
              new EdgeNode(current->parent, current->start, current->start + k);
          start_of_edge->depth = current->parent->depth + k;
          start_of_edge->children[x_at(current->start + k)] = current;
          start_of_edge->total_count = current->total_count;
          start_of_edge->counts = new std::unordered_map<int, int>(
              current->counts->begin(), current->counts->end());
          start_of_edge->positions = new std::vector<int>(
              current->positions->begin(), current->positions->end());
          start_of_edge->parent->children[x[current->start]] = start_of_edge;
          current->parent = start_of_edge;
          current->start = current->start + k;
          current->positions->pop_back();
          x_pos = x.length();
          break;
        }
      }
      x_pos += move;
    } else {
      break;
    }
  }
}

// return the counts associated to a subsequence as computed by a call
// to compute_counts. Returns an empty IntegerVector if the subsequence
// is not found.
IntegerVector SuffixTree::counts(const IntegerVector& y) const {
  if(!has_counts) {
    stop("counts cannot be used if compute_counts has not been called before");
  }
  Position where = find_subsequence(y);
  if(where.is_valid()) {
    return map_to_counts(where.node->counts, max_x);
  } else {
    return IntegerVector{};
  }
}

// return the positions associated to a subsequence as computed by a call
// to compute_counts with position saving.
// Returns an empty IntegerVector if the subsequence is not found.
IntegerVector SuffixTree::positions(const IntegerVector& y) const {
  if(!has_positions) {
    stop("positions cannot be used if positions have not been saved");
  }
  Position where = find_subsequence(y);
  if(where.is_valid()) {
    if(where.node->positions == nullptr) {
      stop(
          "Internal error in positions: I should have positions but I do "
          "not!");
    }
    return IntegerVector(where.node->positions->begin(),
                         where.node->positions->end());
  } else {
    return IntegerVector{};
  }
}

std::vector<SubSequence*>* SuffixTree::raw_subsequences(
    ExtractionConditions& when,
    const ExtractionContent& what) const {
  if(!has_counts) {
    stop(
        "subsequences and contexts cannot be used if compute_counts has not "
        "been called before");
  }
  if(what.with_position && !has_positions) {
    stop("cannot report positions if they were not saved");
  }
  std::vector<SubSequence*>* ctxs = new std::vector<SubSequence*>{};
  std::vector<int> pre{};
  pre.reserve(x.size());
  if(when.max_length < 0) {
    when.max_length = x.size();
  }
  root->subsequences(when, what, x, max_x + 1, pre, *ctxs);
  return ctxs;
}

// extract sub sequences based on length and counts constraints
// to be extracted, a sub sequence must:
// - be of length smaller or equal to max_length, unless max_length is
// negative in this latter case, length is not taken into account
// - have at least min_counts occurrences
List SuffixTree::subsequences(int min_counts, int max_length) const {
  ExtractionConditions when(min_counts, max_length, false);
  ExtractionContent what(false, false, false, false);
  std::vector<SubSequence*>* ctxs = raw_subsequences(when, what);
  int nb = (int)ctxs->size();
  List the_contexts(nb);
  for(int i = 0; i < nb; i++) {
    the_contexts[i] = (*ctxs)[i]->sequence();
    delete(*ctxs)[i];
  }
  delete ctxs;
  return the_contexts;
}

// extract contexts based on length and counts constraints. A context
// is a subsequence s that fulfils the constraints and in addition
// such that among all the possible subsequence st (for t in the value
// space) there is at least one that is not itself a subsequence.
// The empty context is a potential candidate while it is never
// returned by the subsequences method.
List SuffixTree::contexts(int min_counts, int max_length) const {
  ExtractionConditions when(min_counts, max_length, true);
  ExtractionContent what(false, false, false, false);
  std::vector<SubSequence*>* ctxs = raw_subsequences(when, what);
  int nb = (int)ctxs->size();
  List the_contexts(nb);
  for(int i = 0; i < nb; i++) {
    the_contexts[i] = (*ctxs)[i]->sequence();
    delete(*ctxs)[i];
  }
  delete ctxs;
  return the_contexts;
}

// extract contexts as above but returned them in a more detailed
// format (as data frame) including frequencies, positions and cutoff
// values
List SuffixTree::full_contexts(int min_counts,
                               int max_length,
                               bool with_positions,
                               bool with_cutoff,
                               bool with_local_counts) const {
  ExtractionConditions when(min_counts, max_length, true);
  ExtractionContent what(with_positions, with_cutoff, with_local_counts, false);
  std::vector<SubSequence*>* ctxs = raw_subsequences(when, what);
  int nb = (int)ctxs->size();
  List the_contexts(nb);
  IntegerVector row_names(nb);
  std::vector<IntegerVector> counts;
  StringVector count_names(max_x + 2);
  count_names[0] = "freq";
  for(int k = 0; k <= max_x; k++) {
    count_names[k + 1] = std::to_string(k);
  }
  for(int k = 0; k <= max_x + 1; k++) {
    IntegerVector x(nb);
    counts.push_back(x);
  }
  std::vector<IntegerVector> l_counts;
  if(with_local_counts) {
    for(int k = 0; k <= max_x + 1; k++) {
      IntegerVector x(nb);
      l_counts.push_back(x);
    }
  }
  NumericVector cutoff;
  if(with_cutoff) {
    cutoff = NumericVector(nb);
  }
  for(int i = 0; i < nb; i++) {
    auto sub_seq = (*ctxs)[i];
    the_contexts[i] = sub_seq->sequence();
    sub_seq->insert_counts(counts, i);
    if(with_local_counts) {
      sub_seq->insert_local_counts(l_counts, i);
    }
    if(with_cutoff) {
      cutoff[i] = sub_seq->cut_off();
    }
    row_names[i] = i + 1;
  }
  int nb_cols = 2;
  List list_counts(max_x + 2);
  for(int k = 0; k <= max_x + 1; k++) {
    list_counts[k] = counts[k];
  }
  list_counts.attr("row.names") = row_names;
  list_counts.attr("names") = count_names;
  list_counts.attr("class") = "data.frame";
  if(with_local_counts) {
    nb_cols++;
  }
  if(with_cutoff) {
    nb_cols++;
  }
  if(with_positions) {
    nb_cols++;
  }
  List res(nb_cols);
  StringVector col_names(nb_cols);
  res[0] = the_contexts;
  res[1] = list_counts;
  col_names[0] = "context";
  col_names[1] = "counts";
  int next_col = 2;
  if(with_local_counts) {
    List list_local_counts(max_x + 2);
    for(int k = 0; k <= max_x + 1; k++) {
      list_local_counts[k] = l_counts[k];
    }
    res[next_col] = list_local_counts;
    col_names[next_col] = "local_counts";
    list_local_counts.attr("row.names") = row_names;
    list_local_counts.attr("names") = count_names;
    list_local_counts.attr("class") = "data.frame";
    next_col++;
  }
  if(with_positions) {
    List the_positions(nb);
    for(int i = 0; i < nb; i++) {
      the_positions[i] = ((int)x.size() - (*ctxs)[i]->positions());
    }
    res[next_col] = the_positions;
    col_names[next_col] = "positions";
    next_col++;
  }
  if(with_cutoff) {
    res[next_col] = cutoff;
    col_names[next_col] = "cutoff";
  }
  for(int i = 0; i < ((int)ctxs->size()); i++) {
    delete(*ctxs)[i];
  }
  delete ctxs;
  res.attr("names") = col_names;
  return res;
}

void SuffixTree::prune(int min_counts, int max_length) {
  if(!has_counts) {
    stop("prune cannot be used if the counts have not been computed");
  }
  if(max_length < 0) {
    max_length = x.size();
  }
  max_depth = 0;  // we need to recompute max_depth
  nb_ctx = 0;
  if(root->prune(min_counts, max_length, -1, max_x + 1, x.size(), max_depth,
                 nb_ctx)) {
    prune_to_root();
  }
  min_size = min_counts;
  this->max_length = max_length;
}

void SuffixTree::prune_context(int min_counts, int max_length, double K) {
  if(!has_counts) {
    stop("prune cannot be used if the counts have not been computed");
  }
  if(max_length < 0) {
    max_length = x.size();
  }
  max_depth = 0;  // we need to recompute max_depth
  nb_ctx = 0;
  if(root->prune(min_counts, max_length, K, max_x + 1, x.size(), max_depth,
                 nb_ctx)) {
    prune_to_root();
  }
  min_size = min_counts;
  this->max_length = max_length;
  cut_off = K;
}

SuffixTree* SuffixTree::clone_prune(int min_counts, int max_length) const {
  if(!has_counts) {
    stop("prune cannot be used if the counts have not been computed");
  }
  if(max_length < 0) {
    max_length = x.size();
  }
  int n_max_depth = 0;  // we need to recompute max_depth
  int nb_ctx = 0;
  EdgeNode* new_root = root->clone_prune(min_counts, max_length, -1, max_x + 1,
                                         x.size(), n_max_depth, nb_ctx);
  if(new_root == nullptr) {
    // the root does not fulfil the count constraint: we keep only the root
    new_root = root->clone_no_relatives();
    n_max_depth = 0;
    nb_ctx = 1;
  }
  SuffixTree* result =
      clone_from_root(new_root, n_max_depth, nb_ctx, first_value);
  result->min_size = min_counts;
  result->max_length = max_length;
  return result;
}

SuffixTree* SuffixTree::clone_prune_context(int min_counts,
                                            int max_length,
                                            double K) const {
  if(!has_counts) {
    stop("prune cannot be used if the counts have not been computed");
  }
  if(max_length < 0) {
    max_length = x.size();
  }
  int n_max_depth = 0;  // we need to recompute max_depth
  int nb_ctx = 0;
  EdgeNode* new_root = root->clone_prune(min_counts, max_length, K, max_x + 1,
                                         x.size(), n_max_depth, nb_ctx);
  if(new_root == nullptr) {
    // the root does not fulfil the count constraint: we keep only the root
    new_root = root->clone_no_relatives();
    n_max_depth = 0;
    nb_ctx = 1;
  }
  SuffixTree* result =
      clone_from_root(new_root, n_max_depth, nb_ctx, first_value);
  result->compute_reverse();
  result->min_size = min_counts;
  result->max_length = max_length;
  result->cut_off = K;
  return result;
}

int SuffixTree::depth() const {
  if(has_counts) {
    return max_depth;
  } else {
    stop("depth is available only when counts have been calculated");
  }
}

int SuffixTree::nb_contexts() const {
  if(nb_ctx > 0) {
    return nb_ctx;
  } else {
    stop("nb_contexts is only available if the tree was pruned");
  }
}

NumericVector SuffixTree::cutoff() const {
  std::set<double> values;
  root->cutoff(values);
  if(values.empty()) {
    // no positive cut off (e.g. tree reduced to its root): as in the R
    // backend, we report the null cut off of the root
    values.insert(0.0);
  }
  NumericVector res(values.size());
  int i = 0;
  for(auto val : values) {
    res[i] = val;
    i++;
  }
  return res;
}

List SuffixTree::representation() {
  std::vector<IntegerVector> tree_structure{};
  std::vector<IntegerVector> tree_counts{};
  root->flatten(x, max_x + 1, tree_structure, tree_counts);
  int nb = (int)tree_structure.size();
  List preres(nb);
  for(int k = 0; k < nb; k++) {
    if(tree_structure[k].size() > 0) {
      List val = List::create(Named("children") = tree_structure[k],
                              Named("f_by") = tree_counts[k]);
      preres[k] = val;
    } else {
      List val = List::create(Named("f_by") = tree_counts[k]);
      preres[k] = val;
    }
  }
  return preres;
}

List SuffixTree::restoration_info() {
  return List::create(
      Named("rev_x") = x, Named("max_x") = max_x,
      Named("last_value") = first_value, Named("min_size") = min_size,
      Named("max_depth") = max_length, Named("cut_off") = cut_off);
}

void SuffixTree::make_explicit() {
  root->make_explicit(x);
  full_explicit = true;
}

void SuffixTree::compute_reverse() {
  if(!has_counts) {
    stop("reverse links can only be computed on suffix trees with counts");
  }
  if(!full_explicit) {
    stop("reverse links calculation is limited to fully explicit trees");
  }
  // root case
  if(root->reverse != nullptr) {
    // the reverse links are recomputed
    delete root->reverse;
  }
  root->reverse = new std::unordered_map<int, EdgeNode*>{};
  for(int i = 0; i <= max_x; i++) {
    auto child = root->children.find(i);
    if(child != root->children.end()) {
      (*(root->reverse))[i] = child->second;
    } else {
      (*(root->reverse))[i] = root;
    }
  }
  for(auto child : root->children) {
    if(child.first >= 0) {
      child.second->compute_reverse(x, root->reverse);
    }
  }
  has_reverse = true;
}

IntegerVector SuffixTree::extend_left(const IntegerVector& y, int v) const {
  if(!has_reverse) {
    stop("cannot extend to the left without reverse links");
  }
  if(y.size() == 0) {
    auto child = root->children.find(v);
    if(child != root->children.end()) {
      IntegerVector result(1);
      result[0] = v;
      return result;
    } else {
      return IntegerVector();
    }
  }
  Position pos = find_subsequence(y);
  if(pos.is_valid()) {
    std::vector<int> res{};
    EdgeNode* current = (*(pos.node->reverse))[v];
    while(current != nullptr && current->start >= 0) {
      res.push_back(x[current->start]);
      current = current->parent;
    }
    return IntegerVector(res.rbegin(), res.rend());
  } else {
    return IntegerVector();
  }
}
// loglikelihood calculation
double SuffixTree::loglikelihood(const IntegerVector& y,
                                 int ignore,
                                 bool extended,
                                 bool verbose) const {
  if(!has_reverse) {
    stop("cannot compute likelihood without reverse links");
  }
  double result = 0;
  EdgeNode* current = root;
  int ny = y.size();
  for(int i = 0; i < ny; i++) {
    if(i >= ignore && (extended || i >= max_depth)) {
      auto child = current->counts->find(y[i]);
      if(child != current->counts->end()) {
        if(child->second == 0) {
          if(verbose) {  // # nocov start
            Rcout << i << " " << y[i]
                  << " zero occurrence (should not happen)!\n";
          }  // # nocov end
          return -std::numeric_limits<double>::infinity();
        } else {
          if(verbose) {  // # nocov start
            Rcout << y[i] << ": " << current << " -> " << child->second << "/"
                  << current->total_count << "\n";
          }  // # nocov end
          result += log(((double)child->second) / current->total_count);
        }
      } else {
        if(verbose) {  // # nocov start
          Rcout << current << " " << i << " " << y[i]
                << " not found in counts!\n";
        }  // # nocov end
        return -std::numeric_limits<double>::infinity();
      }
    }
    // we take the reverse link
    current = (*(current->reverse))[y[i]];
    // let's find out if we can increase the match
    int max_ctx = std::min(i + 1, max_depth);
    int pos = i - current->depth;
    while(current->depth < max_ctx) {
      auto child = current->children.find(y[pos]);
      if(child != current->children.end()) {
        current = child->second;
        pos--;
      } else {
        break;
      }
    }
  }
  return result;
}

int SuffixTree::count_full_nodes() const {
  return root->count_full_nodes(max_x + 1);
}

double SuffixTree::default_loglikelihood() const {
  if(!has_counts) {
    stop("log likelihood can only be computed on suffix trees with counts");
  }
  return root->loglikelihood(max_x + 1);
}

IntegerVector SuffixTree::simulate(IntegerVector start,
                                   int n,
                                   int burnin,
                                   int method) const {
  if(!has_reverse) {
    stop("cannot simulate without reverse links");
  }
  Nullable<Function> r_sample = R_NilValue;
  if(method > 1) {
    r_sample =
        Nullable<Function>(Function("sample.int", Environment::base_env()));
  }
  RNGScope scope;
  // final result
  IntegerVector result(n);
  // burn in results
  std::vector<int> burnin_sample(burnin, 0);
  int outpos = 0;
  for(int k = 0; k < start.size(); k++) {
    if(k >= burnin) {
      result[outpos] = start[k];
      outpos++;
    } else {
      burnin_sample[k] = start[k];
    }
  }
  int start_generating = start.size();
  EdgeNode* current = root;
  int max_i = n + burnin;
  for(int i = 0; i < max_i; i++) {
    check_interrupt(i);
    int pre_res = 0;
    if(i >= start_generating) {
      switch(method) {
        case 0:
          pre_res = sample(current->counts, max_x, current->total_count);
          break;
        case 1:
          pre_res = sample2(current->counts, max_x, current->total_count);
          break;
        default:
          pre_res = as<IntegerVector>(as<Function>(r_sample)(
                        max_x + 1, (int)1, true,
                        map_to_counts(current->counts, max_x)))[0] -
                    1;
          break;
      }
      if(i >= burnin) {
        result[outpos] = pre_res;
        outpos++;
      } else {
        burnin_sample[i] = pre_res;
      }
    } else {
      pre_res = start[i];
    }
    // we take the reverse link
    current = (*(current->reverse))[pre_res];
    // let's find out if we can increase the match
    int max_ctx = std::min(i + 1, max_depth);
    int pos = i - current->depth;
    while(current->depth < max_ctx) {
      int to_search;
      if(pos >= burnin) {
        to_search = result[pos - burnin];
      } else {
        to_search = burnin_sample[pos];
      }
      auto child = current->children.find(to_search);
      if(child != current->children.end()) {
        current = child->second;
        pos--;
      } else {
        break;
      }
    }
  }
  return result;
}

bool SuffixTree::get_has_positions() const {
  return has_positions;
}

SuffixTree* SuffixTree::trim() const {
  EdgeNode* new_root = root->clone_trim();
  SuffixTree* result =
      clone_from_root(new_root, max_depth, nb_ctx, first_value);
  result->min_size = min_size;
  result->max_length = max_length;
  result->has_positions = false;
  if(has_reverse) {
    result->compute_reverse();
  }
  return result;
}

IntegerVector SuffixTree::predict_raw(const IntegerVector& y,
                                      bool final_pred) const {
  if(!has_reverse) {
    stop("cannot predict without reverse links");
  }
  int n = y.size();
  if(final_pred) {
    n++;
  }
  IntegerVector result(n);
  EdgeNode* current = root;
  for(int i = 0; i < n; i++) {
    int res = 0;
    int res_c = 0;
    for(auto count : *(current->counts)) {
      if(count.second > res_c) {
        res = count.first;
        res_c = count.second;
      } else if(count.second == res_c && count.first < res) {
        res = count.first;
      }
    }
    result[i] = res;
    // we take the reverse link
    if(i < y.size()) {
      current = (*(current->reverse))[y[i]];
      // let's find out if we can increase the match
      int max_ctx = std::min(i + 1, max_depth);
      int pos = i - current->depth;
      while(current->depth < max_ctx) {
        auto child = current->children.find(y[pos]);
        if(child != current->children.end()) {
          current = child->second;
          pos--;
        } else {
          break;
        }
      }
    }
  }
  return result;
}

NumericMatrix SuffixTree::predict_probs(const IntegerVector& y,
                                        bool final_pred) const {
  if(!has_reverse) {
    stop("cannot predict without reverse links");
  }
  int n = y.size();
  if(final_pred) {
    n++;
  }
  NumericMatrix result(n, max_x + 1);
  EdgeNode* current = root;
  for(int i = 0; i < n; i++) {
    for(auto count : *(current->counts)) {
      result(i, count.first) = ((double)count.second) / current->total_count;
    }
    // we take the reverse link
    if(i < y.size()) {
      current = (*(current->reverse))[y[i]];
      // let's find out if we can increase the match
      int max_ctx = std::min(i + 1, max_depth);
      int pos = i - current->depth;
      while(current->depth < max_ctx) {
        auto child = current->children.find(y[pos]);
        if(child != current->children.end()) {
          current = child->second;
          pos--;
        } else {
          break;
        }
      }
    }
  }
  return result;
}

XPtr<EdgeNode> SuffixTree::raw_find_sequence(const IntegerVector& y) const {
  auto current = root;
  int y_pos = 0;
  while(y_pos < y.length()) {
    // try to progress along an edge
    auto child = current->children.find(y[y_pos]);
    if(child != current->children.end()) {
      current = child->second;
      int el = current->edge_length();
      int move = std::min(std::min(el, (int)(y.length() - y_pos)),
                          (int)(x.length() - current->start));
      for(int k = 1; k < move; k++) {
        if(y[y_pos + k] != x[current->start + k]) {
          // not found!
          return XPtr<EdgeNode>(nullptr, false);
        }
      }
      int new_from = y_pos + move;
      if(new_from == y.length()) {
        // found!
        return XPtr<EdgeNode>(current, false);
      } else {
        // let's progress
        y_pos = new_from;
      }
    } else {
      // no edge -> not found
      return XPtr<EdgeNode>(nullptr, false);
    }
  }
  return XPtr<EdgeNode>(root, false);  // default (empty sequence)
}

List SuffixTree::raw_contexts() const {
  std::vector<IntegerVector> ctxs{};
  std::vector<const EdgeNode*> subs{};
  std::vector<int> pre{};
  pre.reserve(x.size());
  root->raw_contexts(x, max_x + 1, pre, subs, ctxs);
  int nb = (int)ctxs.size();
  List the_contexts(nb);
  List the_ptrs(nb);
  for(int i = 0; i < nb; i++) {
    the_contexts[i] = ctxs[i];
    the_ptrs[i] = XPtr<EdgeNode>((EdgeNode*)(subs[i]), false);
  }
  return List::create(Named("ctxs") = the_contexts, Named("ptrs") = the_ptrs);
}

bool SuffixTree::node_is_context(const XPtr<EdgeNode>& node,
                                 int length) const {
  if(node->depth == length) {
    // explicit node or end of edge
    return ((int)node->children.size()) <= max_x;
  } else {
    // middle of an edge: a single child, unless the next value is the
    // sentinel
    int pos = length - node->depth + node->end;
    return pos >= x.size() || max_x >= 1;
  }
}

IntegerVector SuffixTree::node_counts(const XPtr<EdgeNode>& node) const {
  return map_to_counts(node->counts, max_x);
}

IntegerVector SuffixTree::node_local_counts(const XPtr<EdgeNode>& node,
                                            int length) const {
  Rcpp::IntegerVector result = map_to_counts(node->counts, max_x);
  if(node->depth == length) {
    // explicit node or end of edge
    for(auto child : node->children) {
      if(child.first >= 0) {
        for(auto count : *(child.second->counts)) {
          result[count.first] -= count.second;
        }
      }
    }
  } else {
    // middle of an edge: the single child has the same counts, unless the
    // next value is the sentinel
    int pos = length - node->depth + node->end;
    if(pos < x.size()) {
      std::fill(result.begin(), result.end(), 0);
    }
  }
  return result;
}

IntegerVector SuffixTree::node_positions(const XPtr<EdgeNode>& node) const {
  // this modifies the stored positions, but this has no adverse
  // consequences
  std::sort(node->positions->rbegin(), node->positions->rend());
  return IntegerVector(node->positions->begin(), node->positions->end());
}

XPtr<EdgeNode> SuffixTree::node_parent(const XPtr<EdgeNode>& node,
                                       int length) const {
  int pos = node->depth - length + 1;  // +1 as we look for the parent
  if(pos < node->edge_length()) {
    // middle of an edge
    return node;
  } else {
    // we really need the parent
    return XPtr<EdgeNode>(node->parent, false);
  }
}

List SuffixTree::node_children(const XPtr<EdgeNode>& node, int length) const {
  List result(max_x + 1);
  if(node->depth == length) {
    // explicit node or end of edge
    for(auto child : node->children) {
      if(child.first >= 0) {
        result[child.first] = XPtr<EdgeNode>(child.second, false);
      }
    }
  } else {
    // middle of an edge
    int pos = length - node->depth + node->end;
    if(pos < x.size()) {
      result[x[pos]] = node;
    }  // else the next value is the sentinel: no children
  }
  return result;
}

SuffixTree* build_suffix_tree(const IntegerVector& x, int nb_vals) {
  // the tree is freed if insert throws an exception
  std::unique_ptr<SuffixTree> tree(new SuffixTree());
  tree->insert(x, nb_vals);
  return tree.release();
}

// Characteristics of the models obtained by pruning the tree with each of the
// cut off values (in increasing order), computed in a single pass. The tree
// must be the explicit tree of a VLMC (with reverse links) pruned with a
// positive cut off, without sentinel nodes. For each model (the tree itself
// followed by one model per cut off), the function reports:
// - depth: the depth of the model
// - nb_ctx: the number of contexts
// - full_nodes: the number of full nodes (see count_full_nodes)
// - tree_ll: the log likelihood computed from the counts (see logLik)
// - truncated_ll: the log likelihood of y ignoring its first ignore values
//   (see loglikelihood with extended = false); ignore must be at least the
//   depth of the tree
// - extended_ll: the log likelihood of the first depth values of y (see
//   loglikelihood with extended = true), where depth is the depth of the
//   model
//
// Pruning a node with a cut off K removes it when its criterion is smaller
// than K and all its children are removed: this happens if and only if the
// maximum of the criteria in its subtree (its threshold) is smaller than K.
// When a node is removed, the observations it predicts are predicted by its
// parent: the log likelihoods are updated by moving the corresponding
// "masses" (numbers of observations per value) from the node to its parent.
List SuffixTree::tune_path(const NumericVector& cutoffs,
                           const IntegerVector& y,
                           int ignore) const {
  if(!has_reverse) {
    stop("tune_path requires reverse links");
  }
  if(ignore < max_depth) {
    stop("tune_path requires to ignore at least depth observations");
  }
  int k = max_x + 1;
  // nodes in pre-order, with the index of their parent
  std::vector<const EdgeNode*> nodes;
  std::vector<int> parent;
  std::unordered_map<const EdgeNode*, int> index;
  bool has_sentinel = false;
  struct State {};
  dfs<int, State>(
      (const EdgeNode*)root,
      [&](const EdgeNode* node, const EdgeNode* p, int key, State&, int&) {
        if(is_sentinel_key(key)) {
          has_sentinel = true;
          return false;
        }
        index[node] = (int)nodes.size();
        nodes.push_back(node);
        parent.push_back(p == nullptr ? -1 : index[p]);
        return true;
      },
      [&](const EdgeNode*, State&, std::vector<int>&) { return 0; });
  if(has_sentinel) {
    return List::create(Named("ok") = false);
  }
  int nb_nodes = (int)nodes.size();
  std::size_t sk = (std::size_t)k;
  // counts, thresholds and structure
  std::vector<int> counts(nb_nodes * sk, 0);
  std::vector<int> total(nb_nodes);
  std::vector<double> threshold(nb_nodes, 0.0);
  std::vector<int> alive_children(nb_nodes, 0);
  std::vector<int> depth(nb_nodes);
  for(int u = 0; u < nb_nodes; u++) {
    const EdgeNode* node = nodes[u];
    for(auto count : *(node->counts)) {
      counts[u * sk + count.first] = count.second;
    }
    total[u] = node->total_count;
    depth[u] = node->depth;
    alive_children[u] = (int)node->children.size();
    if(parent[u] >= 0) {
      threshold[u] = kl_criterion(node->counts, node->total_count,
                                  node->parent->counts,
                                  node->parent->total_count);
    }
  }
  // threshold of a node: maximum of the criteria in its subtree (children
  // have larger indices than their parent)
  for(int u = nb_nodes - 1; u > 0; u--) {
    if(threshold[u] > threshold[parent[u]]) {
      threshold[parent[u]] = threshold[u];
    }
  }
  auto log_prob = [&](int u, int a) {
    return log(((double)counts[u * sk + a]) / total[u]);
  };
  // masses for the log likelihood computed from the counts: local counts
  std::vector<long> tree_mass(counts.begin(), counts.end());
  for(int u = 1; u < nb_nodes; u++) {
    for(int a = 0; a < k; a++) {
      tree_mass[parent[u] * sk + a] -= counts[u * sk + a];
    }
  }
  // masses for the truncated log likelihood: matched contexts of y, using the
  // same walk as loglikelihood
  std::vector<long> walk_mass(nb_nodes * sk, 0);
  int ny = y.size();
  int nb_first = std::min(max_depth, ny);
  std::vector<int> first_match(nb_first);
  {
    EdgeNode* current = root;
    for(int i = 0; i < ny; i++) {
      check_interrupt(i);
      int u = index.at(current);
      if(i < nb_first) {
        first_match[i] = u;
      }
      if(i >= ignore) {
        walk_mass[u * sk + y[i]]++;
      }
      current = (*(current->reverse))[y[i]];
      int max_ctx = std::min(i + 1, max_depth);
      int pos = i - current->depth;
      while(current->depth < max_ctx) {
        auto child = current->children.find(y[pos]);
        if(child != current->children.end()) {
          current = child->second;
          pos--;
        } else {
          break;
        }
      }
    }
  }
  // initial log likelihoods (masses on values with null counts give -Inf)
  long double tree_ll = 0, walk_ll = 0;
  long tree_inf = 0, walk_inf = 0;
  for(int u = 0; u < nb_nodes; u++) {
    for(int a = 0; a < k; a++) {
      std::size_t ua = u * sk + a;
      if(tree_mass[ua] > 0) {
        if(counts[ua] > 0) {
          tree_ll += tree_mass[ua] * log_prob(u, a);
        } else {
          tree_inf++;
        }
      }
      if(walk_mass[ua] > 0) {
        if(counts[ua] > 0) {
          walk_ll += walk_mass[ua] * log_prob(u, a);
        } else {
          walk_inf++;
        }
      }
    }
  }
  // structure of the current model
  int nb_ctx = 0;
  int full_nodes = 0;
  int max_d = 0;
  std::vector<int> depth_count;
  for(int u = 0; u < nb_nodes; u++) {
    if(alive_children[u] < k) {
      nb_ctx++;
    }
    if(alive_children[u] == k) {
      full_nodes++;
    }
    if(depth[u] >= (int)depth_count.size()) {
      depth_count.resize(depth[u] + 1, 0);
    }
    depth_count[depth[u]]++;
    max_d = std::max(max_d, depth[u]);
  }
  // representative of each node in the current model (union find)
  std::vector<int> rep(nb_nodes);
  std::iota(rep.begin(), rep.end(), 0);
  auto find = [&](int u) {
    int r = u;
    while(rep[r] != r) {
      r = rep[r];
    }
    while(rep[u] != r) {
      int next = rep[u];
      rep[u] = r;
      u = next;
    }
    return r;
  };
  // removal order: increasing thresholds, deeper nodes first for ties (the
  // threshold of a node is at least the one of its descendants)
  std::vector<int> order(nb_nodes - 1);
  std::iota(order.begin(), order.end(), 1);
  std::sort(order.begin(), order.end(), [&](int u, int v) {
    if(threshold[u] != threshold[v]) {
      return threshold[u] < threshold[v];
    }
    return depth[u] > depth[v];
  });
  int nb_models = cutoffs.size() + 1;
  IntegerVector r_depth(nb_models), r_nb_ctx(nb_models), r_full(nb_models);
  NumericVector r_tree_ll(nb_models), r_truncated_ll(nb_models),
      r_extended_ll(nb_models);
  double inf = std::numeric_limits<double>::infinity();
  std::size_t next = 0;
  for(int m = 0; m < nb_models; m++) {
    if(m > 0) {
      double K = cutoffs[m - 1];
      while(next < order.size() && threshold[order[next]] < K) {
        int u = order[next];
        next++;
        int p = parent[u];
        for(int a = 0; a < k; a++) {
          std::size_t ua = u * sk + a, pa = p * sk + a;
          // the counts of the parent are larger than the ones of the child,
          // thus the masses moved to the parent cannot create infinite values
          if(tree_mass[ua] > 0) {
            if(counts[ua] > 0) {
              tree_ll -= tree_mass[ua] * log_prob(u, a);
            } else {
              tree_inf--;
            }
            if(counts[pa] > 0) {
              tree_ll += tree_mass[ua] * log_prob(p, a);
            } else {
              tree_inf++;
            }
            tree_mass[pa] += tree_mass[ua];
            tree_mass[ua] = 0;
          }
          if(walk_mass[ua] > 0) {
            if(counts[ua] > 0) {
              walk_ll -= walk_mass[ua] * log_prob(u, a);
            } else {
              walk_inf--;
            }
            if(counts[pa] > 0) {
              walk_ll += walk_mass[ua] * log_prob(p, a);
            } else {
              walk_inf++;
            }
            walk_mass[pa] += walk_mass[ua];
            walk_mass[ua] = 0;
          }
        }
        // u is a leaf, thus a context
        nb_ctx--;
        if(alive_children[p] == k) {
          full_nodes--;
          nb_ctx++;
        }
        alive_children[p]--;
        depth_count[depth[u]]--;
        while(max_d > 0 && depth_count[max_d] == 0) {
          max_d--;
        }
        rep[u] = p;
      }
    }
    r_depth[m] = max_d;
    r_nb_ctx[m] = nb_ctx;
    r_full[m] = full_nodes;
    r_tree_ll[m] = tree_inf > 0 ? -inf : (double)tree_ll;
    r_truncated_ll[m] = walk_inf > 0 ? -inf : (double)walk_ll;
    // log likelihood of the first max_d values of y
    double ext = 0;
    int nb_ext = std::min(max_d, nb_first);
    for(int i = 0; i < nb_ext; i++) {
      int u = find(first_match[i]);
      if(counts[u * sk + y[i]] > 0) {
        ext += log_prob(u, y[i]);
      } else {
        ext = -inf;
        break;
      }
    }
    r_extended_ll[m] = ext;
  }
  return List::create(Named("ok") = true, Named("depth") = r_depth,
                      Named("nb_ctx") = r_nb_ctx,
                      Named("full_nodes") = r_full,
                      Named("tree_ll") = r_tree_ll,
                      Named("truncated_ll") = r_truncated_ll,
                      Named("extended_ll") = r_extended_ll);
}
