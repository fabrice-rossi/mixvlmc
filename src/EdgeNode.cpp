#include <algorithm>
#include "EdgeNode.h"
#include "dfs.h"
#include "utils.h"

using namespace Rcpp;

std::string to_string(const std::vector<int>& pre) {
  std::string res = "";
  for(int k : pre) {
    res += std::to_string(k);
  }
  return res;
}

EdgeNode::EdgeNode(EdgeNode* _parent, int s, int e)
    : parent(_parent),
      start(s),
      end(e),
      suffix(nullptr),
      reverse(nullptr),
      total_count(0),
      counts(nullptr),
      positions(nullptr),
      depth(0) {}

EdgeNode::~EdgeNode() {
  // the subtree is deleted iteratively as it can be very deep (e.g. for long
  // repeats): each node is deleted after removing its children, which avoids
  // recursive calls to the destructor
  std::vector<EdgeNode*> to_delete;
  for(auto child : children) {
    to_delete.push_back(child.second);
  }
  children.clear();
  while(!to_delete.empty()) {
    EdgeNode* node = to_delete.back();
    to_delete.pop_back();
    for(auto child : node->children) {
      to_delete.push_back(child.second);
    }
    node->children.clear();
    delete node;
  }
  if(reverse != nullptr) {
    delete reverse;
  }
  if(counts != nullptr) {
    delete counts;
  }
  if(positions != nullptr) {
    delete positions;
  }
}

EdgeNode* EdgeNode::clone_no_relatives() const {
  EdgeNode* result = clone_only_counts();
  if(positions != nullptr) {
    result->positions =
        new std::vector<int>(positions->begin(), positions->end());
  }
  return result;
}

EdgeNode* EdgeNode::clone_only_counts() const {
  EdgeNode* result = new EdgeNode(nullptr, start, end);
  result->total_count = total_count;
  if(counts != nullptr) {
    result->counts =
        new std::unordered_map<int, int>(counts->begin(), counts->end());
  }
  result->depth = depth;
  return result;
}

// # nocov start
std::string EdgeNode::edge_label(const IntegerVector& x, int current) const {
  std::string res = "";
  int size = std::min(end, current + 1);
  for(int i = start; i < size; i++) {
    if(i < x.size()) {
      res += std::to_string(x[i]);
    } else {
      res += "$";
    }
  }
  return res;
}

void EdgeNode::print_tree(std::string pre,
                          const IntegerVector& x,
                          int cend) const {
  Rcout << pre << this << " ~ " << depth;
  Rcout << "\n";
  if(suffix != nullptr) {
    Rcout << pre << "sf " << suffix << "\n";
  }
  if(counts != nullptr) {
    Rcout << pre << counts_to_string(counts) << "\n";
  }
  if(reverse != nullptr) {
    for(auto rev : *reverse) {
      Rcout << pre << rev.first << " -> " << rev.second << "\n";
    }
  }
  if(positions != nullptr) {
    Rcout << pre << "{";
    int np = (int)positions->size() - 1;
    for(int i = 0; i < np; i++) {
      Rcout << (*positions)[i] << ", ";
    }
    Rcout << (*positions)[np] << "}\n";
  }
  for(auto child : children) {
    Rcout << pre << " [" << child.first << "] -> "
          << child.second->edge_label(x, cend);
    Rcout << " (" << (child.second->start) << " - " << (child.second->end)
          << ")\n";
    child.second->print_tree(pre + "  ", x, cend);
  }
}
// # nocov end

// The two following functions process the full suffix tree, whose depth can
// be as large as the length of the longest repeat in the original sequence.
// To avoid stack overflows, they use an explicit stack rather than recursive
// calls: a node is first visited to process it locally and to schedule its
// children, then visited a second time, after its children, to aggregate their
// results.

void EdgeNode::compute_total_count() {
  // pairs (node, children already processed)
  std::vector<std::pair<EdgeNode*, bool>> to_visit{{this, false}};
  while(!to_visit.empty()) {
    EdgeNode* node = to_visit.back().first;
    bool children_done = to_visit.back().second;
    to_visit.pop_back();
    if(node->children.size() == 0) {
      node->total_count = 1;
    } else if(!children_done) {
      to_visit.push_back({node, true});
      for(auto child : node->children) {
        to_visit.push_back({child.second, false});
      }
    } else {
      node->total_count = 0;
      for(auto child : node->children) {
        node->total_count += child.second->total_count;
      }
    }
  }
}

void EdgeNode::compute_counts(int first,
                              const Rcpp::IntegerVector& x,
                              bool keep_position,
                              int cdepth,
                              int& mdepth) {
  struct Visit {
    EdgeNode* node;
    // depth of the parent node
    int pdepth;
    // true if the children have already been processed
    bool children_done;
  };
  std::vector<Visit> to_visit{{this, cdepth, false}};
  std::size_t nb_visits = 0;
  while(!to_visit.empty()) {
    check_interrupt(++nb_visits);
    Visit visit = to_visit.back();
    to_visit.pop_back();
    EdgeNode* node = visit.node;
    if(!visit.children_done) {
      node->depth = visit.pdepth + node->edge_length();
      if(node->depth > mdepth) {
        mdepth = node->depth;
      }
      node->counts = new std::unordered_map<int, int>{};
      if(keep_position) {
        node->positions = new std::vector<int>{};
      }
      if(node->children.size() == 0) {
        // this is a leaf, therefore a suffix which has a single
        // preceding character at position nx-depth
        int pos = x.size() - node->depth;
        if(keep_position) {
          node->positions->push_back(pos + 1);
        }
        int val;
        if(pos >= 0) {
          val = x[pos];
        } else {
          val = first;
        }
        (*(node->counts))[val] = 1;
        node->total_count = 1;
      } else {
        // the node will be finalised after its children
        to_visit.push_back({node, visit.pdepth, true});
        for(auto child : node->children) {
          to_visit.push_back({child.second, node->depth, false});
        }
      }
    } else {
      // aggregation of the results of the children
      node->total_count = 0;
      for(auto child : node->children) {
        node->total_count += child.second->total_count;
        if(keep_position) {
          node->positions->insert(node->positions->end(),
                                  child.second->positions->begin(),
                                  child.second->positions->end());
        }
        // update counts
        for(auto count : *(child.second->counts)) {
          auto current = node->counts->find(count.first);
          if(current != node->counts->end()) {
            current->second += count.second;
          } else {
            (*(node->counts))[count.first] = count.second;
          }
        }
      }
    }
  }
}

// The following functions traverse the (possibly pruned) suffix tree. As for
// compute_total_count and compute_counts, they avoid recursive calls as the
// tree can be very deep. They use the generic iterative traversal of dfs.h,
// which visits the nodes in the same order as the original recursive
// implementations, so that their results (including the order of contexts) are
// unchanged.

bool EdgeNode::raw_contexts(const IntegerVector& x,
                            int nb_vals,
                            std::vector<int>& pre,
                            std::vector<const EdgeNode*>& subs,
                            std::vector<IntegerVector>& ctxs) const {
  struct State {
    std::size_t before;
  };
  return dfs<bool, State>(
      this,
      [&](const EdgeNode* node, const EdgeNode*, int key, State& st,
          bool& res) {
        if(is_sentinel_key(key)) {
          // do not recurse in sentinel nodes
          res = false;
          return false;
        }
        if(node->start >= 0) {
          // non root
          st.before = pre.size();
          // for the raw context approach, we postpone any implicit node
          // handling
          // we do not keep the sentinel value if it is present
          int the_end = std::min((int)x.size(), node->end) - 1;
          for(int i = node->start; i < the_end; i++) {
            pre.push_back(x[i]);
            subs.push_back(node);
            ctxs.push_back(IntegerVector(pre.begin(), pre.end()));
          }
          // add the final element of the edge
          pre.push_back(x[the_end]);
        }
        return true;
      },
      [&](const EdgeNode* node, State& st, std::vector<bool>& kids) {
        int nb_sub = (int)std::count(kids.begin(), kids.end(), true);
        if(node->start < 0) {
          // root
          if(nb_sub < nb_vals) {
            // we consider the empty context
            subs.push_back(node);
            ctxs.push_back(IntegerVector(pre.begin(), pre.end()));
            return true;
          } else {
            return false;
          }
        } else {
          // the current subsequence is a context if some of the potential
          // longer subsequences have not been included
          if(nb_sub < nb_vals) {
            subs.push_back(node);
            ctxs.push_back(IntegerVector(pre.begin(), pre.end()));
          }
          pre.resize(st.before);
          return true;
        }
      });
}

bool EdgeNode::subsequences(const ExtractionConditions& when,
                            const ExtractionContent& what,
                            const Rcpp::IntegerVector& x,
                            int nb_vals,
                            std::vector<int>& pre,
                            std::vector<SubSequence*>& subs) const {
  struct State {
    std::size_t before;
  };
  return dfs<bool, State>(
      this,
      [&](const EdgeNode* node, const EdgeNode*, int key, State& st,
          bool& res) {
        res = false;
        if(is_sentinel_key(key)) {
          // do not recurse in sentinel nodes
          return false;
        }
        if(node->total_count < when.min_counts) {
          // if total_count is too small, this is also the case for the
          // children so we stop recursion here
          return false;
        }
        if(node->start < 0) {
          // root
          return true;
        }
        st.before = pre.size();
        // first progress on the edge if needed (we do not include the
        // sentinel)
        int the_end = std::min((int)x.size(), node->end) - 1;
        for(int i = node->start; i < the_end; i++) {
          pre.push_back(x[i]);
          if(pre.size() <= (size_t)when.max_length) {
            // always contexts (single child)
            subs.push_back(new SubSequence(pre, node, what));
            res = true;
          } else {
            // maximal length reached
            pre.resize(st.before);
            return false;
          }
        }
        // add the final element of the edge
        pre.push_back(x[the_end]);
        // conditional inclusion only, see below
        if(pre.size() < (size_t)when.max_length) {
          // we may have longer subsequences: we will keep this subsequence
          return true;
        } else if(pre.size() == (size_t)when.max_length) {
          // no child tested
          subs.push_back(new SubSequence(pre, node, what));
          res = true;
        }
        pre.resize(st.before);
        return false;
      },
      [&](const EdgeNode* node, State& st, std::vector<bool>& kids) {
        int nb_sub = (int)std::count(kids.begin(), kids.end(), true);
        if(node->start < 0) {
          // root
          if(when.only_ctx && nb_sub < nb_vals) {
            // we consider the empty context
            subs.push_back(new SubSequence(pre, node, what));
            return true;
          } else {
            return false;
          }
        } else {
          // the current subsequence is a context if all subsequences should
          // be added or if some of the potential longer subsequences have not
          // been included
          if((!when.only_ctx) || nb_sub < nb_vals) {
            // this is context/subsequence
            subs.push_back(new SubSequence(pre, node, what));
          }
          pre.resize(st.before);
          return true;
        }
      });
}

bool EdgeNode::prune(int min_counts,
                     int max_length,
                     double K,
                     int nb_vals,
                     int nx,
                     int& mdepth,
                     int& nb_ctx) {
  struct State {};
  return dfs<bool, State>(
      this,
      [&](EdgeNode* node, EdgeNode*, int key, State&, bool& res) {
        if(is_sentinel_key(key)) {
          // this a sentinel node, it will be removed safely by its parent
          res = true;
          return false;
        }
        if(node->total_count < min_counts) {
          // count based pruning
          res = true;
          return false;
        }
        if(node->depth > max_length) {
          // depth based pruning
          // we have to insert explicit nodes if a part of the edge is kept
          if(node->depth - node->edge_length() + 1 > max_length) {
            // nothing to keep
            res = true;
            return false;
          }
          // part of the edge should be kept
          // we do that by reducing the end counter.
          // This depends on K. If K>0, we will never keep
          // implicit nodes, so we can directly set end to start+1 (and test for
          // criterion based prunability)
          // if K<=0, we may keep implicit nodes up to the maximum depth.
          // in any case, we remove all the children
          for(auto child : node->children) {
            delete child.second;
          }
          node->children.clear();
          int allowance;
          if(K <= 0) {
            allowance = max_length - node->depth + node->edge_length();
          } else {
            if(node->parent != nullptr) {
              double crit =
                  kl_criterion(node->counts, node->total_count,
                               node->parent->counts, node->parent->total_count);
              if(crit < K) {
                // prune
                res = true;
                return false;
              }
            }
            allowance = 1;
          }
          node->depth = node->depth - node->edge_length() + allowance;
          if(node->depth > mdepth) {
            mdepth = node->depth;
          }
          node->end = node->start + allowance;
          nb_ctx += allowance;
          res = false;
          return false;
        }
        // recursive processing
        return true;
      },
      [&](EdgeNode* node, State&, std::vector<bool>& kids) {
        int nb_sub = 0;
        std::size_t k = 0;
        for(auto child = node->children.begin();
            child != node->children.end();) {
          if(kids[k]) {
            // sentinel node or pruned node
            delete child->second;
            child = node->children.erase(child);
          } else {
            ++child;
            nb_sub++;
          }
          k++;
        }
        if(nb_sub == 0 && K > 0 && node->parent != nullptr) {
          // potential pruning
          double crit = kl_criterion(node->counts, node->total_count,
                                     node->parent->counts,
                                     node->parent->total_count);
          if(crit < K) {
            // prune
            return true;
          } else {
            // even if we do not prune, when nb_sub==0, we do not keep implicit
            // nodes
            node->depth = node->depth - node->edge_length() + 1;
            node->end = node->start + 1;
          }
        }
        if(node->edge_length() > 1) {
          // count intermediate contexts
          if(node->end > nx) {
            nb_ctx += node->edge_length() - 2;
          } else {
            nb_ctx += node->edge_length() - 1;
          }
        }
        if(nb_sub < nb_vals) {
          // potential
          nb_ctx++;
        }
        // the sentinel does not count in the depth
        int real_depth = node->depth - (node->end > nx ? 1 : 0);
        if(real_depth > mdepth) {
          mdepth = real_depth;
        }
        return false;
      });
}

EdgeNode* EdgeNode::clone_prune(int min_counts,
                                int max_length,
                                double K,
                                int nb_vals,
                                int nx,
                                int& mdepth,
                                int& nb_ctx) const {
  struct State {};
  return dfs<EdgeNode*, State>(
      this,
      [&](const EdgeNode* node, const EdgeNode*, int key, State&,
          EdgeNode*& res) {
        res = nullptr;
        if(is_sentinel_key(key)) {
          // we ignore sentinel nodes
          return false;
        }
        if(node->total_count < min_counts) {
          // count based pruning
          return false;
        }
        if(node->depth > max_length) {
          // depth based pruning
          // we have to insert explicit nodes if a part of the edge is kept
          if(node->depth - node->edge_length() + 1 > max_length) {
            // nothing to keep
            return false;
          }
          // part of the edge should be kept
          // we do that by reducing the end counter
          // This depends on K. If K>0, we will never keep
          // implicit nodes, so we can directly set end to start+1 (and test for
          // criterion based prunability)
          // if K<=0, we may keep implicit nodes up to the maximum depth.
          // in any case, the node will have no children
          int allowance;
          if(K <= 0) {
            allowance = max_length - node->depth + node->edge_length();
          } else {
            if(node->parent != nullptr) {
              double crit =
                  kl_criterion(node->counts, node->total_count,
                               node->parent->counts, node->parent->total_count);
              if(crit < K) {
                // criterion based prune
                return false;
              }
            }
            allowance = 1;
          }
          EdgeNode* result = node->clone_no_relatives();
          result->end = node->start + allowance;
          result->depth = node->depth - node->edge_length() + allowance;
          if(result->depth > mdepth) {
            mdepth = result->depth;
          }
          nb_ctx += allowance;
          res = result;
          return false;
        }
        // recursive processing
        return true;
      },
      [&](const EdgeNode* node, State&, std::vector<EdgeNode*>& kids) {
        EdgeNode* result = node->clone_no_relatives();
        int nb_sub = 0;
        std::size_t k = 0;
        for(auto child = node->children.begin(); child != node->children.end();
            ++child) {
          EdgeNode* new_child = kids[k];
          k++;
          if(child->first >= 0 && new_child != nullptr) {
            result->children[child->first] = new_child;
            new_child->parent = result;
            nb_sub++;
          }
        }
        // we may still prune the node
        if(nb_sub == 0 && K > 0 && node->parent != nullptr) {
          // potential pruning
          double crit = kl_criterion(node->counts, node->total_count,
                                     node->parent->counts,
                                     node->parent->total_count);
          if(crit < K) {
            // prune
            delete result;
            return (EdgeNode*)nullptr;
          } else {
            // even if we do not prune, when nb_sub==0, we do not keep implicit
            // nodes
            result->depth = node->depth - node->edge_length() + 1;
            result->end = node->start + 1;
          }
        }
        if(result->edge_length() > 1) {
          // count intermediate contexts
          if(result->end > nx) {
            nb_ctx += result->edge_length() - 2;
          } else {
            nb_ctx += result->edge_length() - 1;
          }
        }
        if(nb_sub < nb_vals) {
          nb_ctx++;
        }
        // the sentinel does not count in the depth
        int real_depth = result->depth - (result->end > nx ? 1 : 0);
        if(real_depth > mdepth) {
          mdepth = real_depth;
        }
        return result;
      });
}

double EdgeNode::cutoff(std::set<double>& co) const {
  struct State {};
  return dfs<double, State>(
      this,
      [&](const EdgeNode*, const EdgeNode*, int key, State&, double& res) {
        // sentinel nodes are ignored (their result does not change the
        // maximum below)
        res = 0;
        return !is_sentinel_key(key);
      },
      [&](const EdgeNode* node, State&, std::vector<double>& kids) {
        double local_kl = 0;
        if(node->parent != nullptr) {
          local_kl = kl_criterion(node->counts, node->total_count,
                                  node->parent->counts,
                                  node->parent->total_count);
        }
        double max_kl_child = 0;
        for(double child_kl : kids) {
          if(child_kl > max_kl_child) {
            max_kl_child = child_kl;
          }
        }
        if(local_kl > max_kl_child) {
          co.insert(local_kl);
          return local_kl;
        } else {
          return max_kl_child;
        }
      });
}

int EdgeNode::flatten(const Rcpp::IntegerVector& x,
                      int nb_vals,
                      std::vector<Rcpp::IntegerVector>& tree_structure,
                      std::vector<Rcpp::IntegerVector>& tree_counts) const {
  struct State {
    int pos;
    int child_pos;
  };
  return dfs<int, State>(
      this,
      [&](const EdgeNode* node, const EdgeNode*, int key, State& st,
          int& res) {
        res = 0;
        if(is_sentinel_key(key)) {
          // sentinel nodes are not represented
          return false;
        }
        IntegerVector f_by = map_to_counts(node->counts, nb_vals - 1);
        st.pos = tree_structure.size();
        int the_end = node->end;
        if(the_end > x.size()) {
          // sentinel, no children
          the_end = x.size();
        }
        int sub_pos = st.pos;
        for(int i = node->start; i < the_end - 1; i++) {
          IntegerVector t_children(nb_vals, R_NaInt);
          tree_counts.push_back(f_by);
          t_children[x[i + 1]] = sub_pos + 2;    // +1 for R
          tree_structure.push_back(t_children);  // in position sub_pos
          sub_pos++;
        }
        if(node->children.size() > 0) {
          IntegerVector t_children(nb_vals, R_NaInt);
          tree_structure.push_back(t_children);
          tree_counts.push_back(f_by);
          st.child_pos = tree_structure.size() - 1;
          return true;
        } else {
          IntegerVector empty{};
          tree_structure.push_back(empty);
          tree_counts.push_back(f_by);
          res = st.pos + 1;  // +1 for R
          return false;
        }
      },
      [&](const EdgeNode* node, State& st, std::vector<int>& kids) {
        IntegerVector t_children(nb_vals, R_NaInt);
        std::size_t k = 0;
        for(auto child : node->children) {
          if(child.first >= 0) {
            t_children[child.first] = kids[k];
          }
          k++;
        }
        tree_structure[st.child_pos] = t_children;
        return st.pos + 1;  // +1 for R
      });
}

void EdgeNode::make_explicit(const Rcpp::IntegerVector& x) {
  struct State {};
  dfs<int, State>(
      this,
      [&](EdgeNode* node, EdgeNode*, int key, State&, int&) {
        if(is_sentinel_key(key)) {
          return false;
        }
        if(node->edge_length() > 1) {
          // insert explicit nodes (this changes the value associated to the
          // key of the node in the children of its parent, which does not
          // invalidate the traversal)
          int el = node->edge_length() - 1;
          int base_depth = node->parent->depth + 1;
          EdgeNode* previous = node->parent;
          int from = x[node->start];
          int pos = node->start;
          for(int i = 0; i < el; i++) {
            EdgeNode* new_node = new EdgeNode(previous, pos, pos + 1);
            previous->children[from] = new_node;
            new_node->total_count = node->total_count;
            new_node->depth = base_depth + i;
            if(node->counts != nullptr) {
              new_node->counts = new std::unordered_map<int, int>(
                  node->counts->begin(), node->counts->end());
            }
            if(node->positions != nullptr) {
              new_node->positions = new std::vector<int>(
                  node->positions->begin(), node->positions->end());
            }
            previous = new_node;
            pos++;
            if(pos < x.size()) {
              from = x[pos];
            } else {
              from = -1;  // sentinel
            }
          }
          node->start = node->end - 1;
          node->parent = previous;
          previous->children[from] = node;
        }
        return true;
      },
      [&](EdgeNode*, State&, std::vector<int>&) { return 0; });
}

void EdgeNode::compute_reverse(
    const Rcpp::IntegerVector& x,
    const std::unordered_map<int, EdgeNode*>* parent_map) {
  struct State {};
  dfs<int, State>(
      this,
      [&](EdgeNode* node, EdgeNode* parent, int key, State&, int&) {
        if(is_sentinel_key(key)) {
          return false;
        }
        const std::unordered_map<int, EdgeNode*>* p_map =
            parent == nullptr ? parent_map : parent->reverse;
        if(node->reverse != nullptr) {
          // the reverse links are recomputed
          delete node->reverse;
        }
        node->reverse = new std::unordered_map<int, EdgeNode*>{};
        if(node->start < x.size()) {
          for(auto prev : *p_map) {
            if(node->depth == prev.second->depth) {
              // full matching, maybe be increased
              auto child = prev.second->children.find(x[node->start]);
              if(child != prev.second->children.end()) {
                // success, we can extend the match
                (*(node->reverse))[prev.first] = child->second;
              } else {
                // nope
                (*(node->reverse))[prev.first] = prev.second;
              }
            } else {
              // partial matching, no luck
              (*(node->reverse))[prev.first] = prev.second;
            }
          }
        }
        return true;
      },
      [&](EdgeNode*, State&, std::vector<int>&) { return 0; });
}

int EdgeNode::count_full_nodes(int nb_vals) const {
  struct State {};
  return dfs<int, State>(
      this,
      [&](const EdgeNode*, const EdgeNode*, int key, State&, int& res) {
        res = 0;
        return !is_sentinel_key(key);
      },
      [&](const EdgeNode* node, State&, std::vector<int>& kids) {
        int local;
        if((int)node->children.size() == nb_vals) {
          local = 1;
        } else {
          local = 0;
        }
        for(int child_full : kids) {
          local += child_full;
        }
        return local;
      });
}

double EdgeNode::loglikelihood(int nb_vals) const {
  struct State {};
  return dfs<double, State>(
      this,
      [&](const EdgeNode*, const EdgeNode*, int key, State&, double& res) {
        res = 0;
        return !is_sentinel_key(key);
      },
      [&](const EdgeNode* node, State&, std::vector<double>& kids) {
        std::vector<int> lcounts(nb_vals, 0);
        for(auto count : *(node->counts)) {
          if(count.second > 0) {
            lcounts[count.first] = count.second;
          }
        }
        double ll = 0.0;
        std::size_t k = 0;
        for(auto child : node->children) {
          if(child.first >= 0) {
            ll += kids[k];
            for(auto count : *(child.second->counts)) {
              lcounts[count.first] -= count.second;
            }
          }
          k++;
        }
        for(int i = 0; i < nb_vals; i++) {
          if(lcounts[i] > 0) {
            ll += lcounts[i] *
                  log(((double)(*(node->counts))[i]) / node->total_count);
          }
        }
        return ll;
      });
}

EdgeNode* EdgeNode::clone_trim() const {
  struct State {};
  return dfs<EdgeNode*, State>(
      this,
      [&](const EdgeNode*, const EdgeNode*, int, State&, EdgeNode*& res) {
        res = nullptr;
        return true;
      },
      [&](const EdgeNode* node, State&, std::vector<EdgeNode*>& kids) {
        EdgeNode* result = node->clone_only_counts();
        std::size_t k = 0;
        for(auto child : node->children) {
          EdgeNode* new_child = kids[k];
          k++;
          new_child->parent = result;
          result->children[child.first] = new_child;
        }
        return result;
      });
}
