#ifndef DFS_H
#define DFS_H
#include <climits>
#include <vector>

// Iterative depth first traversal of a tree of EdgeNode (or const EdgeNode).
//
// Suffix trees can be as deep as the longest repeat of the original sequence,
// so recursive traversals may overflow the C stack. This function replaces a
// recursion of the form
//
//   Result f(node, parent, key) {
//     State st;
//     Result res;
//     if(!enter(node, parent, key, st, res)) return res;
//     std::vector<Result> kids;
//     for(child in node->children)
//       kids.push_back(f(child.second, node, child.first));
//     return leave(node, st, kids);
//   }
//
// with an explicit stack. The nodes are reached in the same order as in the
// recursion (children in the iteration order of the children map), so that
// side effects of enter and leave occur in the same order.
//
// - enter(node, parent, key, st, res) is called when the node is reached
//   (parent is the node from which it is reached, nullptr for the starting
//   node, and key is the key of the node in the children map of its parent,
//   INT_MIN for the starting node).
//   It returns true to visit the children of the node. Otherwise, res must be
//   set to the result of the node.
// - leave(node, st, kids) is called after the visit of all the children (only
//   if enter returned true), with the results of the children in iteration
//   order. It returns the result of the node.
//
// A key is a sentinel key when it is negative and not INT_MIN (see
// is_sentinel_key).
//
// The children map of a node must not be structurally modified between the
// calls to enter and leave for this node (modifications in leave are allowed).
template <typename Result, typename State, typename NodePtr, typename Enter,
          typename Leave>
Result dfs(NodePtr root, Enter enter, Leave leave) {
  using Iterator = decltype(root->children.begin());
  struct Frame {
    NodePtr node;
    Iterator it;
    State st;
    std::vector<Result> kids;
  };
  std::vector<Frame> stack;
  Result res{};
  {
    State st{};
    if(!enter(root, nullptr, INT_MIN, st, res)) {
      return res;
    }
    stack.push_back(Frame{root, root->children.begin(), st, {}});
  }
  while(true) {
    Frame& top = stack.back();
    if(top.it != top.node->children.end()) {
      NodePtr child = top.it->second;
      int key = top.it->first;
      ++top.it;
      State st{};
      Result child_res{};
      if(enter(child, top.node, key, st, child_res)) {
        // top may be invalidated by push_back
        stack.push_back(Frame{child, child->children.begin(), st, {}});
      } else {
        top.kids.push_back(child_res);
      }
    } else {
      Result node_res = leave(top.node, top.st, top.kids);
      stack.pop_back();
      if(stack.empty()) {
        return node_res;
      }
      stack.back().kids.push_back(node_res);
    }
  }
}

inline bool is_sentinel_key(int key) {
  return key < 0 && key != INT_MIN;
}

#endif
