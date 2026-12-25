//! Graphs of definitions.

use smear_compiler::graphqlx::DefId;

/// The strongly connected component of each definition of `nodes`, by its id, in the graph whose edges
/// `edges` hold for each of the `count` definitions: Tarjan's, iterative, in O(V + E).
pub(crate) fn components(count: usize, nodes: &[DefId], edges: &[Vec<DefId>]) -> Vec<u32> {
  const UNVISITED: u32 = u32::MAX;
  let mut index_of = vec![UNVISITED; count];
  let mut lowlink = vec![0u32; count];
  let mut on_stack = vec![false; count];
  let mut tarjan_stack: Vec<usize> = Vec::new();
  let mut scc_id = vec![UNVISITED; count];
  let mut next_index = 0u32;
  let mut next_scc = 0u32;
  let mut dfs: Vec<(usize, usize)> = Vec::new();

  for &start_def in nodes {
    let start = start_def.get() as usize;
    if index_of[start] != UNVISITED {
      continue;
    }
    index_of[start] = next_index;
    lowlink[start] = next_index;
    next_index += 1;
    tarjan_stack.push(start);
    on_stack[start] = true;
    dfs.push((start, 0));

    while let Some((v, edge_idx)) = dfs.last().copied() {
      #[cfg(test)]
      crate::steps::tick();
      let targets = &edges[v];
      if edge_idx < targets.len() {
        dfs.last_mut().expect("non-empty DFS stack").1 = edge_idx + 1;
        let w = targets[edge_idx].get() as usize;
        if w >= count {
          continue;
        }
        if index_of[w] == UNVISITED {
          index_of[w] = next_index;
          lowlink[w] = next_index;
          next_index += 1;
          tarjan_stack.push(w);
          on_stack[w] = true;
          dfs.push((w, 0));
        } else if on_stack[w] {
          lowlink[v] = lowlink[v].min(index_of[w]);
        }
      } else {
        if lowlink[v] == index_of[v] {
          let id = next_scc;
          next_scc += 1;
          while let Some(member) = tarjan_stack.pop() {
            on_stack[member] = false;
            scc_id[member] = id;
            if member == v {
              break;
            }
          }
        }
        dfs.pop();
        if let Some(&(parent, _)) = dfs.last() {
          lowlink[parent] = lowlink[parent].min(lowlink[v]);
        }
      }
    }
  }

  scc_id
}
