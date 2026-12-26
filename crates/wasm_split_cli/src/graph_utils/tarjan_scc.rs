use crate::dep_graph::{DepGraph, NodeId};

/// The index of a strongly connected component, in `0..component_count()`.
///
/// A component always has a higher number than the components it depends on.
pub type SccId = u32;

/// Tarjan's algorithm to find strongly connected components, in one or more searches that each
/// start at some root.
pub struct SccSearch<'g> {
    graph: &'g DepGraph,
    /// One more than the component of each node, or 0 as long as it is not known.
    components: Vec<u32>,
    /// The order in which the nodes were discovered, starting from 1, or 0 for the other nodes.
    discovered: Vec<u32>,
    next_discovery: u32,
    /// The nodes of all components, one component after the other.
    members: Vec<NodeId>,
    /// Where each component ends in `members`.
    ends: Vec<usize>,
}

/// A node with some dependencies that are not explored yet.
struct Frame {
    node: NodeId,
    next_dependency: usize,
    lowlink: u32,
}

impl<'g> SccSearch<'g> {
    pub fn new(graph: &'g DepGraph) -> Self {
        let count = graph.ids.count();
        Self {
            graph,
            components: vec![0; count],
            discovered: vec![0; count],
            next_discovery: 1,
            members: vec![],
            ends: vec![],
        }
    }

    /// Explore everything reachable from the root, and return the component of the root.
    pub fn explore(&mut self, root: NodeId) -> SccId {
        if let Some(component) = self.component_of(root) {
            return component;
        }
        // The nodes that are discovered, but not in a component yet.
        let mut stack = vec![];
        let mut frames = vec![self.discover(root, &mut stack)];
        while let Some(frame) = frames.last_mut() {
            let dependencies = self.graph.dependencies(frame.node);
            if let Some(&dependency) = dependencies.get(frame.next_dependency) {
                frame.next_dependency += 1;
                let discovered = self.discovered[dependency as usize];
                if discovered == 0 {
                    frames.push(self.discover(dependency, &mut stack));
                } else if self.components[dependency as usize] == 0 {
                    frame.lowlink = frame.lowlink.min(discovered);
                }
                continue;
            }

            let &mut Frame { node, lowlink, .. } = frame;
            frames.pop();
            if let Some(parent) = frames.last_mut() {
                parent.lowlink = parent.lowlink.min(lowlink);
            }
            if lowlink == self.discovered[node as usize] {
                self.finish_component(node, &mut stack);
            }
        }
        // The root is the last node to finish.
        self.component_count() as SccId - 1
    }

    fn discover(&mut self, node: NodeId, stack: &mut Vec<NodeId>) -> Frame {
        let discovered = self.next_discovery;
        self.next_discovery += 1;
        self.discovered[node as usize] = discovered;
        stack.push(node);
        Frame {
            node,
            next_dependency: 0,
            lowlink: discovered,
        }
    }

    /// Everything on the stack down to the first discovered node is a component.
    fn finish_component(&mut self, first: NodeId, stack: &mut Vec<NodeId>) {
        let component = self.ends.len() as SccId;
        while let Some(member) = stack.pop() {
            self.components[member as usize] = component + 1;
            self.members.push(member);
            if member == first {
                break;
            }
        }
        self.ends.push(self.members.len());
    }

    /// The number of components found so far.
    pub fn component_count(&self) -> usize {
        self.ends.len()
    }

    /// The component of a node, or `None` if the node has not been explored.
    pub fn component_of(&self, node: NodeId) -> Option<SccId> {
        self.components[node as usize].checked_sub(1)
    }

    pub fn members_of(&self, component: SccId) -> &[NodeId] {
        let index = component as usize;
        let start = index.checked_sub(1).map_or(0, |before| self.ends[before]);
        &self.members[start..self.ends[index]]
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_small_graph() {
        let graph = DepGraph::of_functions(
            101,
            &[
                (0, 1),
                (0, 2),
                (1, 2),
                (2, 1),
                (2, 5),
                (3, 5),
                (5, 6),
                (6, 7),
                (7, 5),
                (99, 100),
                (100, 99),
            ],
        );
        let mut search = SccSearch::new(&graph);
        let roots = [0, 3].map(|root| search.explore(root));

        let members = |component| {
            let mut members = search.members_of(component).to_vec();
            members.sort();
            members
        };
        let inner_12 = search.component_of(1).unwrap();
        let inner_567 = search.component_of(5).unwrap();
        assert_eq!(members(roots[0]), [0]);
        assert_eq!(members(roots[1]), [3]);
        assert_eq!(members(inner_12), [1, 2]);
        assert_eq!(members(inner_567), [5, 6, 7]);
        // 99 and 100 are not reachable.
        assert_eq!(search.component_count(), 4);
        assert_eq!(search.component_of(99), None);

        // Components have a higher number than their dependencies.
        assert!(roots[0] > inner_12);
        assert!(inner_12 > inner_567);
        assert!(roots[1] > inner_567);
    }
}
