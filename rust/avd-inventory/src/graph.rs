// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use std::collections::HashMap;
use std::collections::HashSet;

use indexmap::IndexMap;

use crate::FragmentId;
use crate::staged::ResolverId;

pub(crate) type StepId = usize;

#[derive(Debug)]
pub(crate) struct Step {
    pub parent: Option<StepId>,
    pub fragment: FragmentId,
    pub children: usize,
}

#[derive(Debug, Default)]
pub(crate) struct MergeGraph {
    pub steps: Vec<Step>,
    pub devices: IndexMap<String, StepId>,
}

impl MergeGraph {
    pub(crate) fn add(&mut self, fragment: FragmentId, devices: &[String]) {
        let mut seen = HashSet::new();
        let mut successors = HashMap::new();
        for device in devices {
            if !seen.insert(device.as_str()) {
                continue;
            }
            let parent = self.devices.get(device).copied();
            let next = *successors
                .entry(parent)
                .or_insert_with(|| self.push_step(parent, fragment));
            if let Some(head) = self.devices.get_mut(device) {
                *head = next;
            } else {
                self.devices.insert(device.clone(), next);
            }
        }
    }

    fn push_step(&mut self, parent: Option<StepId>, fragment: FragmentId) -> StepId {
        let id = self.steps.len();
        self.steps.push(Step {
            parent,
            fragment,
            children: 0,
        });
        if let Some(parent) = parent.and_then(|parent| self.steps.get_mut(parent)) {
            parent.children += 1;
        }
        id
    }

    /// Drop fragments with empty projections and reuse identical remaining histories.
    #[allow(
        clippy::indexing_slicing,
        reason = "Parents precede their children in the original graph"
    )]
    pub(crate) fn project(&self, has_selectors: impl Fn(FragmentId) -> bool) -> Self {
        let mut projected = Self::default();
        let mut steps = Vec::with_capacity(self.steps.len());
        let mut successors = HashMap::new();
        for step in &self.steps {
            let parent = step.parent.and_then(|id| steps[id]);
            steps.push(if has_selectors(step.fragment) {
                Some(
                    *successors
                        .entry((parent, step.fragment))
                        .or_insert_with(|| projected.push_step(parent, step.fragment)),
                )
            } else {
                parent
            });
        }
        projected.devices.extend(
            self.devices
                .iter()
                .filter_map(|(device, head)| steps[*head].map(|head| (device.clone(), head))),
        );
        projected
    }

    /// Share a full merge step only across devices using the same resolver.
    #[allow(
        clippy::indexing_slicing,
        reason = "Device heads and their parents index the original graph"
    )]
    pub(crate) fn scoped(
        &self,
        resolver_for: impl Fn(&str) -> ResolverId,
    ) -> (Self, Vec<ResolverId>) {
        let mut scoped = Self::default();
        let mut contexts = Vec::new();
        let mut known = HashMap::new();
        let mut pending = Vec::new();
        for (device, head) in &self.devices {
            let context = resolver_for(device);
            let mut cursor = Some(*head);
            let mut parent = None;
            while let Some(id) = cursor {
                if let Some(&existing) = known.get(&(id, context)) {
                    parent = Some(existing);
                    break;
                }
                pending.push(id);
                cursor = self.steps[id].parent;
            }
            for id in pending.drain(..).rev() {
                let scoped_id = scoped.push_step(parent, self.steps[id].fragment);
                contexts.push(context);
                known.insert((id, context), scoped_id);
                parent = Some(scoped_id);
            }
            if let Some(scoped_head) = parent {
                scoped.devices.insert(device.clone(), scoped_head);
            }
        }
        (scoped, contexts)
    }
}
