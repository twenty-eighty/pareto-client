import assert from "node:assert/strict";
import test from "node:test";

import { SortIndex, contactIndexKeys } from "./sort-index.ts";

function fakeStore() {
  const nodes = new Map<string, { ciphertext: string; version: number }>();
  const roots = new Map<string, { node_id: string; generation: number }>();
  const runs = new Map<string, string[]>();
  let token: string | null = null;
  let lockedUntil = 0;

  const key = (field: string, nodeId: string) => `${field}:${nodeId}`;
  const locked = () => Boolean(token) || Date.now() < lockedUntil;

  return {
    lockFor(ms: number) {
      lockedUntil = Date.now() + ms;
    },
    async acquireLease() {
      if (locked()) throw new Error('HTTP 409 Conflict: {"error":"sort index is locked"}');
      token = "lease-token";
      return { token, expires_at: "2099-01-01T00:00:00Z" };
    },
    async releaseLease(next: string) {
      if (token && token !== next) throw new Error("sort index is locked");
      token = null;
    },
    async getRoot(field: string) {
      return roots.get(field) ?? null;
    },
    async putRoot(field: string, nodeId: string, expectedGeneration: number) {
      if (locked()) throw new Error('HTTP 409 Conflict: {"error":"sort index is locked"}');
      const current = roots.get(field);
      const generation = current?.generation ?? 0;
      if (generation !== expectedGeneration) throw new Error('HTTP 409 Conflict: {"error":"conflict"}');
      const root = { node_id: nodeId, generation: generation + 1 };
      roots.set(field, root);
      return root;
    },
    async getNode(field: string, nodeId: string) {
      return nodes.get(key(field, nodeId)) ?? null;
    },
    async putNode(field: string, nodeId: string, ciphertext: string, expectedVersion: number) {
      if (locked()) throw new Error('HTTP 409 Conflict: {"error":"sort index is locked"}');
      const current = nodes.get(key(field, nodeId));
      if (expectedVersion === 0) {
        if (current) throw new Error('HTTP 409 Conflict: {"error":"conflict"}');
        nodes.set(key(field, nodeId), { ciphertext, version: 1 });
        return { version: 1 };
      }
      if (!current || current.version !== expectedVersion) {
        throw new Error('HTTP 409 Conflict: {"error":"conflict"}');
      }
      nodes.set(key(field, nodeId), { ciphertext, version: expectedVersion + 1 });
      return { version: expectedVersion + 1 };
    },
    async writeNodes(field: string, batch: { node_id: string; ciphertext: string }[]) {
      for (const node of batch) {
        const id = key(field, node.node_id);
        if (nodes.has(id)) throw new Error("conflict");
        nodes.set(id, { ciphertext: node.ciphertext, version: 1 });
      }
    },
    async writeRuns(field: string, ciphertexts: string[], _token: string, append = false) {
      const existing = append ? runs.get(field) ?? [] : [];
      runs.set(field, existing.concat(ciphertexts));
    },
    async listRuns(field: string) {
      return (runs.get(field) ?? []).map((ciphertext, seq) => ({ seq, ciphertext }));
    },
    async commit(field: string, _token: string, rootNodeId: string | null, nodeIds: string[]) {
      const keep = new Set(nodeIds.map((id) => key(field, id)));
      for (const id of [...nodes.keys()]) {
        if (id.startsWith(`${field}:`) && !keep.has(id)) nodes.delete(id);
      }
      runs.set(field, []);
      if (!rootNodeId) {
        roots.delete(field);
        return null;
      }
      const root = { node_id: rootNodeId, generation: (roots.get(field)?.generation ?? 0) + 1 };
      roots.set(field, root);
      return root;
    },
  };
}

function person(id: string, extra: Record<string, unknown> = {}) {
  return {
    id,
    firstName: id,
    lastName: "Ng",
    email: `${id}@example.com`,
    dnd: false,
    ...extra,
  };
}

test("unsubscribe upsert waits out a sort-index lock instead of failing after a few conflicts", async () => {
  const store = fakeStore();
  const index = new SortIndex(store, "salt", { capacity: 4, padBytes: 8192, runSize: 10 });
  const contacts = [person("ada"), person("bea"), person("cara")];
  await index.rebuild(async (page) => {
    if (page > 1) return { entries: [], more: false };
    return {
      entries: contacts.map((contact) => ({ id: contact.id, keys: contactIndexKeys(contact) })),
      more: false,
    };
  });

  store.lockFor(2_500);
  const previous = contactIndexKeys(contacts[0]);
  const next = contactIndexKeys({ ...contacts[0], dnd: true, dateunsub: 1_700_000_200, dateUnsubscription: null });
  await index.upsert(contacts[0].id, next, previous);

  const page = await index.page("unsubscribe_date", 1, 10, "asc");
  assert.equal(page.ids[0], "ada");
});

test("an unsubscribe upsert waits for an in-flight rebuild instead of writing through the lease", async () => {
  const store = fakeStore();
  const index = new SortIndex(store, "salt", { capacity: 4, padBytes: 8192, runSize: 10 });
  const contacts = [person("ada"), person("bea"), person("cara")];
  await index.rebuild(async (page) => {
    if (page > 1) return { entries: [], more: false };
    return {
      entries: contacts.map((contact) => ({ id: contact.id, keys: contactIndexKeys(contact) })),
      more: false,
    };
  });

  let releaseRebuild: (() => void) | undefined;
  const rebuildGate = new Promise<void>((resolve) => {
    releaseRebuild = resolve;
  });

  const rebuilding = index.rebuild(async (page) => {
    if (page > 1) return { entries: [], more: false };
    await rebuildGate;
    return {
      entries: contacts.map((contact) => ({ id: contact.id, keys: contactIndexKeys(contact) })),
      more: false,
    };
  });

  const previous = contactIndexKeys(contacts[0]);
  const next = contactIndexKeys({ ...contacts[0], dnd: true, dateunsub: 1_700_000_300, dateUnsubscription: null });
  const upserting = index.upsert(contacts[0].id, next, previous);
  releaseRebuild?.();
  await Promise.all([rebuilding, upserting]);

  const page = await index.page("unsubscribe_date", 1, 10, "asc");
  assert.equal(page.ids[0], "ada");
});
