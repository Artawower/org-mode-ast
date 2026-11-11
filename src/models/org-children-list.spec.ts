import { OrgChildrenList } from './org-children-list.js';
import { OrgNode } from './org-node.js';
import { NodeType } from './types.js';

describe('Org children', () => {
  let children: OrgChildrenList;

  beforeEach(() => {
    children = new OrgChildrenList();
  });

  it('Should correct store children', () => {
    const firstOrgNode = new OrgNode({
      type: NodeType.Text,
      value: 'First node',
      start: 0,
      end: 10,
    });

    const secondOrgNode = new OrgNode({
      type: NodeType.Text,
      value: 'Second node',
      start: 10,
      end: 21,
    });

    children.push(firstOrgNode);
    children.push(secondOrgNode);
    expect(children.length).toBe(2);
    expect(children.get(0)?.toString()).toBe(firstOrgNode.toString());
    expect(children.get(1)?.toString()).toBe(secondOrgNode.toString());
  });

  it('Should correct implement spread operator', () => {
    const firstOrgNode = new OrgNode({
      type: NodeType.Text,
      value: 'First node',
      start: 0,
      end: 10,
    });

    const secondOrgNode = new OrgNode({
      type: NodeType.Text,
      value: 'Second node',
      start: 10,
      end: 21,
    });

    children.push(firstOrgNode);
    children.push(secondOrgNode);

    const array = [...children];
    expect(array[0].toString()).toBe(firstOrgNode.toString());
    expect(array[1].toString()).toBe(secondOrgNode.toString());
  });

  it('Should correct remove nodes', () => {
    const firstOrgNode = new OrgNode({
      type: NodeType.Text,
      value: 'First node',
    });

    const secondOrgNode = new OrgNode({
      type: NodeType.Text,
      value: 'Second node',
    });

    children.push(firstOrgNode);
    children.push(secondOrgNode);

    children.removeNodes([firstOrgNode]);
    expect(children.asArray()).toMatchInlineSnapshot(`
      [
        OrgNode {
          "_checked": undefined,
          "_level": undefined,
          "_ordered": undefined,
          "_properties": undefined,
          "_title": undefined,
          "end": 0,
          "safeCheckMode": false,
          "start": 0,
          "type": "text",
          "value": "Second node",
        },
      ]
    `);
  });

  it('Should correct extract nodes between two nodes', () => {
    const orgChildrenList = new OrgChildrenList();

    const firstOrgNode = new OrgNode({
      type: NodeType.Operator,
      value: '*',
    });
    const secondOrgNode = new OrgNode({
      type: NodeType.Text,
      value: 'First node',
    });

    const thirdOrgNode = new OrgNode({
      type: NodeType.Operator,
      value: '*',
    });

    orgChildrenList.push(firstOrgNode);
    orgChildrenList.push(secondOrgNode);
    orgChildrenList.push(thirdOrgNode);

    const extractedNodes = orgChildrenList.getNodesBetweenPairs(
      orgChildrenList.first,
      orgChildrenList.last
    );

    expect(extractedNodes.length).toBe(1);
    expect(extractedNodes.first.toString()).toMatchInlineSnapshot(`
      "text [0-0] ("First node")
      "
    `);
  });

  it('Should correct slice items', () => {
    const orgChildrenList = new OrgChildrenList();

    const firstOrgNode = new OrgNode({
      type: NodeType.Operator,
      value: '*',
    });
    const secondOrgNode = new OrgNode({
      type: NodeType.Text,
      value: 'First node',
    });

    const thirdOrgNode = new OrgNode({
      type: NodeType.Text,
      value: 'Third node',
    });

    const fourthNode = new OrgNode({
      type: NodeType.Operator,
      value: '*',
    });

    orgChildrenList.push(firstOrgNode);
    orgChildrenList.push(secondOrgNode);
    orgChildrenList.push(thirdOrgNode);
    orgChildrenList.push(fourthNode);

    const slicedNodes = orgChildrenList.slice(1, 3);

    expect(slicedNodes.length).toBe(2);
    expect(slicedNodes).toMatchInlineSnapshot(`
      OrgChildrenList {
        "header": OrgListChild {
          "next": OrgListChild {
            "prev": [Circular],
            "value": OrgNode {
              "_checked": undefined,
              "_level": undefined,
              "_ordered": undefined,
              "_properties": undefined,
              "_title": undefined,
              "end": 0,
              "safeCheckMode": false,
              "start": 0,
              "type": "text",
              "value": "Third node",
            },
          },
          "prev": null,
          "value": OrgNode {
            "_checked": undefined,
            "_level": undefined,
            "_ordered": undefined,
            "_properties": undefined,
            "_title": undefined,
            "end": 0,
            "safeCheckMode": false,
            "start": 0,
            "type": "text",
            "value": "First node",
          },
        },
        "length": 2,
        "tail": OrgListChild {
          "prev": OrgListChild {
            "next": [Circular],
            "prev": null,
            "value": OrgNode {
              "_checked": undefined,
              "_level": undefined,
              "_ordered": undefined,
              "_properties": undefined,
              "_title": undefined,
              "end": 0,
              "safeCheckMode": false,
              "start": 0,
              "type": "text",
              "value": "First node",
            },
          },
          "value": OrgNode {
            "_checked": undefined,
            "_level": undefined,
            "_ordered": undefined,
            "_properties": undefined,
            "_title": undefined,
            "end": 0,
            "safeCheckMode": false,
            "start": 0,
            "type": "text",
            "value": "Third node",
          },
        },
      }
    `);
  });

  it('Should remove node from children list after modification', () => {
    const d = new OrgNode({
      type: NodeType.List,
    });

    const e = new OrgNode({
      type: NodeType.Text,
      value: 'e',
    });

    const list = new OrgChildrenList(d, e);

    d.addChild(new OrgNode({ type: NodeType.Text, value: 'f' }));
    d.value = 'qewqwe';

    list.removeNodes([d]);

    expect(list.length).toBe(1);
    expect(Array.from(list)).toMatchInlineSnapshot(`
      [
        OrgNode {
          "_checked": undefined,
          "_level": undefined,
          "_ordered": undefined,
          "_properties": undefined,
          "_title": undefined,
          "end": 0,
          "safeCheckMode": false,
          "start": 0,
          "type": "text",
          "value": "e",
        },
      ]
    `);
  });

  it('Should return empty list with no sliced data', () => {
    const orgNode1 = new OrgNode({
      type: NodeType.Text,
      value: 'First node',
    });
    const orgNode2 = new OrgNode({
      type: NodeType.Text,
      value: 'Second node',
    });

    const childrenList = new OrgChildrenList(orgNode1, orgNode2);
    expect(childrenList.slice(1, -1).length).toBe(0);
  });

  it('Should slice with first start index', () => {
    const orgNode1 = new OrgNode({
      type: NodeType.Text,
      value: 'First node',
    });

    const orgNode2 = new OrgNode({
      type: NodeType.Text,
      value: 'Second node',
    });

    const childrenList = new OrgChildrenList(orgNode1, orgNode2);
    expect(childrenList.slice(1).length).toBe(1);
    expect(childrenList.slice(1).toString()).toMatchInlineSnapshot(`
      "

      text [0-0] ("Second node")

      -----------------"
    `);
  });

  it('Should replace nodes inside org children list', () => {
    const orgNode1 = new OrgNode({
      type: NodeType.Text,
      value: 'First node',
    });

    const orgNode2 = new OrgNode({
      type: NodeType.Text,
      value: 'Second node',
    });

    const orgNode3 = new OrgNode({
      type: NodeType.Text,
      value: 'Third node',
    });

    const childrenList = new OrgChildrenList(orgNode1, orgNode2, orgNode3);

    childrenList.replaceNodes(
      [orgNode2],
      new OrgNode({ type: NodeType.Text, value: 'New node' })
    );

    expect(childrenList.length).toBe(3);
    expect(childrenList.toString()).toMatchInlineSnapshot(`
      "

      text [0-0] ("First node")

      text [0-0] ("New node")

      text [0-0] ("Third node")

      -----------------"
    `);
  });

  it('Should reduce list of org children list', () => {
    const orgNode1 = new OrgNode({
      type: NodeType.Text,
      value: 'First node',
    });

    const orgNode2 = new OrgNode({
      type: NodeType.Text,
      value: 'Second node',
    });

    const orgNode3 = new OrgNode({
      type: NodeType.Text,
      value: 'Third node',
    });

    const childrenList = new OrgChildrenList(orgNode1, orgNode2, orgNode3);

    const someAccamulatedRes = childrenList.reduce(
      (acc, node) => acc + node.value,
      ''
    );
    expect(someAccamulatedRes).toMatchInlineSnapshot(
      `"First nodeSecond nodeThird node"`
    );
  });

  describe('removeNodes', () => {
    const createTextNodes = (count: number): OrgNode[] =>
      Array.from(
        { length: count },
        (_, index) => new OrgNode({ type: NodeType.Text, value: `n${index}` })
      );
    const listValues = (list: OrgChildrenList): string[] =>
      list.map((node) => node.value);

    it('should remove head, middle and tail nodes in one call', () => {
      const nodes = createTextNodes(5);
      nodes.forEach((node) => children.push(node));

      children.removeNodes([nodes[4], nodes[0], nodes[2]]);

      expect(listValues(children)).toEqual(['n1', 'n3']);
      expect(children.length).toBe(2);
      expect(children.first).toBe(nodes[1]);
      expect(children.last).toBe(nodes[3]);
    });

    it('should accept another children list as the nodes to remove', () => {
      const nodes = createTextNodes(3);
      nodes.forEach((node) => children.push(node));
      const removed = new OrgChildrenList();
      removed.push(nodes[1]);

      children.removeNodes(removed);

      expect(listValues(children)).toEqual(['n0', 'n2']);
    });

    it('should ignore nodes that are not in the list', () => {
      const nodes = createTextNodes(2);
      nodes.forEach((node) => children.push(node));
      const [foreignNode] = createTextNodes(1);

      children.removeNodes([foreignNode]);

      expect(listValues(children)).toEqual(['n0', 'n1']);
      expect(children.length).toBe(2);
    });

    it('should leave an empty list after removing every node', () => {
      const nodes = createTextNodes(3);
      nodes.forEach((node) => children.push(node));

      children.removeNodes(nodes);

      expect(children.length).toBe(0);
      expect(children.first).toBeUndefined();
      expect(children.last).toBeUndefined();
      expect(children.asArray()).toEqual([]);
    });
  });
});

