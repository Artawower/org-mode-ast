import {
  NodeType,
  OrgChildrenList,
  OrgHandler,
  OrgNode,
} from '../../models/index.js';
import { AstBuilder } from '../ast-builder.js';
import { AstContext } from '../ast-context.js';
import { TokenIterator } from '../../tokenizer/index.js';

export class PropertiesHandler implements OrgHandler {
  private propertiesBeginNode: OrgNode;

  private readonly propertiesBegin = ':properties:';
  private readonly propertiesEnd = ':end:';

  constructor(
    _ctx: AstContext,
    private astBuilder: AstBuilder,
    private tokenIterator: TokenIterator
  ) {}

  public isPropertyKeyword(): boolean {
    const keyword = this.tokenIterator.currentValue.trim();
    return keyword.startsWith(':') && keyword.endsWith(':');
  }

  public isBlockPropertyKeyword(): boolean {
    const keyword = this.tokenIterator.currentValue;
    return keyword.startsWith(':') && !keyword.trim().endsWith(':');
  }

  public handle(): OrgNode {
    const keywordNode = this.astBuilder.createPropertyNode();
    this.astBuilder.attachToTree(keywordNode);

    const rawKeywordName = this.tokenIterator.currentValue.toLowerCase().trim();
    const isPropertyStartKeyword = rawKeywordName === this.propertiesBegin;

    if (isPropertyStartKeyword) {
      this.propertiesBeginNode = this.getPropertyDrawerStartNode(keywordNode);
      return keywordNode;
    }

    const isPropertyCloseKeyword = rawKeywordName === this.propertiesEnd;

    if (!isPropertyCloseKeyword || !this.propertiesBeginNode) {
      return keywordNode;
    }

    const propertyDrawerChildren =
      this.propertiesBeginNode.parent.children.getNodesBetweenPairs(
        this.propertiesBeginNode,
        null,
        true
      );

    const propertyDrawerNode = this.tryHandleEndOfProperties(
      propertyDrawerChildren
    );

    if (!propertyDrawerNode) {
      return keywordNode;
    }

    this.astBuilder.attachToTree(propertyDrawerNode);
    // propertyDrawerNode.calculateNodeProperties();

    return propertyDrawerNode;
  }

  private getPropertyDrawerStartNode(keywordNode: OrgNode): OrgNode {
    if (!keywordNode.prev?.is(NodeType.Indent)) {
      return keywordNode;
    }
    return keywordNode.prev;
  }

  private hasOnlyAllowedPrecedingSiblings(node: OrgNode): boolean {
    let current = node.prev;
    while (current) {
      if (
        current.isNot(
          NodeType.Planning,
          NodeType.NewLine,
          NodeType.Indent,
          NodeType.Property,
          NodeType.Clock,
          NodeType.PropertyDrawer
        )
      ) {
        return false;
      }
      current = current.prev;
    }
    return true;
  }

  public tryHandleEndOfProperties(
    propertyDrawerChildren: OrgChildrenList
  ): OrgNode {
    const firstChild = propertyDrawerChildren.first;

    const parentIsRoot = firstChild.parent.is(NodeType.Root);
    const parentIsHeadline =
      firstChild.parent.is(NodeType.Section) &&
      firstChild.parent.parent.is(NodeType.Headline);

    const isFirstHeadlineOrRootChild =
      this.hasOnlyAllowedPrecedingSiblings(firstChild) &&
      (parentIsRoot || parentIsHeadline);

    if (!isFirstHeadlineOrRootChild) {
      return null;
    }

    const propertyDrawerNode = this.astBuilder.createPropertyDrawerNode();

    this.astBuilder.lastNode = firstChild.prev ?? firstChild.parent;
    firstChild.parent.removeChildren(propertyDrawerChildren);
    propertyDrawerNode.addChildren(propertyDrawerChildren);

    return propertyDrawerNode;
  }
}
