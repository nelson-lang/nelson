%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% A checkbox tree checks the descendants of a checked node, and a node whose children
% are all checked; the nodes given keep their order. Checking or unchecking a box
% updates CheckedNodes and runs CheckedNodesChangedFcn.
%=============================================================================
function test_uitree_checked_nodes()
  global CHECK_EVENTS
  CHECK_EVENTS = {};
  uf = uifigure('Visible', 'off');
  t = uitree(uf, 'checkbox');
  p = uitreenode(t, 'Text', 'P');
  a = uitreenode(p, 'Text', 'A');
  b = uitreenode(p, 'Text', 'B');
  q = uitreenode(t, 'Text', 'Q');
  assert_istrue(isempty(t.CheckedNodes));
  t.CheckedNodes = p;
  assert_isequal(node_texts(t.CheckedNodes), {'P', 'A', 'B'});
  t.CheckedNodes = a;
  assert_isequal(node_texts(t.CheckedNodes), {'A'});
  t.CheckedNodes = [a b];
  assert_isequal(node_texts(t.CheckedNodes), {'A', 'B', 'P'});
  t.CheckedNodes = [a q];
  assert_isequal(node_texts(t.CheckedNodes), {'A', 'Q'});
  t.CheckedNodes = [b a];
  assert_isequal(node_texts(t.CheckedNodes), {'B', 'A', 'P'});
  t.CheckedNodes = [];
  assert_istrue(isempty(t.CheckedNodes));
  assert_checkerror('t.CheckedNodes = uf;', 'CheckedNodes must be empty or nodes of this tree.');
  %---------------------------------------------------------------------------
  % a node added under a checked node is checked; a deleted node leaves the list
  t.CheckedNodes = p;
  c = uitreenode(p, 'Text', 'C');
  drawnow();
  assert_isequal(node_texts(t.CheckedNodes), {'P', 'A', 'B', 'C'});
  delete(c);
  drawnow();
  assert_isequal(node_texts(t.CheckedNodes), {'P', 'A', 'B'});
  %---------------------------------------------------------------------------
  % the user unchecks a child: its parent is unchecked too
  t.CheckedNodesChangedFcn = @(src, evt) log_check(evt);
  assert_istrue(nelson.graphics.internal.uicomponentEvent(t, 'uncheck', a));
  assert_isequal(node_texts(t.CheckedNodes), {'B'});
  % checking the last unchecked child checks the parent
  assert_istrue(nelson.graphics.internal.uicomponentEvent(t, 'check', a));
  assert_isequal(node_texts(t.CheckedNodes), {'B', 'A', 'P'});
  % no change, no callback
  assert_isfalse(nelson.graphics.internal.uicomponentEvent(t, 'check', a));
  assert_istrue(nelson.graphics.internal.uicomponentEvent(t, 'check', q));
  for k = 1:8
    drawnow();
  end
  assert_isequal(numel(CHECK_EVENTS), 3);
  assert_isequal(CHECK_EVENTS{1}, 'B|P,A,B|B|A,B');
  assert_isequal(CHECK_EVENTS{2}, 'B,A,P|B|B,A|B');
  assert_isequal(CHECK_EVENTS{3}, 'B,A,P,Q|B,A,P|B,A,Q|B,A');
  delete(uf);
  clear global CHECK_EVENTS
end
%=============================================================================
function texts = node_texts(nodes)
  texts = cell(1, numel(nodes));
  for k = 1:numel(nodes)
    texts{k} = nodes(k).Text;
  end
end
%=============================================================================
function log_check(evt)
  global CHECK_EVENTS
  CHECK_EVENTS{end + 1} = strjoin({strjoin(node_texts(evt.CheckedNodes), ','), ...
    strjoin(node_texts(evt.PreviousCheckedNodes), ','), ...
    strjoin(node_texts(evt.LeafCheckedNodes), ','), ...
    strjoin(node_texts(evt.PreviousLeafCheckedNodes), ',')}, '|');
end
%=============================================================================
