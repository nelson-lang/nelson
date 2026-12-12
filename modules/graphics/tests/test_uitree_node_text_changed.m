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
% In an Editable tree the user may rename a node: its Text changes and
% NodeTextChangedFcn runs with Node, Text and PreviousText.
%=============================================================================
function test_uitree_node_text_changed()
  uf = uifigure('Visible', 'off');
  t = uitree(uf);
  n = uitreenode(t, 'Text', 'Apple');
  % not Editable: the page never offers to rename and a rename is ignored
  assert_isfalse(treeItem(uf).data.editableNodes);
  rename(t, n, 'Pear');
  assert_isequal(n.Text, 'Apple');
  %---------------------------------------------------------------------------
  t.Editable = 'on';
  assert_istrue(treeItem(uf).data.editableNodes);
  t.NodeTextChangedFcn = @(src, evt) assignin('base', 'node_text_event', evt);
  rename(t, n, 'Pear');
  assert_isequal(n.Text, 'Pear');
  drawnow();
  evt = evalin('base', 'node_text_event');
  assert_isequal(evt.Node, n);
  assert_isequal(evt.Text, 'Pear');
  assert_isequal(evt.PreviousText, 'Apple');
  assert_isequal(evt.EventName, 'NodeTextChanged');
  assert_isequal(evt.Source, t);
  %---------------------------------------------------------------------------
  % the same text is no change
  evalin('base', 'clear node_text_event');
  rename(t, n, 'Pear');
  drawnow();
  assert_isfalse(evalin('base', 'exist(''node_text_event'', ''var'') == 1'));
  % a checkbox tree too
  c = uitree(uf, 'checkbox', 'Editable', 'on');
  m = uitreenode(c, 'Text', 'One');
  rename(c, m, 'Two');
  assert_isequal(m.Text, 'Two');
  delete(uf);
end
%=============================================================================
function rename(tree, node, text)
  payload = jsonencode(struct('node', nelson.graphics.internal.webGraphicsHandle(node, 'number'), 'text', text));
  nelson.graphics.internal.webUicontrolAction(tree, 3, payload);
end
%=============================================================================
function item = treeItem(fig)
  s = jsondecode(nelson.graphics.internal.webDisplayList(fig));
  controls = s.controls;
  if ~iscell(controls)
    controls = num2cell(controls);
  end
  item = [];
  for k = 1:numel(controls)
    if strcmp(controls{k}.style, 'tree')
      item = controls{k};
    end
  end
end
%=============================================================================
