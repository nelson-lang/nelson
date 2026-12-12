%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% empty values keep the shape and class of the reference
p = piechart(figure('Visible', 'off'), [1 2 3]);
assert_isequal(size(p.ExplodedWedges), [1 0]);
assert_isequal(size(p.CategoryCounts), [1 0]);
assert_istrue(isa(p.ExplodedWedges, 'double'));
d = donutchart(figure('Visible', 'off'), [1 2]);
assert_isequal(size(d.ExplodedWedges), [1 0]);
assert_isequal(size(d.CategoryCounts), [1 0]);
%=============================================================================
f = figure('Visible', 'off');
bg = uibuttongroup(f);
assert_isequal(class(bg.Buttons), 'double');
assert_isequal(size(bg.Buttons), [0 0]);
b = uicontrol(bg, 'Style', 'radiobutton');
assert_isequal(numel(bg.Buttons), 1);
delete(b);
assert_isequal(class(bg.Buttons), 'double');
%=============================================================================
uf = uifigure('Visible', 'off');
t = uitree(uf);
assert_isequal(class(t.SelectedNodes), 'double');
assert_isequal(size(t.SelectedNodes), [0 0]);
n = uitreenode(t, 'Text', 'a');
t.SelectedNodes = n;
assert_isequal(t.SelectedNodes, n);
t.SelectedNodes = [];
assert_isequal(class(t.SelectedNodes), 'double');
tb = uitable(uf);
assert_isequal(size(tb.ColumnFormat), [0 0]);
assert_istrue(iscell(tb.ColumnFormat));
%=============================================================================
% a uicontrol and a uitable hold no object: Children is an empty handle array
c = uicontrol(f);
assert_isequal(class(c.Children), 'handle');
assert_isequal(size(c.Children), [0 0]);
assert_istrue(isempty(get(c, 'Children')));
tf = uitable(f);
assert_isequal(class(tf.Children), 'handle');
assert_isequal(size(tf.Children), [0 0]);
p = uipanel(f);
assert_isequal(class(p.Children), 'nelson.graphics.GraphicsPlaceholder');
assert_istrue(any(allchild(f) == c));
assert_istrue(any(findall(f) == tf));
%=============================================================================
delete(uf);
close all
%=============================================================================
