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
% An empty graphics array displays its size and the last part of its class name.
close all
f = figure('Visible', 'off');
L = plot([], []);
S = stairs(gca(), [], []);
G = gobjects(0, 1);
G0 = gobjects(0);
x = char(215);
header = @(dims, name) ['  ', dims, ' ', _('empty'), ' ', name, ' ', _('array'), '.', newline];
R = evalc('L');
asserts.isequal(R, [newline, 'L = ', newline, newline, header(['0', x, '1'], 'Line'), newline]);
R = evalc('disp(L)');
asserts.isequal(R, header(['0', x, '1'], 'Line'));
R = evalc('S');
asserts.istrue(contains(R, header(['0', x, '1'], 'Stair')));
R = evalc('G');
asserts.istrue(contains(R, header(['0', x, '1'], 'GraphicsPlaceholder')));
R = evalc('G0');
asserts.istrue(contains(R, header(['0', x, '0'], 'GraphicsPlaceholder')));
%=============================================================================
% Struct fields and cells name the class too, empty or not.
p = plot(1:3);
s = struct('h', L, 'g', G0, 'p', p);
R = evalc('s');
asserts.istrue(contains(R, ['h: [0', x, '1 Line]']));
asserts.istrue(contains(R, ['g: [0', x, '0 GraphicsPlaceholder]']));
asserts.istrue(contains(R, ['p: [1', x, '1 Line]']));
c = {L, G0, p};
R = evalc('c');
asserts.istrue(contains(R, ['{0', x, '1 Line}']));
asserts.istrue(contains(R, ['{0', x, '0 GraphicsPlaceholder}']));
asserts.istrue(contains(R, ['{1', x, '1 Line}']));
asserts.isfalse(contains(R, 'graphics_object'));
%=============================================================================
% Concatenating empty arrays keeps the class of the first graphics operand.
lineClass = 'nelson.graphics.chart.primitive.Line';
placeholderClass = 'nelson.graphics.GraphicsPlaceholder';
asserts.isequal(class([L; G]), lineClass);
asserts.isequal(class([G; L]), placeholderClass);
asserts.isequal(class([L, G]), lineClass);
asserts.isequal(size([L, G]), [0 2]);
asserts.isequal(class([L; S]), lineClass);
asserts.isequal(class([S; G]), 'nelson.graphics.chart.primitive.Stair');
asserts.isequal(class([G; S; L]), placeholderClass);
asserts.isequal(class([[]; L]), lineClass);
asserts.isequal(class([L; []]), lineClass);
asserts.isequal(class(cat(1, L, G)), lineClass);
asserts.isequal(class(vertcat(G, L)), placeholderClass);
asserts.isequal(class(horzcat(L, G0)), lineClass);
h = [];
h = [h; L];
asserts.isequal(class(h), lineClass);
h = gobjects(0);
h = [h; L];
asserts.isequal(class(h), placeholderClass);
%=============================================================================
% With elements, the elements decide: a shared class, or Graphics when they differ.
hold on
t = text(1, 1, 'a');
q = plot(2:4);
asserts.isequal(class([L; p]), lineClass);
asserts.isequal(class([G; p]), lineClass);
asserts.isequal(class([L; t]), 'nelson.graphics.primitive.Text');
asserts.isequal(class([p; q]), lineClass);
asserts.isequal(class([p, q]), lineClass);
asserts.isequal(class([p; t]), 'nelson.graphics.Graphics');
asserts.isequal(class([L; gobjects(1)]), placeholderClass);
%=============================================================================
close all
%=============================================================================
