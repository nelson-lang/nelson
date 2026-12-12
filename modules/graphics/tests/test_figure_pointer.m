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
close all
f = figure('Visible', 'off');
asserts.isequal(f.Pointer, 'arrow');
asserts.isequal(size(f.PointerShapeCData), [16 16]);
asserts.isequal(f.PointerShapeHotSpot, [1 1]);
% the values, kept in lower case
values = set(f, 'Pointer');
asserts.isequal(numel(values), 17);
asserts.istrue(any(strcmp(values, 'hand')));
f.Pointer = 'HAND';
asserts.isequal(f.Pointer, 'hand');
asserts.isequal(get(f, 'Pointer'), 'hand');
choices = strjoin(strcat('''', values(:)', ''''), ', ');
asserts.checkerror('set(f, ''Pointer'', ''bad'');', getString(message('Nelson:graphics:invalidEnumeration', choices)));
%=============================================================================
% the hot spot is a pixel of a 32-by-32 shape at most
f.PointerShapeHotSpot = [2.5 3];
asserts.isequal(f.PointerShapeHotSpot, [2.5 3]);
msg = getString(message('Nelson:graphics:invalidPointerHotSpot'));
asserts.checkerror('set(f, ''PointerShapeHotSpot'', [0 0]);', msg);
asserts.checkerror('set(f, ''PointerShapeHotSpot'', [40 40]);', msg);
asserts.checkerror('set(f, ''PointerShapeHotSpot'', [1 2 3]);', msg);
shapeMsg = getString(message('Nelson:graphics:invalidPointerShape'));
asserts.checkerror('set(f, ''PointerShapeCData'', ones(8));', shapeMsg);
%=============================================================================
% the window is told the pointer that is not the arrow
f.Pointer = 'arrow';
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
asserts.isfalse(isfield(list, 'pointer'));
f.Pointer = 'fleur';
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
asserts.isequal(list.pointer, 'fleur');
% a custom shape: a character per pixel, row by row
shape = NaN(16);
shape(3, 2:5) = 1;
shape(4, 1) = 2;
set(f, 'PointerShapeCData', shape, 'PointerShapeHotSpot', [3 4], 'Pointer', 'custom');
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
p = list.pointer;
asserts.isequal(p.name, 'custom');
asserts.isequal(p.size, 16);
asserts.isequal(p.hotSpot(:)', [3 4]);
asserts.isequal(numel(p.data), 256);
asserts.isequal(p.data(2 * 16 + (2:5)), '1111');
asserts.isequal(p.data(3 * 16 + 1), '2');
asserts.isequal(sum(p.data ~= '0'), 5);
close all
%=============================================================================
