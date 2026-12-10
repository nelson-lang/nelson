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
f = figure('Visible', 'off');
p = plot(1:10, (1:10) .^ 2);
d1 = datatip(p, 3, 9);
d2 = datatip(p, 5, 25);
%=============================================================================
% one manager per figure, asked for without changing its mode
dcm = datacursormode(f);
assert_isequal(class(dcm), 'DataCursorObject');
assert_isequal(dcm.Figure, f);
assert_isequal(char(dcm.Enable), 'off');
assert_istrue(isequal(dcm, datacursormode(f)));
assert_isequal(dcm.SnapToDataVertex, 'on');
assert_isequal(dcm.DisplayStyle, 'datatip');
assert_isequal(dcm.Interpreter, 'tex');
assert_isequal(dcm.DefaultExportVarName, 'cursor_info');
assert_istrue(isempty(dcm.UpdateFcn));
%=============================================================================
% on, off and toggle
datacursormode(f, 'on');
assert_isequal(char(dcm.Enable), 'on');
datacursormode(f, 'toggle');
assert_isequal(char(dcm.Enable), 'off');
datacursormode(f, "toggle");
assert_isequal(char(dcm.Enable), 'on');
datacursormode(f, 'OFF');
assert_isequal(char(dcm.Enable), 'off');
datacursormode on
assert_isequal(char(dcm.Enable), 'on');
datacursormode
assert_isequal(char(dcm.Enable), 'off');
datacursormode(f);
assert_isequal(char(dcm.Enable), 'on');
dcm2 = datacursormode();
assert_isequal(char(dcm2.Enable), 'on');
% turning the mode off keeps the tips
datacursormode off
assert_isequal(numel(findall(f, 'Type', 'datatip')), 2);
%=============================================================================
% the tips of the figure, the newest first
info = getCursorInfo(dcm);
assert_isequal(size(info), [1 2]);
assert_isequal(fieldnames(info), {'Target'; 'Position'; 'DataIndex'});
assert_isequal(info(1).Position, [5 25]);
assert_isequal(info(1).DataIndex, 5);
assert_isequal(info(2).Position, [3 9]);
assert_isequal(info(2).DataIndex, 3);
assert_istrue(info(1).Target == p);
%=============================================================================
% removing every tip, then creating one on the first point of a chart
dcm.removeAllDataCursors();
assert_isequal(numel(findall(f, 'Type', 'datatip')), 0);
assert_isfalse(isgraphics(d1));
info = getCursorInfo(dcm);
assert_isequal(size(info), [0 0]);
assert_isequal(fieldnames(info), {'Target'; 'Position'; 'DataIndex'});
tip = dcm.createDatatip(p);
assert_isequal(get(tip, 'Type'), 'datatip');
assert_isequal([tip.X, tip.Y, tip.DataIndex], [1 1 1]);
removeDataCursor(dcm, tip);
assert_isequal(numel(findall(f, 'Type', 'datatip')), 0);
%=============================================================================
% a tip on a surface is placed in three dimensions
ax = axes(f);
Z = peaks(5);
s = surf(ax, Z);
datatip(s, 2, 1, Z(1, 2));
info = getCursorInfo(dcm);
assert_isapprox(info(1).Position, [2 1 Z(1, 2)], 1e-12);
%=============================================================================
% errors
msg = [_('Invalid input argument at position 2.'), newline, _('Value must be member of the compared value.')];
assert_checkerror('datacursormode(f, ''bad'')', msg);
assert_checkerror('datacursormode(f, 3)', _('Option must be ''on'', ''off'' or ''toggle''.'));
assert_checkerror('datacursormode(3, ''on'')', _('First argument must be a figure handle.'));
assert_checkerror('removeDataCursor(dcm, p)', _('A data tip is expected.'));
g = figure('Visible', 'off');
q = plot(1:3);
other = datatip(q, 2, 2);
assert_checkerror('removeDataCursor(dcm, other)', _('The data tip belongs to another figure.'));
assert_checkerror('dcm.createDatatip(q)', _('A chart of the figure is expected.'));
close(g);
close(f);
%=============================================================================
