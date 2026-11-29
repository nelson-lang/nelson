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
% Application data belongs to its object: it goes with it, and a new figure that takes the
% number of a closed one starts without its data.
%=============================================================================
f = figure('Visible', 'off');
number = f.Number;
setappdata(f, 'value', 42);
asserts.isequal(getappdata(f, 'value'), 42);
close(f);
f = figure(number);
set(f, 'Visible', 'off');
asserts.isfalse(isappdata(f, 'value'));
asserts.isequal(getappdata(f, 'value'), []);
ax = axes('Parent', f);
setappdata(ax, 'value', 'axes data');
asserts.istrue(isappdata(ax, 'value'));
delete(ax);
ax = axes('Parent', f);
asserts.isfalse(isappdata(ax, 'value'));
close(f);
