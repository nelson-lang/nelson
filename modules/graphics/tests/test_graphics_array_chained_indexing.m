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
% A property of a graphics array gives one value per element: indexing it
% further, as a.XLim(1) or a.Parent.Visible, is an error.
%=============================================================================
msg = _('Indexing followed by further indexing must produce exactly one value.');
id = 'Nelson:interpreter:chainedIndexingSingleValue';
f = figure('Visible', 'off');
ax1 = axes(f);
ax2 = axes(f);
ax2.XLim = [5 6];
a = [ax1, ax2];
%=============================================================================
asserts.checkerror('x = a.XLim(1);', msg, id);
asserts.checkerror('a.XLim(1)', msg, id);
asserts.checkerror('x = a.Parent.Visible;', msg, id);
asserts.isequal(a(2).XLim(2), 6);
asserts.isequal([a.XLim], [0 1 5 6]);
asserts.isequal(eval('[a.XLim]'), [0 1 5 6]); %#ok<NLS0022>
%=============================================================================
close(f);
%=============================================================================
