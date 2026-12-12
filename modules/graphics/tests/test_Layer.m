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
ax = axes('Parent', f);
plot(ax, 1:10, 1:10);
grid(ax, 'on');
%=============================================================================
% default Layer is 'bottom': the grid is drawn under the data line
assert_isequal(char(ax.Layer), 'bottom');
% The primitives are in drawing order; the cameras before them also name the grid color.
dl = char(nelson.graphics.internal.webDisplayList(f));
dl = dl(strfind(dl, '"primitives"'):end);
assert_istrue(min(strfind(dl, 'rgba(222,222,222')) < min(strfind(dl, 'rgba(17,113,190')));
%=============================================================================
% Layer 'top' draws the grid over the data line
ax.Layer = 'top';
grid(ax, 'off');
grid(ax, 'on');
dl = char(nelson.graphics.internal.webDisplayList(f));
dl = dl(strfind(dl, '"primitives"'):end);
assert_istrue(min(strfind(dl, 'rgba(222,222,222')) > min(strfind(dl, 'rgba(17,113,190')));
%=============================================================================
close(f);
%=============================================================================
