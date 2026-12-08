%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Older values ('oblique', 'light', 'demi', 'phong') are still accepted but set(h)
% does not offer them; Units 'data' is offered for text only.
%=============================================================================
f = figure('Visible', 'off');
t = text(0, 0, 'a');
s = set(t);
assert_isequal(s.FontAngle, {'normal'; 'italic'});
assert_isequal(s.FontWeight, {'normal'; 'bold'});
assert_istrue(any(strcmp(s.Units, 'data')));
assert_isequal(set(t, 'FontAngle'), {'normal'; 'italic'});
t.FontAngle = 'oblique';
assert_isequal(t.FontAngle, 'oblique');
t.FontWeight = 'demi';
assert_isequal(t.FontWeight, 'demi');
%=============================================================================
p = patch([0 1 1], [0 0 1], 'r');
s = set(p);
assert_isequal(s.EdgeLighting, {'none'; 'flat'; 'gouraud'});
assert_isequal(s.FaceLighting, {'none'; 'flat'; 'gouraud'});
p.EdgeLighting = 'phong';
assert_isequal(p.EdgeLighting, 'phong');
%=============================================================================
ax = gca();
s = set(ax);
assert_isequal(s.FontWeight, {'normal'; 'bold'});
assert_isfalse(any(strcmp(s.Units, 'data')));
assert_isfalse(any(strcmp(set(f, 'Units'), 'data')));
close(f);
%=============================================================================
