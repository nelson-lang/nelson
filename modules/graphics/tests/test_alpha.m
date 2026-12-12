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
ax = axes(f);
[X, Y, Z] = peaks(10);
s = surf(ax, X, Y, Z);
% a number sets the face transparency of the current axes' objects, not the edges
alpha(0.5);
assert_isequal(s.FaceAlpha, 0.5);
assert_isequal(s.EdgeAlpha, 1);
%=============================================================================
% flat and interp take the z data as alpha data when the sizes differ
alpha(s, 'flat');
assert_isequal(s.FaceAlpha, 'flat');
assert_isequal(s.AlphaData, Z);
alpha(s, 'interp');
assert_isequal(s.FaceAlpha, 'interp');
s.AlphaData = ones(10);
alpha(s, 'flat');
assert_isequal(s.AlphaData, ones(10));
%=============================================================================
alpha(s, 'texture');
assert_isequal(s.FaceAlpha, 'texturemap');
alpha(s, 'opaque');
assert_isequal(s.FaceAlpha, 1);
alpha(s, 'clear');
assert_isequal(s.FaceAlpha, 0);
alpha(s, 'FLAT');
assert_isequal(s.FaceAlpha, 'flat');
alpha(s, "interp");
assert_isequal(s.FaceAlpha, 'interp');
for m = {'scaled', 'direct', 'none'}
  alpha(s, m{1});
  assert_isequal(s.AlphaDataMapping, m{1});
end
%=============================================================================
% data forms: a uniform transparency turns flat, a per-vertex one is kept
s2 = surf(ax, X, Y, Z);
alpha(s2, Z);
assert_isequal(s2.FaceAlpha, 'flat');
assert_isequal(s2.AlphaData, Z);
alpha(s2, 'x');
assert_isequal(s2.AlphaData, X);
alpha(s2, 'y');
assert_isequal(s2.AlphaData, Y);
alpha(s2, 'color');
assert_isequal(s2.AlphaData, s2.CData);
alpha(s2, 'rand');
assert_isequal(size(s2.AlphaData), [10 10]);
s3 = surf(ax, 1:4, 1:3, [1 2 3 4; 5 6 7 8; 9 10 11 12]);
s3.FaceAlpha = 'interp';
alpha(s3, 'x');
assert_isequal(s3.FaceAlpha, 'interp');
assert_isequal(s3.AlphaData, [1 2 3 4; 1 2 3 4; 1 2 3 4]);
alpha(s3, 'y');
assert_isequal(s3.AlphaData, [1 1 1 1; 2 2 2 2; 3 3 3 3]);
%=============================================================================
% an axes stands for its surfaces, patches and images, hidden ones aside
cla(ax);
hold(ax, 'on');
s = surf(ax, X, Y, Z);
s2 = surf(ax, X, Y, Z + 5);
p = patch(ax, [0 1 1], [0 0 1], 'r');
alpha(ax, 0.3);
assert_isequal([s.FaceAlpha, s2.FaceAlpha, p.FaceAlpha], [0.3 0.3 0.3]);
alpha([s p], 0.2);
assert_isequal([s.FaceAlpha, s2.FaceAlpha, p.FaceAlpha], [0.2 0.3 0.2]);
s2.HandleVisibility = 'off';
alpha(ax, 0.9);
assert_isequal([s.FaceAlpha, s2.FaceAlpha, p.FaceAlpha], [0.9 0.3 0.9]);
%=============================================================================
% patch: data per vertex, always flat
p2 = patch(ax, 'Faces', [1 2 3], 'Vertices', [0 0; 1 0; 1 1], 'FaceVertexCData', [1; 2; 3], ...
  'FaceColor', 'interp');
alpha(p2, 'interp');
assert_isequal(p2.FaceAlpha, 'interp');
alpha(p2, 'y');
assert_isequal(p2.FaceAlpha, 'flat');
assert_isequal(p2.FaceVertexAlphaData, [0; 0; 1]);
alpha(p2, 'x');
assert_isequal(p2.FaceVertexAlphaData, [0; 1; 1]);
alpha(p2, 'color');
assert_isequal(p2.FaceVertexAlphaData, [1; 2; 3]);
alpha(p2, [0.1; 0.2; 0.3]);
assert_isequal(p2.FaceVertexAlphaData, [0.1; 0.2; 0.3]);
alpha(p2, 'rand');
assert_isequal(size(p2.FaceVertexAlphaData), [3 1]);
alpha(p2, 0.4);
assert_isequal(p2.FaceAlpha, 0.4);
%=============================================================================
% image: the alpha data itself
im = image(ax, magic(3));
alpha(im, 0.3);
assert_isequal(im.AlphaData, 0.3);
alpha(im, magic(3) / 9);
assert_isapprox(im.AlphaData, magic(3) / 9, 1e-15);
alpha(im, 'color');
assert_isequal(im.AlphaData, magic(3));
alpha(im, 'x');
assert_isequal(im.AlphaData, magic(3));
alpha(im, 'rand');
assert_isequal(size(im.AlphaData), [3 3]);
alpha(im, 'opaque');
assert_isequal(im.AlphaData, 1);
alpha(im, 'clear');
assert_isequal(im.AlphaData, 0);
alpha(im, 'scaled');
assert_isequal(im.AlphaDataMapping, 'scaled');
%=============================================================================
% objects without transparency are left as they are, with a warning
l = plot(ax, 1:3);
lastwarn('');
alpha(l, 0.5);
[msg, id] = lastwarn();
assert_isequal(id, 'Nelson:alpha:unrecognizedObject');
lastwarn('');
alpha(im, 'interp');
[msg, id] = lastwarn();
assert_isequal(id, 'Nelson:alpha:unrecognizedObject');
lastwarn('');
alpha([l s], 0.25);
[msg, id] = lastwarn();
assert_isequal(id, '');
assert_isequal(s.FaceAlpha, 0.25);
%=============================================================================
assert_checkerror('alpha()', _('Not enough input arguments.'), 'Nelson:narginchk:notEnoughInputs');
assert_checkerror('alpha(s, ''bogus'')', _('Unknown transparency value: ''bogus''.'), 'Nelson:alpha:invalidValue');
assert_checkerror('a = alpha(s);', _('Too many output arguments.'), 'Nelson:tooManyOutputs');
close(f);
%=============================================================================
