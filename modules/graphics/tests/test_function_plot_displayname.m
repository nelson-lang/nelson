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
% A function plot names itself after its function, written in TeX: names and numbers
% in braces, products as spaces, a parenthesized exponent in braces, pi as \pi.
% Expected values come from the reference.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
cases = {
  @sin, '{sin}'
  @(x) x.^2+1, '{x}^{2}+{1}'
  @(x) sin(2*x), '{sin}({2} {x})'
  @(t) exp(-t).*cos(t), '{exp}(-{t}) {cos}({t})'
  @(x) x.^2./(1+x), '{x}^{2}/({1}+{x})'
  @(x) abs(x).^(1/3), '{abs}({x})^{{1}/{3}}'
  @(x) 2.5*x, '{2.5} {x}'
  @(x) -x, '-{x}'
  @(x) exp(x)+pi, '{exp}({x})+{\pi}'
  @(x) x.*1e3, '{x} {1e3}'
  @(x) x.^-1, '{x}^-{1}'
  @(x) besselj(0,x), '{besselj}({0},{x})'
  @(x) 0.5*x.^2-x, '{0.5} {x}^{2}-{x}'
};
for k = 1:size(cases, 1)
  cla(ax);
  h = fplot(ax, cases{k, 1});
  assert_isequal(h.DisplayName, cases{k, 2});
end
cla(ax);
h = fplot(ax, @cos, @sin);
assert_isequal(h.DisplayName, '[{cos},{sin}]');
cla(ax);
h = fplot(ax, @(t) cos(t), @(t) sin(2*t));
assert_isequal(h.DisplayName, '[{cos}({t}),{sin}({2} {t})]');
cla(ax);
h = fplot(ax, @sin, 'DisplayName', 's');
assert_isequal(h.DisplayName, 's');
cla(ax);
h = fplot3(ax, @cos, @sin, @(t) t);
assert_isequal(h.DisplayName, '[{cos},{sin},{t}]');
%=============================================================================
cla(ax);
h = fimplicit(ax, @(x,y) x.^2+y.^2-1);
assert_isequal(h.DisplayName, '{x}^{2}+{y}^{2}-{1}');
cla(ax);
h = fimplicit(ax, {@(x,y) x-y, @(x,y) x.*y-1});
assert_isequal({h.DisplayName}, {'{x}-{y}', '{x} {y}-{1}'});
cla(ax);
h = fcontour(ax, @(x,y) x.^2+y.^2);
assert_isequal(h.DisplayName, '{x}^{2}+{y}^{2}');
cla(ax);
h = fsurf(ax, @(x,y) sin(x)+cos(y));
assert_isequal(h.DisplayName, '{sin}({x})+{cos}({y})');
cla(ax);
h = fmesh(ax, @(x,y) x.*y);
assert_isequal(h.DisplayName, '{x} {y}');
cla(ax);
h = fmesh(ax, @(u,v) u, @(u,v) v, @(u,v) u.*v);
assert_isequal(h.DisplayName, '{u},{v},{u} {v}');
cla(ax);
h = fimplicit3(ax, @(x,y,z) x.^2+y.^2+z.^2-1);
assert_isequal(h.DisplayName, '{x}^{2}+{y}^{2}+{z}^{2}-{1}');
close(f);
%=============================================================================
