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
% Base jitter sequence: a 'simdTwister' stream of seed 4514, apart from rng. The
% magnitudes come from its first draws mapped onto [0, width/2] (one point stays,
% one moves by half the width), the points of the floor(n/2) smallest next draws go
% to the negative side; the jittered axes, x then y then z, share the stream.
%=============================================================================
o = jitterOffsets(1, 'rand', 1:1);
assert_isequal(o, 0);
o = jitterOffsets(2, 'rand', 1:2);
assert_isapprox(sort(abs(o)), [0 0.5], 1e-3);
kinds = {'rand', 'randn'};
for k = 1:numel(kinds)
  o = jitterOffsets(201, kinds{k}, 1:201);
  assert_isapprox(max(abs(o)), 0.5, 1e-3);
  assert_istrue(min(abs(o)) < 1e-3);
  assert_istrue(abs(sum(o > 1e-3) - sum(o < -1e-3)) <= 2);
end
% the values of the stream
o = jitterOffsets(199, 'rand', 1:199);
assert_isapprox(o(1:4), [-0.0956497647745011 -0.255268826887478 -0.355077845844606 -0.103358473316643], 1e-5);
o = jitterOffsets(199, 'randn', 1:199);
assert_isapprox(o(2:4), [0.042523584660513 0.0436484951629361 0.0828844690075652], 1e-5);
assert_istrue(abs(o(1)) < 1e-6);
% x and y share the stream: y takes the draws after those of x
f = figure('Visible', 'off', 'Position', [100 100 600 400]);
ax = axes(f);
x = [1 1 1 1 2 2 2 2 2 3 3 1 2 2];
y = [0.1 0.5 0.6 0.9 0.2 0.25 0.3 0.8 0.85 0.4 0.45 0.55 0.27 0.29];
scatter(ax, [0 4], [-1 2]);
xlim(ax, [-1 5]);
ylim(ax, [-2 3]);
v = markerData(f);
px = (v(1, 2) - v(1, 1)) / 4;
py = (v(2, 2) - v(2, 1)) / 3;
x0 = v(1, 1);
y0 = v(2, 1);
cla(ax);
scatter(ax, x, y, 'XJitter', 'density', 'XJitterWidth', 0.8, 'YJitter', 'rand', 'YJitterWidth', 0.1);
xlim(ax, [-1 5]);
ylim(ax, [-2 3]);
v = markerData(f);
dx = (v(1, :) - x0) / px - x;
dy = (v(2, :) - y0) / py - (y + 1);
assert_isapprox(dx(1:4), [0.012928469867267 0.0879090424932213 0.1275721387998 -0.0145464386665654], 1e-4);
assert_isapprox(dy([1 2 4]), [0.0409716301996404 0.0384357546061081 -0.0469951912985749], 1e-4);
assert_istrue(abs(dy(3)) < 1e-6);
close(f);
% the same sequence whatever the data and the global random state
rng(7);
o1 = jitterOffsets(20, 'rand', 1:20);
rng(11);
o2 = jitterOffsets(20, 'rand', (20:-1:1) * 3);
assert_isapprox(o1, o2, 1e-4);
% the magnitudes of the first points do not depend on how many follow
m12 = abs(jitterOffsets(12, 'rand', 1:12));
m13 = abs(jitterOffsets(13, 'rand', 1:13));
k = 1:12;
r12 = (m12(k) - min(m12(k))) / (max(m12(k)) - min(m12(k)));
r13 = (m13(k) - min(m13(k))) / (max(m13(k)) - min(m13(k)));
assert_isapprox(r12, r13, 1e-3);
%=============================================================================
function o = jitterOffsets(n, kind, y)
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes(f);
  scatter(ax, [0 1], [min(y) max(y)]);
  xlim(ax, [-1 2]);
  ylim(ax, [min(y) - 1, max(y) + 1]);
  v = markerData(f);
  x0 = v(1, 1);
  unit = v(1, 2) - v(1, 1);
  cla(ax);
  scatter(ax, zeros(1, n), y, 'XJitter', kind, 'XJitterWidth', 1);
  xlim(ax, [-1 2]);
  ylim(ax, [min(y) - 1, max(y) + 1]);
  v = markerData(f);
  o = (v(1, :) - x0) / unit;
  close(f);
end
%=============================================================================
function v = markerData(f)
  drawnow();
  d = nelson.graphics.internal.webDisplayList(f);
  tok = regexp(d, '"data":"([^"]*)","edgeWidth"', 'tokens', 'once');
  b = nelson.io.base64decode(tok{1});
  v = double(reshape(typecast(uint8(b), 'single'), 5, []));
end
%=============================================================================
