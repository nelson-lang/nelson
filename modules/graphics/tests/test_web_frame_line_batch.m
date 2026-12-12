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
% Thousands of strokes of one look reach the page as one primitive, never as a picture.
n = 3000;
f = figure('Visible', 'off');
stem(1:n, rand(1, n), 'Marker', 'none');
text = nelson.graphics.internal.webDisplayList(f, false);
assert_isfalse(contains(text, 'data:image/png'));
frame = jsondecode(text);
stems = 0;
loose = 0;
for k = 1:numel(frame.primitives)
  p = frame.primitives{k};
  if ~isfield(p, 'part') || p.part ~= 11
    continue;
  end
  if strcmp(p.kind, 'segments') && p.count == 2 * n
    stems = stems + 1;
    points = typecast(uint8(nelson.io.base64decode(p.pointsB64)), 'single');
    assert_isequal(numel(points), 4 * n);
    % A stem is vertical: both ends share their abscissa.
    points = reshape(double(points), 4, []);
    assert_isapprox(points(1, :), points(3, :), 1e-3);
  elseif strcmp(p.kind, 'polyline') && p.count == 2
    loose = loose + 1;
  end
end
assert_isequal(stems, 1);
assert_isequal(loose, 0);
close(f);
%=============================================================================
% A handful of strokes stays as it is.
f = figure('Visible', 'off');
stem(1:10, rand(1, 10), 'Marker', 'none');
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
loose = 0;
for k = 1:numel(frame.primitives)
  p = frame.primitives{k};
  if isfield(p, 'part') && p.part == 11 && strcmp(p.kind, 'polyline') && p.count == 2
    loose = loose + 1;
  end
end
assert_isequal(loose, 10);
close(f);
%=============================================================================
