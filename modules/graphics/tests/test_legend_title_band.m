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
% A legend title stands out in bold, whatever the weight of the entries, above a
% line of the edge color when the box is shown. A plot held by a group belongs to
% the axes holding the group.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 420 300]);
plot(magic(3));
lg = legend('a', 'b', 'c');
lg.Title.String = 'T';
drawnow();
assert_isequal(lg.Title.FontWeight, 'bold');
assert_isequal(lg.FontWeight, 'normal');
lg.FontWeight = 'bold';
lg.FontWeight = 'normal';
assert_isequal(lg.Title.FontWeight, 'bold');
% the title band is one text line and 4 pixels high
withTitle = lg.Position(4);
lg.Title.String = '';
assert_isapprox((withTitle - lg.Position(4)) * 300, 17.6, 1);
%---------------------------------------------------------------------------
% the separator: a line as wide as the box, in the edge color
lg.Title.String = 'T';
lg.EdgeColor = [1 0 0];
assert_istrue(has_separator(f, lg));
lg.Box = 'off';
assert_isfalse(has_separator(f, lg));
close(f);
%=============================================================================
f = figure('Visible', 'off');
g = hggroup();
l = line(g, [1 2], [1 2]);
lg = legend(gca(), l, 'x');
assert_isequal(lg.String, {'x'});
close(f);
%=============================================================================
function tf = has_separator(f, lg)
  % a horizontal red segment as wide as the legend box
  drawnow();
  s = jsondecode(nelson.graphics.internal.webDisplayList(f));
  primitives = s.primitives;
  if ~iscell(primitives)
    primitives = num2cell(primitives);
  end
  width = lg.Position(3) * f.Position(3);
  tf = false;
  for k = 1:numel(primitives)
    q = primitives{k};
    if strcmp(q.kind, 'line') && startsWith(q.stroke, 'rgba(255,0,0,') && q.y1 == q.y2 ...
        && abs(abs(q.x2 - q.x1) - width) < 1.5
      tf = true;
      return
    end
  end
end
%=============================================================================
