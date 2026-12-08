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
% Title, CoordinateLabel and DataLabel of a parallelplot rewrite its texts and move
% its rulers without drawing its rows again; the chart then looks as one drawn
% with these labels from the start.
%=============================================================================
X = magic(5);
G = [1; 2; 1; 2; 1];
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
p = parallelplot(X, 'GroupData', G);
drawnow();
rows = p.UserData.DataHandles;
p.Title = 'Hello';
p.DataLabel = 'Value';
p.CoordinateLabel = 'Coord';
drawnow();
asserts.isequal(p.UserData.DataHandles, rows);
asserts.isequal(countTexts(p, 'Value'), 1);
p.DataLabel = 'Other';
drawnow();
asserts.isequal(countTexts(p, 'Value'), 0);
asserts.isequal(countTexts(p, 'Other'), 1);
p.DataLabel = 'Value';
drawnow();
updated = getframe(f).cdata;
updatedPosition = p.Position;
close(f);
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
p = parallelplot(X, 'GroupData', G, 'Title', 'Hello', 'DataLabel', 'Value', ...
  'CoordinateLabel', 'Coord');
drawnow();
fresh = getframe(f).cdata;
asserts.isapprox(p.Position, updatedPosition, 0, 1e-9);
asserts.isequal(size(fresh), size(updated));
asserts.isequal(nnz(abs(double(fresh(:)) - double(updated(:))) > 40), 0);
close(f);
%=============================================================================
function n = countTexts(p, value)
  n = 0;
  children = p.Children;
  for k = 1:numel(children)
    if strcmp(children(k).Type, 'text') && strcmp(children(k).String, value)
      n = n + 1;
    end
  end
end
%=============================================================================
