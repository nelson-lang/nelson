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
% The theta labels of a polar axes take their room: TightInset reports how far
% they reach past the Position box, and a box placed by the axes keeps on each
% side the larger of its margin and that room. They read their markup with the
% TickLabelInterpreter of the axes. The values are those of the reference.
%=============================================================================
t = linspace(0, 2 * pi, 50);
f = figure('Visible', 'off', 'Position', [100 100 420 360]);
p = polaraxes(f);
polarplot(p, t, 1 + 0.3 * sin(3 * t));
drawnow();
ti = p.TightInset;
asserts.istrue(all(abs(ti(2) - 0.0565) < 6e-3));
asserts.istrue(all(abs(ti(4) - 0.0565) < 6e-3));
asserts.istrue(all(abs(p.Position - [0.13 0.11 0.775 0.815]) < 1e-4));
% larger labels pass the top margin: the box gives way at the top only
p.FontSize = 20;
drawnow();
asserts.istrue(all(abs(p.Position(2) - 0.11) < 2e-3));
asserts.istrue(all(abs(p.Position(4) - 0.7844) < 8e-3));
close(f);
%=============================================================================
% a wide figure: the labels above and below pass both margins
f = figure('Visible', 'off', 'Position', [100 100 700 300]);
p = polaraxes(f);
p.FontSize = 20;
p.ThetaTick = [0 90 180 270];
p.ThetaTickLabel = {'right label', 'top', 'left label', 'bottom'};
drawnow();
asserts.istrue(all(abs(p.Position(2) - 0.1267) < 8e-3));
asserts.istrue(all(abs(p.Position(4) - 0.745) < 1.5e-2));
asserts.istrue(all(abs(p.TightInset([1 3]) - [0 0]) < 1e-9));
close(f);
%=============================================================================
% 'latex' labels: a fraction is set over two lines and the box makes room for it
f = figure('Visible', 'off', 'Position', [100 100 420 360]);
p = polaraxes(f);
polarplot(p, t, 1 + 0.3 * sin(3 * t));
p.TickLabelInterpreter = 'latex';
p.ThetaTick = [0 90 180 270];
p.ThetaTickLabel = {'0', '$\frac{\pi}{2}$', '$\pi$', '$\frac{3\pi}{2}$'};
p.FontSize = 14;
drawnow();
asserts.istrue(all(abs(p.Position(2) - 0.1411) < 1e-2));
asserts.istrue(all(abs(p.Position(4) - 0.7168) < 2e-2));
s = jsondecode(nelson.graphics.internal.webDisplayList(f));
primitives = s.primitives;
if ~iscell(primitives)
  primitives = num2cell(primitives);
end
kinds = cellfun(@(e) e.kind, primitives, 'UniformOutput', false);
texts = cellfun(@(e) e.text, primitives(strcmp(kinds, 'text')), 'UniformOutput', false);
asserts.isfalse(any(contains(texts, '$')));
asserts.istrue(any(strcmp(texts, char(960))));
close(f);
%=============================================================================
