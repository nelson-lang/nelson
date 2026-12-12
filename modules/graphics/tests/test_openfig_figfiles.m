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
% figure files written by another program (MAT-file format) open as figures
close all
figDir = [modulepath('graphics', 'tests'), '/fixtures/figfiles/'];
%=============================================================================
f = openfig([figDir, 'line.fig'], 'invisible');
asserts.isequal(char(f.Visible), 'off');
asserts.isequal(f.Name, 'essai');
asserts.isapprox(f.Color, [0.9 0.95 1], 1e-12);
asserts.isequal(f.Position, [100 100 640 480]);
asserts.isequal(f.FileName, [figDir, 'line.fig']);
ax = findobj(f, 'Type', 'axes');
asserts.isequal(numel(ax), 1);
asserts.isequal(ax.XLim, [0 11]);
asserts.isequal(ax.YLim, [0 100]);
asserts.isequal(ax.XLimMode, 'manual');
asserts.isequal(ax.YLimMode, 'auto');
asserts.isapprox(ax.Position, [0.1 0.12 0.8 0.75], 1e-12);
asserts.isequal(ax.NextPlot, 'add');
asserts.isequal(char(ax.XGrid), 'on');
asserts.isequal(ax.FontSize, 12);
asserts.isequal(ax.View, [0 90]);
asserts.isequal(ax.Title.String, 'Titre');
asserts.isequal(ax.XLabel.String, 'axe x');
asserts.isequal(ax.YLabel.String, 'axe y');
types = arrayfun(@(h) h.Type, ax.Children, 'UniformOutput', false);
asserts.isequal(types(:)', {'patch', 'text', 'line'});
ln = findobj(ax, 'Type', 'line');
asserts.isequal(ln.XData, 1:10);
asserts.isequal(ln.YData, (1:10) .^ 2);
asserts.isequal(ln.Color, [1 0 0]);
asserts.isequal(ln.LineStyle, '--');
asserts.isequal(ln.LineWidth, 2);
asserts.isequal(ln.Marker, 'o');
asserts.isequal(ln.DisplayName, 'carre');
asserts.isequal(ln.Tag, 'courbe');
tx = findobj(ax, 'Type', 'text');
asserts.isequal(tx.String, 'note');
asserts.isequal(tx.Color, [0 0.5 0]);
asserts.isequal(tx.FontWeight, 'bold');
pt = findobj(ax, 'Type', 'patch');
asserts.isequal(pt.XData, [1; 3; 2]);
asserts.isequal(pt.YData, [10; 10; 40]);
asserts.isequal(pt.FaceColor, [1 1 0]);
asserts.isequal(pt.FaceAlpha, 0.5);
close(f);
%=============================================================================
f = openfig([figDir, 'surf.fig'], 'invisible');
ax = findobj(f, 'Type', 'axes');
asserts.isequal(ax.View, [30 40]);
asserts.isequal(ax.XLim, [0 12]);
asserts.isequal(ax.ZLim, [-6 8]);
asserts.isequal(char(ax.XGrid), 'on');
asserts.isequal(size(f.Colormap), [32 3]);
s = findobj(ax, 'Type', 'surface');
asserts.isapprox(s.ZData, peaks(12), 1e-12);
asserts.isequal(s.XData, 1:12);
asserts.isequal(s.YData, (1:12)');
asserts.isequal(s.EdgeColor, 'none');
asserts.isequal(s.FaceColor, 'flat');
close(f);
%=============================================================================
f = openfig([figDir, 'image.fig'], 'invisible');
ax = findobj(f, 'Type', 'axes');
asserts.isequal(ax.XLim, [0.5 8.5]);
asserts.isequal(ax.YLim, [0.5 8.5]);
asserts.isequal(ax.CLim, [4 255]);
asserts.isequal(ax.YDir, 'reverse');
asserts.isequal(ax.DataAspectRatio, [1 1 1]);
asserts.isequal(ax.DataAspectRatioMode, 'manual');
im = findobj(ax, 'Type', 'image');
asserts.isequal(im.CData, uint8(magic(8) * 4));
asserts.isequal(im.XData, [1 8]);
close(f);
%=============================================================================
f = openfig([figDir, 'subplots.fig'], 'invisible');
types = arrayfun(@(h) h.Type, findobj(f), 'UniformOutput', false);
asserts.isequal(types(:)', {'figure', 'legend', 'axes', 'axes', 'line', 'line', 'bar'});
ax = findobj(f, 'Type', 'axes');
asserts.isequal(ax(1).XLim, [1 5]);
asserts.isequal(ax(1).XLimMode, 'auto');
asserts.isapprox(ax(2).XLim, [-0.2 5.2], 1e-12);
asserts.isequal(ax(2).YLim, [0 4]);
b = findobj(f, 'Type', 'bar');
asserts.isequal(b.XData, 1:4);
asserts.isequal(b.YData, [3 1 4 1]);
ln = findobj(f, 'Type', 'line');
asserts.isequal({ln.DisplayName}, {'b', 'a'});
asserts.isequal(ln(2).XData, 1:5);
asserts.isequal(ln(2).XDataMode, 'auto');
asserts.isapprox(ln(2).YData, [0.8147 0.9058 0.1270 0.9134 0.6324], 1e-4);
lg = findobj(f, 'Type', 'legend');
asserts.isequal(lg.String, {'a', 'b'});
asserts.isequal(lg.Location, 'northeast');
asserts.isequal(lg.Parent, f);
close(f);
%=============================================================================
% the same file opens once while its figure is open
f = openfig([figDir, 'image.fig'], 'invisible');
g = openfig([figDir, 'image.fig'], 'invisible', 'reuse');
asserts.isequal(f, g);
close(f);
%=============================================================================
% a MAT-file that holds no figure is rejected
matFile = [tempdir(), 'test_openfig_figfiles_bad.mat'];
badFile = [tempdir(), 'test_openfig_figfiles_bad.fig'];
x = 1;
save(matFile, 'x', '-v7');
movefile(matFile, badFile);
asserts.checkerror('openfig(badFile, ''invisible'')', getString(message('Nelson:openfig:invalidFigureFile')));
delete(badFile);
%=============================================================================
close all
%=============================================================================
