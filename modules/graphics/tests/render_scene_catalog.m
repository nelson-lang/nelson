%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function names = render_scene_catalog(name)
  % Draws the named scene in the current figure, or lists the scene names.
  scenes = sceneTable();
  names = scenes(:, 1)';
  if nargin == 0
    return
  end
  k = find(strcmp(names, name), 1);
  if isempty(k)
    error('Nelson:graphics:renderSceneUnknown', 'Unknown scene name.');
  end
  draw = scenes{k, 2};
  draw();
end
%=============================================================================
function scenes = sceneTable()
  scenes = { ...
    'surf_peaks', @sceneSurfPeaks; ...
    'surf_flat', @sceneSurfFlat; ...
    'surf_interp_bands', @sceneSurfInterpBands; ...
    'surf_no_edges', @sceneSurfNoEdges; ...
    'surf_dashed_edges', @sceneSurfDashedEdges; ...
    'mesh_peaks', @sceneMeshPeaks; ...
    'mesh_hidden_off', @sceneMeshHiddenOff; ...
    'meshc_peaks', @sceneMeshcPeaks; ...
    'surfc_peaks', @sceneSurfcPeaks; ...
    'waterfall_peaks', @sceneWaterfallPeaks; ...
    'pcolor_peaks', @scenePcolorPeaks; ...
    'surf_texture', @sceneSurfTexture; ...
    'lit_sphere_gouraud', @sceneLitSphereGouraud; ...
    'lit_sphere_flat', @sceneLitSphereFlat; ...
    'lit_surface_shiny', @sceneLitSurfaceShiny; ...
    'lit_two_lights', @sceneLitTwoLights; ...
    'alpha_nested_spheres', @sceneAlphaNestedSpheres; ...
    'alpha_surface', @sceneAlphaSurface; ...
    'alpha_crossing_planes', @sceneAlphaCrossingPlanes; ...
    'patch_cube', @scenePatchCube; ...
    'patch_concave', @scenePatchConcave; ...
    'patch_interp', @scenePatchInterp; ...
    'trisurf_peaks', @sceneTrisurfPeaks; ...
    'isosurface_ball', @sceneIsosurfaceBall; ...
    'plot3_helix', @scenePlot3Helix; ...
    'surf_plot3', @sceneSurfPlot3; ...
    'surf_scatter3', @sceneSurfScatter3; ...
    'scatter3_spiral', @sceneScatter3Spiral; ...
    'quiver3_field', @sceneQuiver3Field; ...
    'contour3_peaks', @sceneContour3Peaks; ...
    'stem3_grid', @sceneStem3Grid; ...
    'bar3_small', @sceneBar3Small; ...
    'surf_text3', @sceneSurfText3; ...
    'lines_styles', @sceneLinesStyles; ...
    'lines_wide', @sceneLinesWide; ...
    'lines_markers', @sceneLinesMarkers; ...
    'lines_dense', @sceneLinesDense; ...
    'scatter_colors', @sceneScatterColors; ...
    'bar_groups', @sceneBarGroups; ...
    'histogram_normal', @sceneHistogramNormal; ...
    'area_stack', @sceneAreaStack; ...
    'contour_peaks', @sceneContourPeaks; ...
    'contourf_peaks', @sceneContourfPeaks; ...
    'imagesc_peaks', @sceneImagescPeaks; ...
    'errorbar_basic', @sceneErrorbarBasic; ...
    'polar_rose', @scenePolarRose; ...
    'stairs_steps', @sceneStairsSteps; ...
    'pie_shares', @scenePieShares; ...
    'axes_log', @sceneAxesLog; ...
    'axes_reversed', @sceneAxesReversed; ...
    'axes_equal_3d', @sceneAxesEqual3d; ...
    'axes_box_grid_minor', @sceneAxesBoxGridMinor; ...
    'axes_perspective', @sceneAxesPerspective; ...
    'view_top', @sceneViewTop; ...
    'view_low', @sceneViewLow; ...
    'colorbar_surf', @sceneColorbarSurf; ...
    'legend_lines', @sceneLegendLines; ...
    'subplot_mixed', @sceneSubplotMixed; ...
    'tiled_mixed', @sceneTiledMixed; ...
    'text_annotations', @sceneTextAnnotations};
end
%=============================================================================
function sceneSurfPeaks()
  [X, Y, Z] = peaks(41);
  surf(X, Y, Z);
end
%=============================================================================
function sceneSurfFlat()
  [X, Y, Z] = peaks(41);
  surf(X, Y, Z);
  shading('flat');
end
%=============================================================================
function sceneSurfInterpBands()
  surf(peaks(12), 'FaceColor', 'interp', 'EdgeColor', 'none');
  colormap(jet(8));
end
%=============================================================================
function sceneSurfNoEdges()
  [X, Y, Z] = peaks(41);
  surf(X, Y, Z, 'EdgeColor', 'none');
end
%=============================================================================
function sceneSurfDashedEdges()
  surf(peaks(15), 'LineStyle', '--');
end
%=============================================================================
function sceneMeshPeaks()
  [X, Y, Z] = peaks(41);
  mesh(X, Y, Z);
end
%=============================================================================
function sceneMeshHiddenOff()
  [X, Y, Z] = peaks(41);
  mesh(X, Y, Z, 'FaceColor', 'none');
end
%=============================================================================
function sceneMeshcPeaks()
  [X, Y, Z] = peaks(41);
  meshc(X, Y, Z);
end
%=============================================================================
function sceneSurfcPeaks()
  [X, Y, Z] = peaks(41);
  surfc(X, Y, Z);
end
%=============================================================================
function sceneWaterfallPeaks()
  [X, Y, Z] = peaks(41);
  waterfall(X, Y, Z);
end
%=============================================================================
function scenePcolorPeaks()
  [X, Y, Z] = peaks(41);
  pcolor(X, Y, Z);
end
%=============================================================================
function sceneSurfTexture()
  C = repmat(mod(floor((1:64) / 8), 2), 64, 1);
  C = double(xor(C, C'));
  surf(peaks(21), 'CData', C, 'FaceColor', 'texturemap', 'EdgeColor', 'none');
  colormap(gray(2));
end
%=============================================================================
function sceneLitSphereGouraud()
  litSphere('gouraud');
end
%=============================================================================
function sceneLitSphereFlat()
  litSphere('flat');
end
%=============================================================================
function sceneLitSurfaceShiny()
  [X, Y, Z] = peaks(41);
  surf(X, Y, Z, 'EdgeColor', 'none');
  light('Position', [-1 -1 2]);
  lighting('gouraud');
  material('shiny');
end
%=============================================================================
function sceneLitTwoLights()
  [X, Y, Z] = peaks(41);
  surf(X, Y, Z, 'EdgeColor', 'none', 'FaceColor', [0.6 0.7 0.9]);
  light('Position', [1 0 1], 'Color', [1 0.8 0.8]);
  light('Position', [-1 -1 0.5], 'Color', [0.6 0.6 1]);
  lighting('gouraud');
end
%=============================================================================
function sceneAlphaNestedSpheres()
  [A, B, C] = sphere(30);
  surf(A, B, C, 'FaceAlpha', 0.4, 'EdgeColor', 'none', 'FaceColor', [0 0.4 0.8]);
  hold('on');
  surf(A * 0.5 + 0.6, B * 0.5, C * 0.5, 'FaceAlpha', 0.6, 'EdgeColor', 'none', 'FaceColor', [0.9 0.2 0.1]);
  hold('off');
  axis('equal');
end
%=============================================================================
function sceneAlphaSurface()
  [X, Y, Z] = peaks(41);
  surf(X, Y, Z, 'FaceAlpha', 0.5);
end
%=============================================================================
function sceneAlphaCrossingPlanes()
  [P, Q] = meshgrid(linspace(-1, 1, 5));
  surf(P, Q, 0 * P, 'FaceAlpha', 0.5, 'FaceColor', [1 0 0], 'EdgeColor', 'none');
  hold('on');
  surf(P, 0 * P, Q, 'FaceAlpha', 0.5, 'FaceColor', [0 0.6 0], 'EdgeColor', 'none');
  surf(0 * P, P, Q, 'FaceAlpha', 0.5, 'FaceColor', [0 0 1], 'EdgeColor', 'none');
  hold('off');
  axis('equal');
end
%=============================================================================
function scenePatchCube()
  v = [0 0 0; 1 0 0; 1 1 0; 0 1 0; 0 0 1; 1 0 1; 1 1 1; 0 1 1];
  f = [1 2 3 4; 5 6 7 8; 1 2 6 5; 2 3 7 6; 3 4 8 7; 4 1 5 8];
  patch('Vertices', v, 'Faces', f, 'FaceColor', [0.3 0.7 0.9]);
  view(3);
  axis('equal');
end
%=============================================================================
function scenePatchConcave()
  px = [0 2 2 1.2 1.2 0.8 0.8 0];
  py = [0 0 2 2 0.8 0.8 2 2];
  patch(px, py, [0.9 0.6 0.2]);
  axis('equal');
end
%=============================================================================
function scenePatchInterp()
  patch([0 1 1 0], [0 0 1 1], [0 0.3 1 0.6], 'FaceColor', 'interp');
  colormap(jet(64));
end
%=============================================================================
function sceneTrisurfPeaks()
  [P, Q] = meshgrid(linspace(-2, 2, 12));
  tri = delaunay(P(:), Q(:));
  trisurf(tri, P(:), Q(:), P(:) .* exp(-P(:) .^ 2 - Q(:) .^ 2));
end
%=============================================================================
function sceneIsosurfaceBall()
  [P, Q, R] = meshgrid(linspace(-1, 1, 20));
  fv = isosurface(P, Q, R, P .^ 2 + Q .^ 2 + R .^ 2, 0.5);
  patch(fv, 'FaceColor', [0.8 0.3 0.3], 'EdgeColor', 'none');
  view(3);
  axis('equal');
  light('Position', [1 1 1]);
  lighting('gouraud');
end
%=============================================================================
function scenePlot3Helix()
  t = linspace(0, 2 * pi, 200);
  plot3(cos(4 * t), sin(4 * t), t, 'LineWidth', 2);
  grid('on');
end
%=============================================================================
function sceneSurfPlot3()
  surf(peaks(49));
  hold('on');
  s = linspace(0, 6 * pi, 500);
  plot3(25 + 20 * cos(s), 25 + 20 * sin(s), linspace(-8, 10, 500), 'r', 'LineWidth', 3);
  hold('off');
end
%=============================================================================
function sceneSurfScatter3()
  [X, Y, Z] = peaks(41);
  surf(X, Y, Z, 'EdgeColor', 'none');
  hold('on');
  [P, Q] = meshgrid(linspace(-3, 3, 9));
  scatter3(P(:), Q(:), 0 * P(:) + 2, 40, 'k', 'filled');
  hold('off');
end
%=============================================================================
function sceneScatter3Spiral()
  s = linspace(0, 20 * pi, 2000);
  scatter3(s .* cos(s), s .* sin(s), s, 30, s, 'filled');
end
%=============================================================================
function sceneQuiver3Field()
  [P, Q] = meshgrid(linspace(-2, 2, 9));
  R = P .* exp(-P .^ 2 - Q .^ 2);
  quiver3(P, Q, R, -Q, P, 0 * P + 0.3);
end
%=============================================================================
function sceneContour3Peaks()
  [X, Y, Z] = peaks(41);
  contour3(X, Y, Z, 15);
end
%=============================================================================
function sceneStem3Grid()
  [P, Q] = meshgrid(1:6);
  stem3(P, Q, sin(P) + cos(Q), 'filled');
end
%=============================================================================
function sceneBar3Small()
  bar3(magic(4));
end
%=============================================================================
function sceneSurfText3()
  [X, Y, Z] = peaks(41);
  surf(X, Y, Z);
  text(0, 0, 9, 'top', 'FontSize', 14);
  text(-3, -3, -6, 'low corner');
end
%=============================================================================
function sceneLinesStyles()
  t = linspace(0, 2 * pi, 200);
  plot(t, sin(t), '-', t, cos(t), '--', t, sin(2 * t), ':', t, cos(2 * t), '-.');
  grid('on');
end
%=============================================================================
function sceneLinesWide()
  x = linspace(0, 2 * pi, 60);
  plot(x, sin(x), 'LineWidth', 6);
  hold('on');
  plot(x, sign(sin(3 * x)), 'LineWidth', 6);
  hold('off');
end
%=============================================================================
function sceneLinesMarkers()
  x = linspace(0, 2 * pi, 25);
  plot(x, sin(x), '-o', x, cos(x), '-s', x, sin(x) .* cos(x), '-^', x, 0.5 * sin(2 * x), '-d');
end
%=============================================================================
function sceneLinesDense()
  x = linspace(0, 100, 200000);
  plot(x, sin(x) .* cos(31 * x));
end
%=============================================================================
function sceneScatterColors()
  s = linspace(0, 1, 400);
  scatter(cos(40 * s) .* s, sin(40 * s) .* s, 20 + 60 * s, s, 'filled');
end
%=============================================================================
function sceneBarGroups()
  bar([1 2 3; 2 3 1; 3 1 2; 2 2 2]);
end
%=============================================================================
function sceneHistogramNormal()
  histogram(sin(linspace(0, 50, 5000)) + cos(linspace(0, 31, 5000)), 30);
end
%=============================================================================
function sceneAreaStack()
  x = (1:20)';
  area(x, [sin(x / 3) + 2, cos(x / 4) + 2, 0 * x + 1]);
end
%=============================================================================
function sceneContourPeaks()
  [X, Y, Z] = peaks(41);
  contour(X, Y, Z, 15);
end
%=============================================================================
function sceneContourfPeaks()
  [X, Y, Z] = peaks(41);
  contourf(X, Y, Z, 12);
end
%=============================================================================
function sceneImagescPeaks()
  imagesc(peaks(60));
  colorbar();
end
%=============================================================================
function sceneErrorbarBasic()
  x = 1:10;
  errorbar(x, sqrt(x), 0.2 + 0.05 * x, '-o');
end
%=============================================================================
function scenePolarRose()
  t = linspace(0, 2 * pi, 200);
  polarplot(t, abs(sin(3 * t)));
end
%=============================================================================
function sceneStairsSteps()
  stairs(1:12, mod((1:12) .^ 2, 7));
end
%=============================================================================
function scenePieShares()
  pie([4 3 2 1]);
end
%=============================================================================
function sceneAxesLog()
  x = logspace(0, 3, 50);
  loglog(x, x .^ 1.5, '-o');
  grid('on');
end
%=============================================================================
function sceneAxesReversed()
  [X, Y, Z] = peaks(41);
  surf(X, Y, Z);
  set(gca, 'XDir', 'reverse', 'ZDir', 'reverse');
end
%=============================================================================
function sceneAxesEqual3d()
  [A, B, C] = sphere(20);
  surf(A * 2, B, C * 0.5);
  axis('equal');
end
%=============================================================================
function sceneAxesBoxGridMinor()
  t = linspace(0, 2 * pi, 200);
  plot3(cos(t), sin(t), t);
  box('on');
  grid('on');
  set(gca, 'XMinorGrid', 'on', 'YMinorGrid', 'on', 'ZMinorGrid', 'on');
end
%=============================================================================
function sceneAxesPerspective()
  [X, Y, Z] = peaks(41);
  surf(X, Y, Z);
  camproj('perspective');
end
%=============================================================================
function sceneViewTop()
  [X, Y, Z] = peaks(41);
  surf(X, Y, Z);
  view(2);
end
%=============================================================================
function sceneViewLow()
  [X, Y, Z] = peaks(41);
  surf(X, Y, Z);
  view(-120, 10);
end
%=============================================================================
function sceneColorbarSurf()
  [X, Y, Z] = peaks(41);
  surf(X, Y, Z);
  colormap(hot(32));
  colorbar();
end
%=============================================================================
function sceneLegendLines()
  t = linspace(0, 2 * pi, 200);
  plot(t, sin(t), t, cos(t), t, sin(t) .* cos(t));
  legend('sin', 'cos', 'product');
  title('Three curves');
  xlabel('angle');
  ylabel('value');
end
%=============================================================================
function sceneSubplotMixed()
  t = linspace(0, 2 * pi, 200);
  subplot(2, 2, 1);
  surf(peaks(20));
  subplot(2, 2, 2);
  plot(t, sin(t));
  subplot(2, 2, 3);
  contourf(peaks(30), 8);
  subplot(2, 2, 4);
  mesh(peaks(20));
end
%=============================================================================
function sceneTiledMixed()
  t = linspace(0, 2 * pi, 200);
  tiledlayout(1, 2);
  nexttile();
  surf(peaks(20));
  title('left');
  nexttile();
  scatter3(cos(t), sin(t), t, 20, t, 'filled');
  title('right');
end
%=============================================================================
function sceneTextAnnotations()
  t = linspace(0, 2 * pi, 200);
  plot(t, sin(t));
  text(pi / 2, 1, 'peak', 'HorizontalAlignment', 'center', 'VerticalAlignment', 'bottom');
  text(pi, 0, 'rotated', 'Rotation', 45);
  title('Annotations');
end
%=============================================================================
function litSphere(mode)
  [A, B, C] = sphere(40);
  surf(A, B, C, 'EdgeColor', 'none', 'FaceColor', [0.8 0.3 0.2]);
  axis('equal');
  light('Position', [1 -1 1]);
  lighting(mode);
  material('shiny');
end
%=============================================================================
