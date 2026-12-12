%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--GUI MODE-->
%=============================================================================
skip_testsuite(~strcmp(getnelsonmode(), 'GUI'), _('examples gallery tests require GUI mode.'));
%=============================================================================
asserts.isequal(nargin('demo'), 0);
asserts.isequal(nargout('demo'), 0);
%=============================================================================
% In GUI mode the desktop hosts the gallery as a panel: demo opens no WebUI
% window, and the panel builds its catalog from the loaded modules on each
% request, so it follows toolboxes loaded or removed meanwhile.
demo();
demo();
[window, generation, windowCatalog] = nelson.gui.internal.webview('examplesState');
asserts.isequal(window, 0);
asserts.isequal(generation, 0);
asserts.isequal(windowCatalog, '');
initialCatalog = nelson.gui.internal.webview('examplesCatalog');
asserts.istrue(strlength(initialCatalog) > 0);

moduleRoot = tempname();
moduleName = ['demo_test_', strrep(createGUID(), '-', '_')];
cleanup = onCleanup(@() cleanupDemoToolbox(moduleName, moduleRoot));
mkdir(moduleRoot);
mkdir(fullfile(moduleRoot, 'etc'));
mkdir(fullfile(moduleRoot, 'examples'));
filewrite(fullfile(moduleRoot, 'etc', 'startup.m'), '');
filewrite(fullfile(moduleRoot, 'etc', 'finish.m'), '');
filewrite(fullfile(moduleRoot, 'examples', 'toolbox_example.m'), 'disp(''toolbox example'');');
manifest = ['{"schemaVersion":1,"examples":[{"file":"toolbox_example.m",', ...
  '"title":{"en_US":"Toolbox example","fr_FR":"Exemple de toolbox"},', ...
  '"description":{"en_US":"Loaded dynamically.","fr_FR":"Chargé dynamiquement."}}]}'];
filewrite(fullfile(moduleRoot, 'examples', 'index.json'), manifest);
filewrite(fullfile(moduleRoot, 'module.json'), ...
  ['{"title":"', moduleName, '","version":"1.0.0"}']);
addmodule(moduleRoot, moduleName);
asserts.isfalse(contains(initialCatalog, moduleName));

demo();
asserts.istrue(contains(nelson.gui.internal.webview('examplesCatalog'), moduleName));
[window, generation, windowCatalog] = nelson.gui.internal.webview('examplesState');
asserts.isequal(window, 0);
asserts.isequal(generation, 0);
asserts.isequal(windowCatalog, '');

removemodule(moduleName);
asserts.isfalse(contains(nelson.gui.internal.webview('examplesCatalog'), moduleName));
clear cleanup;
%=============================================================================
function cleanupDemoToolbox(moduleName, moduleRoot)
  nelson.gui.internal.webview('closeAll');
  if ismodule(moduleName)
    removemodule(moduleName);
  end
  if isdir(moduleRoot)
    rmdir(moduleRoot, 's');
  end
end
%=============================================================================
