%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--SEQUENTIAL TEST REQUIRED-->
% <--WEIGHT 32-->
skip_testsuite((strcmp(getenv('NELSON_PORTABLE_TEST_RUN'), '1') || iswasm()), ...
  'Native nelson-cli is not available in the portable runtime.');
%=============================================================================
% At startup, a package is loaded after the packages it depends on, whatever
% the order of modules.json: 'nmm_order_app' depends on 'nmm_order_base'.
names = {'nmm_order_base', 'nmm_order_app'};
dependencies = {'{}', '{"nmm_order_base": ">=1.0.0"}'};
previousExternalModulesPath = getenv('NELSON_EXTERNAL_MODULES_PATH');
previousRegistry = getenv('NELSON_NMM_REGISTRY');
previousHelpCacheDir = getenv('NELSON_HELP_CACHE_DIR');
externalModulesRoot = [tempdir(), 'nmm_order_modules/'];
helpCacheRoot = [tempdir(), 'nmm_order_help_cache/'];
sourceRoots = cellfun(@(name) [tempdir(), name, '/'], names, 'UniformOutput', false);
for k = 1:numel(names)
  if isdir(sourceRoots{k}), rmdir(sourceRoots{k}, 's'); end
end
if isdir(externalModulesRoot), rmdir(externalModulesRoot, 's'); end
if isdir(helpCacheRoot), rmdir(helpCacheRoot, 's'); end
mkdir(externalModulesRoot);
mkdir(helpCacheRoot);
setenv('NELSON_EXTERNAL_MODULES_PATH', externalModulesRoot);
setenv('NELSON_HELP_CACHE_DIR', helpCacheRoot);
seedMinimalHelpCache(helpCacheRoot);
try
  registryFile = [tempdir(), 'nmm_order_registry.json'];
  filewrite(registryFile, '{"packages":[]}');
  filewrite([registryFile, '.sha256'], [sha256(registryFile, '-file'), '  nmm_order_registry.json']);
  setenv('NELSON_NMM_REGISTRY', registryFile);
  for k = 1:numel(names)
    root = sourceRoots{k};
    name = names{k};
    mkdir(root);
    mkdir([root, 'etc']);
    mkdir([root, 'help/en_US/xml']);
    mkdir([root, 'tests']);
    filewrite([root, 'module.json'], [
      "{";
      ['  "module": "', name, '",'];
      ['  "title": "', name, '",'];
      "  ""summary"": ""Package load order probe"",";
      "  ""version"": ""1.0.0"",";
      "  ""platforms"": [""all""],";
      "  ""nelson"": "">=1.0.0"",";
      "  ""builtin"": false,";
      "  ""license"": ""BSD-3-Clause"",";
      ['  "dependencies": ', dependencies{k}];
      "}"
      ]);
    filewrite([root, 'builder.m'], [
      "moduleRoot = fileparts(nfilename('fullpath'));";
      ['nmm_build_loader(''', name, ''', moduleRoot);']
      ]);
    filewrite([root, 'etc/startup.m'], ['setenv(''NMM_ORDER_PROBE'', [getenv(''NMM_ORDER_PROBE''), ''', name, ';'']);']);
    filewrite([root, 'etc/finish.m'], '');
    filewrite([root, 'help/en_US/xml/chapter.xml'], '<chapter></chapter>');
    filewrite([root, 'tests/test_placeholder.m'], '');
    nmm('install', root);
  end
  setenv('NMM_ORDER_PROBE', '');
  binpath = modulepath('nelson', 'bin');
  if ispc()
    nelson_exe = ['"', binpath, '/nelson-cli', '"'];
  else
    nelson_exe = [binpath, '/nelson-cli'];
  end
  command = 'disp([''ORDER='', getenv(''NMM_ORDER_PROBE'')]), exit';
  [status, output] = system([nelson_exe, ' --noipc --quiet -e "', command, '"'], 120);
  asserts.isequal(status, 0);
  asserts.istrue(contains(output, 'ORDER=nmm_order_base;nmm_order_app;'));
  nmm('uninstall', 'nmm_order_app');
  nmm('uninstall', 'nmm_order_base');
  setenv('NELSON_NMM_REGISTRY', previousRegistry);
  setenv('NELSON_EXTERNAL_MODULES_PATH', previousExternalModulesPath);
  setenv('NELSON_HELP_CACHE_DIR', previousHelpCacheDir);
  for k = 1:numel(names)
    rmdir(sourceRoots{k}, 's');
  end
  rmdir(externalModulesRoot, 's');
  rmdir(helpCacheRoot, 's');
catch e
  try, nmm('uninstall', 'nmm_order_app'); catch, end
  try, nmm('uninstall', 'nmm_order_base'); catch, end
  setenv('NELSON_NMM_REGISTRY', previousRegistry);
  setenv('NELSON_EXTERNAL_MODULES_PATH', previousExternalModulesPath);
  setenv('NELSON_HELP_CACHE_DIR', previousHelpCacheDir);
  for k = 1:numel(names)
    if isdir(sourceRoots{k}), rmdir(sourceRoots{k}, 's'); end
  end
  if isdir(externalModulesRoot), rmdir(externalModulesRoot, 's'); end
  if isdir(helpCacheRoot), rmdir(helpCacheRoot, 's'); end
  rethrow(e);
end
%=============================================================================
function seedMinimalHelpCache(root)
  for lang = getavailablelanguages()'
    langDir = [root, lang{1}, '/'];
    mkdir(langDir);
    filewrite([langDir, 'index.html'], '<!doctype html><html><body></body></html>');
    filewrite([langDir, 'index.json'], '{}');
  end
end
%=============================================================================
