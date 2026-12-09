step:
let
  flatten =
    list:
    builtins.concatLists (map (value: if builtins.isList value then flatten value else [ value ]) list);
  argValues = flatten (builtins.attrValues step.meta.pointy.args);
  isStep = value: builtins.isAttrs value && (value.meta.pointy.id or null) != null;
  dependencies = builtins.filter isStep argValues;
  dependencyOutPaths = map (dependency: dependency.outPath) dependencies;
  isPackage =
    value:
    builtins.isAttrs value
    && (value ? outPath)
    && (value ? drvPath)
    && !(isStep value)
    && !(builtins.elem value.outPath dependencyOutPaths);
  binOutput =
    package:
    if package ? bin && builtins.isAttrs package.bin && (package.bin ? outPath) && (package.bin ? drvPath) then
      package.bin
    else if package ? out && builtins.isAttrs package.out && (package.out ? outPath) && (package.out ? drvPath) then
      package.out
    else
      package;
  runtimePackages = map binOutput (
    builtins.filter isPackage (
      flatten [
        (step.devPackages or [ ])
        (step.nativeBuildInputs or [ ])
        (step.buildInputs or [ ])
        (step.propagatedBuildInputs or [ ])
      ]
    )
  );
  packageMode = package: if package.preferLocalBuild or false then "local" else "cached";
  packageOutput = package: package.outputName or "out";
in
builtins.concatStringsSep "" (
  map (dependency: "dependency ${toString dependency.meta.pointy.id} ${dependency.outPath} -\n") dependencies
  ++ map (
    package:
    "package ${packageMode package} ${package.outPath} ${package.drvPath}^${packageOutput package}\n"
  ) runtimePackages
)
