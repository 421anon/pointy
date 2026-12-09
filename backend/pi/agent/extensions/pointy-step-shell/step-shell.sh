set -euo pipefail

step=$1
command=$2
inputs_expression=$3
worktree=$POINTY_AGENT_WORKTREE
installable="path:$worktree#pointy.steps.\"$step\""
nix_flags=(--extra-experimental-features "nix-command flakes pipe-operators")

inputs=$(nix "${nix_flags[@]}" eval --raw "$installable" --apply "$inputs_expression")

dependency_links=()
package_specs=()
missing_steps=()
declare -A seen_dependencies=()
declare -A seen_packages=()
while read -r kind qualifier path drv; do
	[ -n "$kind" ] || continue
	case $kind in
	dependency)
		if [ -z "${seen_dependencies[$qualifier]+x}" ]; then
			seen_dependencies[$qualifier]=1
			if nix "${nix_flags[@]}" path-info "$path" >/dev/null 2>&1; then
				dependency_links+=("$qualifier=$path")
			else
				missing_steps+=("$qualifier")
			fi
		fi
		;;
	package)
		if [ -z "${seen_packages[$path]+x}" ]; then
			seen_packages[$path]=1
			package_specs+=("$qualifier|$path|$drv")
		fi
		;;
	esac
done <<<"$inputs"

if ((${#missing_steps[@]})); then
	printf 'Step %s has no output yet. step_shell never builds dependencies: ask the user to run it.\n' "${missing_steps[@]}" >&2
	exit 1
fi

all_local_builds() {
	local dry_run line in_builds=0
	local build_drvs=()
	dry_run=$(nix-store --realise --dry-run "${1%%^*}" 2>&1) || return 1
	while IFS= read -r line; do
		case $line in
		"this derivation will be built:" | "these "*" derivations will be built:")
			in_builds=1
			;;
		"  /"*)
			if ((in_builds)); then
				build_drvs+=("${line#"  "}")
			fi
			;;
		*)
			in_builds=0
			;;
		esac
	done <<<"$dry_run"
	((${#build_drvs[@]} == 0)) ||
		nix "${nix_flags[@]}" derivation show "${build_drvs[@]}" 2>/dev/null |
		jq -e --argjson n "${#build_drvs[@]}" '(.derivations // .) | length == $n and all(.[]; .env.preferLocalBuild == "1")' >/dev/null
}

packages=()
missing_packages=()
for spec in "${package_specs[@]}"; do
	IFS='|' read -r mode path drv <<<"$spec"
	if nix "${nix_flags[@]}" path-info "$path" >/dev/null 2>&1; then
		packages+=("$path")
	elif nix "${nix_flags[@]}" build --no-link --max-jobs 0 --builders "" "$drv" >/dev/null 2>&1; then
		packages+=("$path")
	elif [ "$mode" = "local" ] && all_local_builds "$drv" && nix "${nix_flags[@]}" build --no-link "$drv" >/dev/null 2>&1; then
		packages+=("$path")
	else
		missing_packages+=("${path#/nix/store/*-}")
	fi
done

if ((${#missing_packages[@]})); then
	printf 'Some tools for step %s are not cached yet (%s) and need a full build; run the step on the platform to populate them.\n' "$step" "$(IFS=', '; echo "${missing_packages[*]}")" >&2
fi

directory=$HOME/steps/$step
mkdir -p "$directory/out" "$HOME/tmp"
find "$directory" -mindepth 1 -maxdepth 1 -type l -delete
if [ -d "$worktree/srcFiles/$step" ]; then
	find "$worktree/srcFiles/$step" -mindepth 1 -maxdepth 1 -exec ln -s {} "$directory" \;
fi
for link in "${dependency_links[@]}"; do
	ln -sfn "${link#*=}" "$directory/${link%%=*}"
done

set +euo pipefail
export TMPDIR=$HOME/tmp
for ((i = ${#packages[@]} - 1; i >= 0; i--)); do
	package=${packages[i]}
	if [ -d "$package/bin" ]; then
		PATH=$package/bin:$PATH
	fi
done
cd "$directory" || exit
bash -c "$command"
status=$?
exit "$status"
