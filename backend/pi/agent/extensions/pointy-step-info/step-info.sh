set -euo pipefail

steps_csv=$1
search_pattern=$2
want_next_ids=$3
include_notes=$4
info_expression=$5
worktree=$POINTY_AGENT_WORKTREE
nix_flags=(--extra-experimental-features "nix-command flakes pipe-operators")

cd "$worktree"

next_id_in() {
	local dir=$1
	local max=0 file base
	if [ -d "$dir" ]; then
		while IFS= read -r file; do
			base=${file##*/}
			base=${base%.nix}
			if [[ "$base" =~ ^[0-9]+$ ]] && ((base > max)); then
				max=$base
			fi
		done < <(find "$dir" -maxdepth 1 -type f -name '*.nix')
	fi
	printf '%s\n' "$((max + 1))"
}

step_src_files_json() {
	local id=$1
	if [ -d "srcFiles/$id" ]; then
		find "srcFiles/$id" -type f -printf '%P\n' | sort | jq -R . | jq -s .
	else
		printf '[]\n'
	fi
}

step_projects_json() {
	local id=$1
	if [ ! -d projects ]; then
		printf '[]\n'
		return
	fi
	{ rg -l --glob '*.nix' "step\s*=\s*\{[^}]*\bid\s*=\s*${id}\b" projects 2>/dev/null || true; } \
		| sed -n 's|^projects/\([0-9][0-9]*\)\.nix$|\1|p' \
		| sort -nu \
		| jq -R 'tonumber' | jq -s .
}

step_downstream_json() {
	local id=$1
	if [ ! -d steps ]; then
		printf '[]\n'
		return
	fi
	{ rg -l --glob '*.nix' "\bstep\s*=\s*${id}\b" steps 2>/dev/null || true; } \
		| sed -n 's|^steps/\([0-9][0-9]*\)\.nix$|\1|p' \
		| awk -v self="$id" '$1 != self' \
		| sort -nu \
		| jq -R 'tonumber' | jq -s .
}

extract_nix_string() {
	local file=$1
	local key=$2
	sed -n "s/^[[:space:]]*${key}[[:space:]]*=[[:space:]]*\"\(.*\)\";[[:space:]]*$/\1/p" "$file" | head -n 1
}

extract_upstream_fallback_json() {
	local file=$1
	{ rg -o '\bstep\s*=\s*[0-9]+' "$file" 2>/dev/null || true; } \
		| sed -n 's/.*=\s*\([0-9][0-9]*\)$/\1/p' \
		| sort -nu \
		| jq -R 'tonumber' | jq -s .
}

step_file_meta_json() {
	local file=$1
	if [ ! -f "$file" ]; then
		printf '{}\n'
		return
	fi
	if [ "$include_notes" = "true" ]; then
		nix "${nix_flags[@]}" eval --json --file "$file" --apply 's: { name = s.name or ""; note = s.note or ""; }' 2>/dev/null \
			|| jq -n --arg name "$(extract_nix_string "$file" name)" '{name: $name}'
	else
		nix "${nix_flags[@]}" eval --json --file "$file" --apply 's: { name = s.name or ""; }' 2>/dev/null \
			|| jq -n --arg name "$(extract_nix_string "$file" name)" '{name: $name}'
	fi
}

result='{}'

if [ "$want_next_ids" = "true" ]; then
	next_step=$(next_id_in steps)
	next_project=$(next_id_in projects)
	result=$(jq --argjson ns "$next_step" --argjson np "$next_project" '. + {nextStepId: $ns, nextProjectId: $np}' <<<"$result")
fi

if [ -n "$steps_csv" ]; then
	IFS=',' read -r -a requested_ids <<<"$steps_csv"
	nix_ids_list="[ $(printf '%s ' "${requested_ids[@]}") ]"
	eval_ok=0
	evaluated='[]'
	if evaluated=$(nix "${nix_flags[@]}" eval --json "path:$worktree#pointy.steps" --apply "steps: (${info_expression}) steps ${nix_ids_list}" 2>/dev/null); then
		eval_ok=1
	fi

	step_items=()
	for id in "${requested_ids[@]}"; do
		src_json=$(step_src_files_json "$id")
		proj_json=$(step_projects_json "$id")
		down_json=$(step_downstream_json "$id")
		file_meta=$(step_file_meta_json "steps/$id.nix")
		if ((eval_ok)); then
			base=$(jq --argjson id "$id" 'map(select(.id == $id)) | .[0]' <<<"$evaluated")
			out_path=$(jq -r '.outputPath // ""' <<<"$base")
			built=false
			if [ -n "$out_path" ] && nix "${nix_flags[@]}" path-info "$out_path" >/dev/null 2>&1; then
				built=true
			fi
			item=$(jq \
				--argjson meta "$file_meta" \
				--argjson src "$src_json" \
				--argjson projs "$proj_json" \
				--argjson down "$down_json" \
				--argjson built "$built" \
				'. + $meta + {srcFiles: $src, projects: $projs, downstreamSteps: $down, built: $built, upstreamSteps: ((.upstreamSteps // []) | map(tonumber? // .) | unique | sort)}' <<<"$base")
		elif [ -f "steps/$id.nix" ]; then
			step_type=$(extract_nix_string "steps/$id.nix" type)
			up_json=$(extract_upstream_fallback_json "steps/$id.nix")
			item=$(jq -n \
				--argjson id "$id" \
				--argjson meta "$file_meta" \
				--arg type "$step_type" \
				--argjson src "$src_json" \
				--argjson projs "$proj_json" \
				--argjson up "$up_json" \
				--argjson down "$down_json" \
				'({id: $id, exists: true, type: $type, upstreamSteps: $up, downstreamSteps: $down, projects: $projs, srcFiles: $src, outputPath: null, built: false, evalFallback: true} + $meta)')
		else
			item=$(jq -n --argjson id "$id" '{id: $id, exists: false}')
		fi
		step_items+=("$item")
	done
	steps_json=$(printf '%s\n' "${step_items[@]}" | jq -s .)
	result=$(jq --argjson steps "$steps_json" '. + {steps: $steps}' <<<"$result")
fi

if [ -n "$search_pattern" ]; then
	matched_ids=$(
		{
			if [ -d steps ]; then
				if [ "$include_notes" = "true" ]; then
					rg -l -i --glob '*.nix' -- "$search_pattern" steps 2>/dev/null || true
				else
					rg -n -i --glob '*.nix' '^\s*(name|type)\s*=' steps 2>/dev/null \
						| rg -i -- "$search_pattern" 2>/dev/null \
						| cut -d: -f1 || true
				fi
			fi
			if [ -d srcFiles ]; then
				find srcFiles -type f 2>/dev/null | rg -i -- "$search_pattern" 2>/dev/null | sed -n 's|^srcFiles/\([0-9][0-9]*\)/.*|steps/\1.nix|p' || true
			fi
		} | sed -n 's|^steps/\([0-9][0-9]*\)\.nix$|\1|p' | sort -nu
	)

	if [ -z "$matched_ids" ]; then
		matches_json='[]'
	else
		matched_files=()
		while IFS= read -r id; do
			[ -n "$id" ] && [ -f "steps/$id.nix" ] && matched_files+=("steps/$id.nix")
		done <<<"$matched_ids"

		if ((${#matched_files[@]})); then
			meta_tsv=$(
				awk '
					FNR == 1 {
						if (id != "") print id "\t" name "\t" type
						file = FILENAME
						sub(/^steps\//, "", file)
						sub(/\.nix$/, "", file)
						id = file
						name = ""
						type = ""
					}
					/^[[:space:]]*name[[:space:]]*=[[:space:]]*".*";[[:space:]]*$/ {
						v = $0
						sub(/^[[:space:]]*name[[:space:]]*=[[:space:]]*"/, "", v)
						sub(/";[[:space:]]*$/, "", v)
						if (name == "") name = v
					}
					/^[[:space:]]*type[[:space:]]*=[[:space:]]*".*";[[:space:]]*$/ {
						v = $0
						sub(/^[[:space:]]*type[[:space:]]*=[[:space:]]*"/, "", v)
						sub(/";[[:space:]]*$/, "", v)
						if (type == "") type = v
					}
					END {
						if (id != "") print id "\t" name "\t" type
					}
				' "${matched_files[@]}"
			)
			src_tsv=$(
				if [ -d srcFiles ]; then
					find srcFiles -type f -printf '%P\n' 2>/dev/null | awk -F/ 'NF >= 2 && $1 ~ /^[0-9]+$/ { id = $1; sub(/^[0-9]+\//, ""); print id "\t" $0 }' | sort
				fi
			)
			matches_json=$(
				jq -R -s --arg src "$src_tsv" '
					($src | split("\n") | map(select(length > 0) | split("\t")) | reduce .[] as $row ({}; .[$row[0]] += [$row[1]])) as $srcs |
					split("\n") | map(select(length > 0) | split("\t") | {
						id: (.[0] | tonumber),
						name: (.[1] // ""),
						type: (.[2] // ""),
						srcFiles: ($srcs[.[0]] // [])
					})
				' <<<"$meta_tsv"
			)
		else
			matches_json='[]'
		fi
	fi
	result=$(jq --argjson matches "$matches_json" '. + {matches: $matches}' <<<"$result")
fi

jq . <<<"$result"
