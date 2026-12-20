// Markdown プレビューの文書言語を日本語にする。
//
// Chrome の `word-break: auto-phrase` (文節単位の折り返し) は、その要素の言語が
// 日本語と判定できるときだけ有効になる。プレビューの <html> には lang が無いので、
// ここで付けておく。書体のフォールバックや読み上げの判定にも効く。
document.documentElement.lang = "ja";

// 組み込みの Mermaid プレビューなどは `body.vscode-dark` を見て `darkMode: true` や
// 暗色向けテーマ (gitGraph / mindmap / ER 等の派生色計算を含む) を選ぶ。
// プレビューは常にライト表示にするため、body のテーマクラスもライト側に揃えておく。
function enforceLightThemeClass() {
	const body = document.body;
	if (!body) return;
	const wasDark =
		body.classList.contains("vscode-dark") ||
		(body.classList.contains("vscode-high-contrast") &&
			!body.classList.contains("vscode-high-contrast-light"));
	if (wasDark) {
		body.classList.remove("vscode-dark", "vscode-high-contrast");
	}
	if (!body.classList.contains("vscode-light")) {
		body.classList.add("vscode-light");
	}
	if (wasDark && document.querySelector(".mermaid svg")) {
		window.dispatchEvent(new CustomEvent("vscode.markdown.updateContent"));
	}
}

function setupThemeObserver() {
	enforceLightThemeClass();
	new MutationObserver(enforceLightThemeClass).observe(document.body, {
		attributes: true,
		attributeFilter: ["class"],
	});
}

if (document.body) {
	setupThemeObserver();
} else {
	document.addEventListener("DOMContentLoaded", setupThemeObserver, { once: true });
}
