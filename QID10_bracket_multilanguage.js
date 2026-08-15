Qualtrics.SurveyEngine.addOnload(function() {
    // Language-aware version of the "In het laatste jaar:" bracket.
    // Qualtrics runs ONE JS per question for ALL languages, so the bracket text
    // is looked up from the respondent's current survey language, and the
    // parenthetical part of the answer labels is stripped generically.

    var q = jQuery("#" + this.questionId);

    var table = q.find("table.ChoiceStructure").first();
    if (table.length === 0) { return; }        // mobile accordion → keep full labels

    var headerRow = table.find("tr").first();
    var numAnswerCols = 4;
    var lead = headerRow.children().length - numAnswerCols;
    if (lead < 0) { return; }                  // no real header → keep full labels

    // Bracket label per language (Qualtrics language codes, uppercase)
    var bracketText = {
        "NL":    "In het laatste jaar:",
        "EN":    "In the past year:",
        "EN-GB": "In the past year:",
        "ES":    "En el último año:",
        "ES-ES": "En el último año:",
        "PT":    "No último ano:",
        "PT-BR": "No último ano:",
        "FR":    "Au cours de la dernière année :",
        "IT":    "Nell’ultimo anno:",
        "DE":    "Im letzten Jahr:"
    };

    // Detect current survey language. Three sources, in order:
    // 1. Q_Language embedded data (only resolves if declared in the survey flow)
    // 2. the language dropdown Qualtrics puts on translated surveys
    // 3. the page's html lang attribute
    var lang = "${e://Field/Q_Language}";
    if (!lang) {
        var sel = jQuery("#Q_lang, select[name='Q_lang'], .LanguageSelectorContainer select").first();
        if (sel.length) { lang = sel.val(); }
    }
    if (!lang) { lang = document.documentElement.lang || ""; }
    lang = String(lang).toUpperCase();

    var label = bracketText[lang];
    if (!label) { return; }                    // unknown language → keep full labels, no bracket

    // Strip "(...)" from the answer-column headers, whatever the language
    headerRow.children().slice(lead).each(function() {
        var c = jQuery(this);
        c.html(c.html().replace(/\s*\([^)]*\)\s*/, ""));
    });

    var bracket = "<div style='height:8px;margin:4px 8px 0;" +
                  "border-top:2px solid #666;border-left:2px solid #666;border-right:2px solid #666;'></div>";

    var html = "<tr>";
    for (var i = 0; i < lead + 1; i++) { html += "<td></td>"; }
    html += "<td colspan='" + (numAnswerCols - 1) + "' " +
            "style='text-align:center;font-weight:bold;padding:0 0 2px;vertical-align:bottom;'>" +
            label + bracket + "</td></tr>";
    headerRow.before(html);
});

Qualtrics.SurveyEngine.addOnReady(function()
{
	/*Place your JavaScript here to run when the page is fully displayed*/

});

Qualtrics.SurveyEngine.addOnUnload(function()
{
	/*Place your JavaScript here to run when the page is unloaded*/

});
