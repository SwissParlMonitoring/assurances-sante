let THEMATIC_CATEGORIES = [];

function keywordPattern(expression, flags) {
    return new RegExp(
        '(?<![\\p{L}\\p{N}])(?:' + expression + ')(?![\\p{L}\\p{N}])',
        flags + 'u'
    );
}

async function loadThematicCategories() {
    const response = await fetch('keywords.json');
    if (!response.ok) throw new Error('keywords.json: ' + response.status);
    THEMATIC_CATEGORIES = (await response.json()).map(category => ({
        ...category,
        wordPattern: keywordPattern(category.words, 'i'),
        acronymPattern: category.acronyms ? keywordPattern(category.acronyms, '') : null
    }));
}

function matchThematicCategories(text) {
    return THEMATIC_CATEGORIES.filter(category =>
        category.wordPattern.test(text) || category.acronymPattern?.test(text)
    ).map(category => category.id);
}
