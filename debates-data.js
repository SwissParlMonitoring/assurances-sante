async function loadDebatesData() {
    const response = await fetch('debates_data.json.gz');
    if (!response.ok) throw new Error('debates_data.json.gz: ' + response.status);

    const bytes = new Uint8Array(await response.arrayBuffer());
    if (bytes[0] === 0x1f && bytes[1] === 0x8b) {
        const stream = new Blob([bytes]).stream().pipeThrough(new DecompressionStream('gzip'));
        return new Response(stream).json();
    }
    return JSON.parse(new TextDecoder().decode(bytes));
}
