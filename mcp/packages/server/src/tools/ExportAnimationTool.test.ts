import assert from "node:assert/strict";
import test from "node:test";
import { ExportAnimationTool } from "./ExportAnimationTool";

test("the code exports the board given with the settings given, downloaded without a path", () => {
    const code = ExportAnimationTool.exportCode({ boardId: "b-1", format: "gif", fps: 15, loop: false });
    assert.match(code, /penpotUtils\.findShapeById\("b-1"\)/);
    assert.match(
        code,
        /penpotUtils\.exportAnimation\(board, \{"format":"gif","fps":15,"loop":false,"download":true\}\)/
    );
});

test("with a path the code asks for the bytes, not a download", () => {
    const code = ExportAnimationTool.exportCode({ boardId: "b-1", filePath: "/tmp/a.mp4" });
    assert.match(code, /penpotUtils\.exportAnimation\(board, \{\}\)/);
});

test("the selection exports the board of the first shape selected", () => {
    const code = ExportAnimationTool.exportCode({ boardId: "selection" });
    assert.match(code, /penpot\.selection\[0\]/);
    assert.match(code, /board\.parent\.id !== penpot\.root\.id/);
    assert.match(code, /board\.type !== "board"/);
});

test("an id is quoted as a string, whatever it holds", () => {
    const code = ExportAnimationTool.exportCode({ boardId: 'x"); alert("y' });
    assert.match(code, /findShapeById\("x\\"\); alert\(\\"y"\)/);
});

test("the answer says what was exported and where it went", () => {
    const file = { name: "Intro.mp4", mimeType: "video/mp4", size: 1234, notes: [] };
    assert.equal(
        ExportAnimationTool.summary(file, "/tmp/intro.mp4"),
        'Exported "Intro.mp4" (video/mp4, 1234 bytes), saved to /tmp/intro.mp4.'
    );
    assert.equal(
        ExportAnimationTool.summary({ ...file, notes: ["audio dropped"] }),
        'Exported "Intro.mp4" (video/mp4, 1234 bytes), downloaded by the user\'s browser. Notes: audio dropped.'
    );
});
