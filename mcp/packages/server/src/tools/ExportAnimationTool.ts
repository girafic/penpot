import { z } from "zod";
import { Tool } from "../Tool";
import { TextResponse, ToolResponse } from "../ToolResponse";
import "reflect-metadata";
import { PenpotMcpServer } from "../PenpotMcpServer";
import { ExecuteCodePluginTask } from "../tasks/ExecuteCodePluginTask";
import { FileUtils } from "../utils/FileUtils";

/**
 * Arguments class for ExportAnimationTool
 */
export class ExportAnimationArgs {
    static schema = {
        boardId: z
            .string()
            .min(1, "boardId cannot be empty")
            .describe(
                "Identifier of the board whose animation (timeline) to export. " +
                    "Special identifier: 'selection' (the board of the first shape the user selected)."
            ),
        format: z
            .enum(["mp4", "webm", "gif", "avif", "sequence", "sprite", "svg", "lottie", "dotlottie", "audio"])
            .optional()
            .describe(
                "The file: a video (mp4, webm), an animated image (gif, avif), the frames as numbered pictures " +
                    "in a ZIP (sequence) or as a sprite sheet in a ZIP (sprite), an animated svg, a Lottie as JSON " +
                    "(lottie) or as a dotLottie (dotlottie), or the sound of the audio clips alone (audio). " +
                    "The board's export settings by default."
            ),
        quality: z.enum(["low", "medium", "high"]).optional().describe("How good it looks, and so how big it is."),
        fps: z.number().int().min(1).max(120).optional().describe("Frames per second, 1 to 120."),
        size: z
            .string()
            .optional()
            .describe("A factor of the board up to 10 ('0.5', '2') or a width or height in pixels ('w1920', 'h720')."),
        loop: z.boolean().optional().describe("Whether a GIF, an AVIF or the CSS of a sprite sheet loops."),
        audio: z.boolean().optional().describe("Whether an MP4 or WebM video has the sound of the audio clips."),
        imageFormat: z.enum(["png", "jpg", "webp"]).optional().describe("The pictures of an image sequence."),
        spriteLayout: z.enum(["grid", "row", "column"]).optional().describe("How a sprite sheet lays out the frames."),
        audioFormat: z.enum(["wav", "m4a"]).optional().describe("The file of the sound alone."),
        includeIds: z.boolean().optional().describe("Whether an SVG gives each layer its name as its id."),
        includeBoundingBox: z.boolean().optional().describe("Whether an SVG starts with a bounding box."),
        outlineText: z.boolean().optional().describe("Whether an SVG has its texts as outlines."),
        filePath: z
            .string()
            .optional()
            .describe(
                "Absolute path to save the file to. If not provided, the user's browser downloads it, " +
                    "as the export panel does."
            ),
        sessionId: Tool.SESSION_ID_SCHEMA,
    };

    boardId!: string;

    format?: string;

    quality?: string;

    fps?: number;

    size?: string;

    loop?: boolean;

    audio?: boolean;

    imageFormat?: string;

    spriteLayout?: string;

    audioFormat?: string;

    includeIds?: boolean;

    includeBoundingBox?: boolean;

    outlineText?: boolean;

    filePath?: string;

    sessionId?: string;
}

/**
 * The file an export gave, as the plugin reports it (see `PenpotUtils.exportAnimation`).
 */
interface AnimationExport {
    name: string;
    mimeType: string;
    size: number;
    notes: string[];
    base64?: string;
}

/**
 * Tool for exporting the animation of a board as a file: a video, an animated image, an image sequence,
 * a sprite sheet, an animated SVG, a Lottie or the sound alone, as the export panel of Penpot does.
 */
export class ExportAnimationTool extends Tool<ExportAnimationArgs> {
    /**
     * Timeout, in seconds, of an export, which renders and encodes every frame in the user's browser
     * and so takes longer than the other tools. Configurable via the
     * PENPOT_MCP_EXPORT_ANIMATION_TIMEOUT_S environment variable.
     */
    private static readonly TIMEOUT_SECS = parseInt(process.env.PENPOT_MCP_EXPORT_ANIMATION_TIMEOUT_S ?? "600", 10);

    /**
     * The names of the export settings the tool passes on to `Timeline.export`.
     */
    private static readonly SETTINGS: (keyof ExportAnimationArgs)[] = [
        "format",
        "quality",
        "fps",
        "size",
        "loop",
        "audio",
        "imageFormat",
        "spriteLayout",
        "audioFormat",
        "includeIds",
        "includeBoundingBox",
        "outlineText",
    ];

    /**
     * Creates a new ExportAnimation tool instance.
     *
     * @param mcpServer - The MCP server instance
     */
    constructor(mcpServer: PenpotMcpServer) {
        let schema: any = ExportAnimationArgs.schema;
        if (!mcpServer.isFileSystemAccessEnabled()) {
            // remove filePath key from schema
            schema = { ...schema };
            delete schema.filePath;
        }
        super(mcpServer, schema);
    }

    public getToolName(): string {
        return "export_animation";
    }

    public getToolDescription(): string {
        let description =
            "Exports the animation of a board (its timeline) as a file, as the export panel of Penpot does: " +
            "a video, an animated image, an image sequence, a sprite sheet, an animated SVG, a Lottie or the " +
            "sound alone, with the board's export settings unless others are given. It renders in the user's " +
            "browser, which shows the frames meanwhile; the page of the board has to be the one open. " +
            "The user's browser downloads the file";
        if (this.mcpServer.isFileSystemAccessEnabled()) {
            description += ", unless a filePath is given to save it to";
        }
        return description + ".";
    }

    /**
     * The code the plugin runs for an export of `args`: it finds the board and exports it.
     *
     * @param args - the validated tool arguments
     */
    public static exportCode(args: ExportAnimationArgs): string {
        const options: Record<string, unknown> = {};
        for (const key of ExportAnimationTool.SETTINGS) {
            if (args[key] !== undefined) {
                options[key] = args[key];
            }
        }
        if (!args.filePath) {
            options.download = true;
        }
        const board =
            args.boardId === "selection"
                ? "let board = penpot.selection[0];\n" +
                  'if (!board) { throw new Error("Nothing is selected"); }\n' +
                  "while (board.parent && board.parent.id !== penpot.root.id) { board = board.parent; }\n"
                : `const board = penpotUtils.findShapeById(${JSON.stringify(args.boardId)});\n`;
        return (
            board +
            'if (!board || board.type !== "board") { throw new Error("No board to export"); }\n' +
            `return penpotUtils.exportAnimation(board, ${JSON.stringify(options)});`
        );
    }

    /**
     * What the tool answers once the plugin exported `file`, saved to `filePath` or downloaded.
     *
     * @param file - the file as the plugin reports it
     * @param filePath - where it was saved, if it was
     */
    public static summary(file: AnimationExport, filePath?: string): string {
        const where = filePath ? `saved to ${filePath}` : "downloaded by the user's browser";
        const notes = file.notes.length > 0 ? ` Notes: ${file.notes.join("; ")}.` : "";
        return `Exported "${file.name}" (${file.mimeType}, ${file.size} bytes), ${where}.${notes}`;
    }

    protected async executeCore(args: ExportAnimationArgs): Promise<ToolResponse> {
        if (args.filePath) {
            if (!this.mcpServer.isFileSystemAccessEnabled()) {
                throw new Error("File system access is not enabled on the MCP server!");
            }
            FileUtils.checkPathIsAbsolute(args.filePath);
        }

        const task = new ExecuteCodePluginTask({ code: ExportAnimationTool.exportCode(args) });
        task.timeoutSecs = ExportAnimationTool.TIMEOUT_SECS;
        const result = await this.mcpServer.pluginBridge.executePluginTask(task, args.sessionId);
        const file = result.data!.result as AnimationExport;

        if (args.filePath) {
            if (!file.base64) {
                throw new Error("The export gave no data to save");
            }
            FileUtils.writeBinaryFile(args.filePath, new Uint8Array(Buffer.from(file.base64, "base64")));
        }
        return new TextResponse(ExportAnimationTool.summary(file, args.filePath));
    }
}
