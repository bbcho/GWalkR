import type { IDataQueryPayload, IRow } from "@kanaries/graphic-walker/interfaces";
import { parser_dsl_with_meta } from "@kanaries/gw-dsl-parser";

const KERNEL_CLIENT_CACHE_SIZE = 10;

type KernelCacheEntry = {
    rows: IRow[];
    jsonBytes: number;
};

type KernelQueryCacheSource = "network" | "server-cache" | "client-cache" | "in-flight";

type KernelQueryTelemetry = {
    sql: string;
    elapsedMs: number;
    rowCount: number;
    jsonBytes: number;
    cacheSource: KernelQueryCacheSource;
    serverCache?: string | null;
    serverElapsedMs?: number | null;
    serverRowCount?: number | null;
    serverJsonBytes?: number | null;
};

function jsonByteLength(text: string): number {
    return new Blob([text]).size;
}

function headerNumber(headers: Headers, name: string): number | null {
    const value = headers.get(name);
    if (!value) {
        return null;
    }
    const parsed = Number(value);
    return Number.isFinite(parsed) ? parsed : null;
}

function dispatchKernelTelemetry(detail: KernelQueryTelemetry): void {
    if (typeof window !== "undefined") {
        window.dispatchEvent(new CustomEvent("gwalkr:kernel-query", { detail }));
    }
}

export class KernelQueryClient {
    private readonly cache = new Map<string, KernelCacheEntry>();
    private readonly inFlight = new Map<string, Promise<IRow[]>>();

    constructor(private readonly endpointPath: string) {}

    async query(sql: string): Promise<IRow[]> {
        const cached = this.cache.get(sql);
        if (cached) {
            this.touch(sql);
            dispatchKernelTelemetry({
                sql,
                elapsedMs: 0,
                rowCount: cached.rows.length,
                jsonBytes: cached.jsonBytes,
                cacheSource: "client-cache",
            });
            return cached.rows;
        }

        const running = this.inFlight.get(sql);
        if (running) {
            const started = performance.now();
            const rows = await running;
            dispatchKernelTelemetry({
                sql,
                elapsedMs: performance.now() - started,
                rowCount: rows.length,
                jsonBytes: this.cache.get(sql)?.jsonBytes ?? 0,
                cacheSource: "in-flight",
            });
            return rows;
        }

        const request = this.fetchSql(sql);
        this.inFlight.set(sql, request);
        try {
            return await request;
        } finally {
            this.inFlight.delete(sql);
        }
    }

    private async fetchSql(sql: string): Promise<IRow[]> {
        const started = performance.now();
        const response = await fetch(`${this.endpointPath}&sql=${encodeURIComponent(sql)}`);
        const text = await response.text();
        const jsonBytes = jsonByteLength(text);
        const data = text ? JSON.parse(text) : null;

        if (!response.ok) {
            throw new Error(data?.error ?? `Kernel query failed with status ${response.status}`);
        }

        const rows = (data ?? []) as IRow[];
        this.set(sql, { rows, jsonBytes });

        const serverCache = response.headers.get("x-gwalkr-cache");
        dispatchKernelTelemetry({
            sql,
            elapsedMs: performance.now() - started,
            rowCount: rows.length,
            jsonBytes,
            cacheSource: serverCache === "hit" ? "server-cache" : "network",
            serverCache,
            serverElapsedMs: headerNumber(response.headers, "x-gwalkr-elapsed-ms"),
            serverRowCount: headerNumber(response.headers, "x-gwalkr-row-count"),
            serverJsonBytes: headerNumber(response.headers, "x-gwalkr-json-bytes"),
        });

        return rows;
    }

    private set(sql: string, entry: KernelCacheEntry): void {
        this.cache.set(sql, entry);
        this.touch(sql);

        while (this.cache.size > KERNEL_CLIENT_CACHE_SIZE) {
            const oldest = this.cache.keys().next().value as string | undefined;
            if (!oldest) {
                break;
            }
            this.cache.delete(oldest);
        }
    }

    private touch(sql: string): void {
        const value = this.cache.get(sql);
        if (!value) {
            return;
        }
        this.cache.delete(sql);
        this.cache.set(sql, value);
    }
}

export async function queryKernelSql(sql: string, endpointPath: string): Promise<IRow[]> {
    return new KernelQueryClient(endpointPath).query(sql);
}

export function getDataFromKernelBySql(fieldMetas: { key: string; type: string }[], endpointPath: string) {
    const client = new KernelQueryClient(endpointPath);
    const metaJson = JSON.stringify({ gwalkr_mid_table: fieldMetas });

    return async (payload: IDataQueryPayload) => {
        const sql = parser_dsl_with_meta(
            "gwalkr_mid_table",
            JSON.stringify(payload),
            metaJson
        );
        return client.query(sql);
    };
}
