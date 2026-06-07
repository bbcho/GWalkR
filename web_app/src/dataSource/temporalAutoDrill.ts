import React from "react";
import type { DraggableFieldState, IRow, IViewField } from "@kanaries/graphic-walker/interfaces";
import type { VizSpecStore } from "@kanaries/graphic-walker/store/visualSpecStore";
import { queryKernelSql } from "./index";

export const TEMPORAL_DRILL_LEVELS = ["year", "quarter", "month", "week", "day", "hour", "minute", "second"] as const;
export type TemporalDrillLevel = (typeof TEMPORAL_DRILL_LEVELS)[number];

type FieldMeta = { key: string; type: string };
type TemporalCounts = Record<TemporalDrillLevel | "exact", number>;
type ViewStateKey = keyof Omit<DraggableFieldState, "filters">;
type InstalledStore = VizSpecStore & {
    __gwalkrOriginalMoveField?: VizSpecStore["moveField"];
};

interface LazyTemporalAutoDrillOptions {
    enabled: boolean;
    endpointPath?: string;
    fieldMetas?: FieldMeta[];
    maxGroups: number;
}

const positionalChannels = new Set<keyof DraggableFieldState>(["columns", "rows"]);
const sourceChannels = new Set<keyof DraggableFieldState>(["dimensions", "measures"]);
const installs = new WeakMap<VizSpecStore, () => void>();

export function quoteIdentifier(identifier: string): string {
    return `"${identifier.replace(/"/g, '""')}"`;
}

export function buildTemporalCardinalitySql(fieldId: string): string {
    const field = quoteIdentifier(fieldId);
    const columns = TEMPORAL_DRILL_LEVELS.map((level) => `approx_count_distinct(date_trunc('${level}', ${field})) AS ${quoteIdentifier(level)}`);
    columns.push(`approx_count_distinct(${field}) AS "exact"`);
    return `SELECT ${columns.join(", ")} FROM "gwalkr_mid_table"`;
}

export function chooseTemporalDrillLevel(counts: Partial<TemporalCounts>, maxGroups: number): TemporalDrillLevel {
    const finestFirst = [...TEMPORAL_DRILL_LEVELS].reverse();
    return finestFirst.find((level) => Number.isFinite(counts[level]) && Number(counts[level]) <= maxGroups) ?? "year";
}

export function isAutoDrillCandidate(field: IViewField, sourceKey: keyof DraggableFieldState, destinationKey: keyof DraggableFieldState, fieldMetas: FieldMeta[]): boolean {
    const meta = fieldMetas.find((item) => item.key === field.fid);
    return (
        sourceChannels.has(sourceKey) &&
        positionalChannels.has(destinationKey) &&
        field.semanticType === "temporal" &&
        field.computed !== true &&
        Boolean(meta && meta.type.startsWith("datetime"))
    );
}

export function autoTemporalFieldName(level: TemporalDrillLevel, field: IViewField): string {
    return `Auto: ${level}(${field.name || field.fid})`;
}

function parseCounts(rows: IRow[]): Partial<TemporalCounts> {
    const first = rows[0] ?? {};
    return Object.fromEntries(
        [...TEMPORAL_DRILL_LEVELS, "exact"].map((level) => [level, Number(first[level])])
    ) as Partial<TemporalCounts>;
}

export function useLazyTemporalAutoDrill(storeRef: React.MutableRefObject<VizSpecStore | null>, options: LazyTemporalAutoDrillOptions) {
    React.useEffect(() => {
        let stopped = false;
        let timer: number | undefined;
        let uninstall: (() => void) | undefined;

        const attach = () => {
            if (stopped) return;
            if (!options.enabled || !options.endpointPath || !options.fieldMetas || options.maxGroups < 1) return;

            const store = storeRef.current;
            if (!store) {
                timer = window.setTimeout(attach, 25);
                return;
            }

            uninstall = installLazyTemporalAutoDrill(store, {
                endpointPath: options.endpointPath,
                fieldMetas: options.fieldMetas,
                maxGroups: options.maxGroups,
            });
        };

        attach();

        return () => {
            stopped = true;
            if (timer !== undefined) window.clearTimeout(timer);
            uninstall?.();
        };
    }, [storeRef, options.enabled, options.endpointPath, options.fieldMetas, options.maxGroups]);
}

function installLazyTemporalAutoDrill(
    store: VizSpecStore,
    options: {
        endpointPath: string;
        fieldMetas: FieldMeta[];
        maxGroups: number;
    }
): () => void {
    installs.get(store)?.();

    const installedStore = store as InstalledStore;
    const originalMoveField = installedStore.__gwalkrOriginalMoveField ?? store.moveField;
    const levelCache = new Map<string, Promise<TemporalDrillLevel>>();

    installedStore.__gwalkrOriginalMoveField = originalMoveField;
    store.moveField = function moveFieldWithTemporalAutoDrill(sourceKey, sourceIndex, destinationKey, destinationIndex) {
        const field = store.currentEncodings[sourceKey]?.[sourceIndex] as IViewField | undefined;
        if (!field || !isAutoDrillCandidate(field, sourceKey, destinationKey, options.fieldMetas)) {
            return originalMoveField.call(store, sourceKey, sourceIndex, destinationKey, destinationIndex);
        }

        const levelPromise =
            levelCache.get(field.fid) ??
            queryKernelSql(buildTemporalCardinalitySql(field.fid), options.endpointPath)
                .then(parseCounts)
                .then((counts) => chooseTemporalDrillLevel(counts, options.maxGroups));
        levelCache.set(field.fid, levelPromise);

        levelPromise
            .then((level) => {
                const currentSourceIndex = store.currentEncodings[sourceKey]?.findIndex((item) => item.fid === field.fid) ?? -1;
                if (currentSourceIndex < 0) {
                    return;
                }
                const source = sourceKey as ViewStateKey;
                const destination = destinationKey as ViewStateKey;
                const name = autoTemporalFieldName(level, field);
                store.createDateTimeDrilledField(source, currentSourceIndex, level, name, "timestamp", field.offset);
                const createdIndex = store.currentEncodings[source].findIndex((item) => item.name === name && item.computed === true);
                if (createdIndex < 0) {
                    originalMoveField.call(store, sourceKey, currentSourceIndex, destinationKey, destinationIndex);
                    return;
                }
                originalMoveField.call(store, source, createdIndex, destination, destinationIndex);
            })
            .catch(() => {
                const currentSourceIndex = store.currentEncodings[sourceKey]?.findIndex((item) => item.fid === field.fid) ?? -1;
                if (currentSourceIndex >= 0) {
                    originalMoveField.call(store, sourceKey, currentSourceIndex, destinationKey, destinationIndex);
                }
            });
    };

    const uninstall = () => {
        store.moveField = originalMoveField;
        delete installedStore.__gwalkrOriginalMoveField;
        installs.delete(store);
    };
    installs.set(store, uninstall);
    return uninstall;
}
