const { test, expect } = require('@playwright/test');
const { spawn } = require('child_process');
const http = require('http');
const path = require('path');

const root = path.resolve(__dirname, '..', '..');
const port = Number(process.env.GWALKR_E2E_PORT || 3857);
const baseURL = `http://127.0.0.1:${port}`;
const encodedId = 'aWQ=';
const encodedValue = 'dmFsdWU=';
const encodedEventTime = 'ZXZlbnRfdGltZQ==';

function waitForHttp(url, timeoutMs = 60000) {
    const started = Date.now();
    return new Promise((resolve, reject) => {
        const poll = () => {
            const req = http.get(url, (res) => {
                res.resume();
                resolve();
            });
            req.on('error', () => {
                if (Date.now() - started > timeoutMs) {
                    reject(new Error(`Timed out waiting for ${url}`));
                } else {
                    setTimeout(poll, 250);
                }
            });
            req.setTimeout(1000, () => {
                req.destroy();
            });
        };
        poll();
    });
}

async function dragFieldToChannel(page, fieldName, channelName) {
    const channelDroppables = {
        'X-Axis': 'columns',
        'Y-Axis': 'rows',
    };
    const field = page.getByRole('button', { name: fieldName }).first();
    const channel = page.locator(`[data-rbd-droppable-id="${channelDroppables[channelName]}"]`).first();
    await expect(field).toBeVisible();
    await expect(channel).toBeVisible();

    const source = await field.boundingBox();
    const target = await channel.boundingBox();
    if (!source || !target) {
        throw new Error(`Could not locate drag source ${fieldName} or channel ${channelName}`);
    }

    await page.mouse.move(source.x + source.width / 2, source.y + source.height / 2);
    await page.mouse.down();
    await page.mouse.move(target.x + target.width / 2, target.y + target.height / 2, { steps: 12 });
    await page.mouse.up();
}

test.describe('lazy Parquet GWalkR', () => {
    test.setTimeout(90000);

    let app;
    let output = '';

    test.beforeAll(async ({}, testInfo) => {
        testInfo.setTimeout(90000);
        app = spawn('Rscript', ['--vanilla', 'tests/e2e/lazy-parquet-app.R'], {
            cwd: root,
            env: {
                ...process.env,
                GWALKR_ROOT: root,
                PORT: String(port),
            },
            stdio: ['ignore', 'pipe', 'pipe'],
        });

        app.stdout.on('data', (data) => {
            output += data.toString();
        });
        app.stderr.on('data', (data) => {
            output += data.toString();
        });

        app.on('exit', (code) => {
            if (code !== null && code !== 0) {
                output += `\nR app exited with code ${code}`;
            }
        });

        await waitForHttp(baseURL).catch((error) => {
            throw new Error(`${error.message}\n\nR output:\n${output}`);
        });
    });

    test.afterAll(async () => {
        if (app && !app.killed) {
            app.kill('SIGTERM');
        }
    });

    test('renders without embedding raw rows and serves SQL endpoint data', async ({ page, request }) => {
        const endpointRequests = [];
        const consoleWarnings = [];
        page.on('request', (req) => {
            if (req.url().includes('sql=')) {
                endpointRequests.push(req.url());
            }
        });
        page.on('console', (msg) => {
            if (msg.type() === 'warning') {
                consoleWarnings.push(msg.text());
            }
        });
        await page.addInitScript(() => {
            window.__gwalkrKernelEvents = [];
            window.addEventListener('gwalkr:kernel-query', (event) => {
                window.__gwalkrKernelEvents.push(event.detail);
            });
        });
        await page.goto(baseURL);
        await page.waitForFunction(() => Array.from(document.querySelectorAll('*')).some((el) => el.shadowRoot), null, { timeout: 30000 });
        const firstEndpointResponse = page.waitForResponse((response) => response.url().includes('sql=') && response.ok(), { timeout: 30000 });
        await page.getByRole('tab', { name: 'Data' }).click();
        const endpointResponse = await firstEndpointResponse;

        const html = await page.content();
        expect(html).not.toContain('"dataSource":[{"');
        expect(html).not.toContain('alpha');
        expect(html).not.toContain('beta');

        const firstEndpointURL = endpointResponse.url();
        const firstSQL = new URL(firstEndpointURL).searchParams.get('sql') || '';
        expect(firstSQL).toContain('gwalkr_mid_table');
        expect(endpointRequests.every((url) => url.length < 20000)).toBeTruthy();

        const endpointURL = new URL(firstEndpointURL);
        endpointURL.searchParams.set('sql', 'SELECT count(*) AS n FROM "gwalkr_mid_table"');
        const missResponse = await request.get(endpointURL.toString());
        expect(missResponse.ok()).toBeTruthy();
        expect(missResponse.headers()['x-gwalkr-cache']).toBe('miss');
        expect(missResponse.headers()['x-gwalkr-row-count']).toBe('1');
        expect(Number(missResponse.headers()['x-gwalkr-json-bytes'])).toBeGreaterThan(0);
        expect(await missResponse.json()).toEqual([{ n: 1201 }]);

        const hitResponse = await request.get(endpointURL.toString());
        expect(hitResponse.ok()).toBeTruthy();
        expect(hitResponse.headers()['x-gwalkr-cache']).toBe('hit');
        expect(hitResponse.headers()['x-gwalkr-row-count']).toBe('1');
        expect(Number(hitResponse.headers()['x-gwalkr-json-bytes'])).toBeGreaterThan(0);
        expect(await hitResponse.json()).toEqual([{ n: 1201 }]);

        endpointURL.searchParams.set('sql', `SELECT * FROM "gwalkr_mid_table" WHERE "${encodedId}" > 10`);
        const emptyResponse = await request.get(endpointURL.toString());
        expect(emptyResponse.ok()).toBeTruthy();
        expect(await emptyResponse.json()).toEqual([]);

        endpointURL.searchParams.set('sql', "SELECT * FROM read_parquet('/tmp/gwalkr-out.parquet')");
        const blockedResponse = await request.get(endpointURL.toString());
        expect(blockedResponse.status()).toBe(400);
        expect((await blockedResponse.json()).error).toContain('blocked SQL token');

        await page.getByRole('tab', { name: 'Visualization' }).click();

        await dragFieldToChannel(page, 'event_time', 'X-Axis');
        await expect(page.getByText('YEAR(event_time)').first()).toBeVisible({ timeout: 30000 });
        await page.getByRole('button', { name: 'Drill down event_time' }).last().click();
        await expect(page.getByText('QUARTER(event_time)').first()).toBeVisible({ timeout: 30000 });
        await page.getByRole('button', { name: 'Drill down event_time' }).last().click();
        await expect(page.getByText('MONTH(event_time)').first()).toBeVisible({ timeout: 30000 });
        await page.getByRole('button', { name: 'Drill up event_time' }).last().click();
        await expect(page.getByText('MONTH(event_time)').first()).not.toBeVisible({ timeout: 30000 });
        await page.getByRole('button', { name: 'Drill down event_time' }).last().click();
        await expect(page.getByText('MONTH(event_time)').first()).toBeVisible({ timeout: 30000 });
        await page.getByRole('button', { name: 'Drill down event_time' }).last().click();
        await expect(page.getByText('DAY(event_time)').first()).toBeVisible({ timeout: 30000 });
        await page.getByRole('button', { name: 'Drill down event_time' }).last().click();
        await expect(page.getByText('HOUR(event_time)').first()).toBeVisible({ timeout: 30000 });

        const chartResponse = page.waitForResponse((response) => {
            if (!response.url().includes('sql=') || !response.ok()) {
                return false;
            }
            const sql = new URL(response.url()).searchParams.get('sql') || '';
            return (
                sql.includes('gwalkr_mid_table') &&
                /EXTRACT\s*\(\s*YEAR\s+FROM/i.test(sql) &&
                /EXTRACT\s*\(\s*QUARTER\s+FROM/i.test(sql) &&
                /EXTRACT\s*\(\s*MONTH\s+FROM/i.test(sql) &&
                /EXTRACT\s*\(\s*DAY\s+FROM/i.test(sql) &&
                /EXTRACT\s*\(\s*HOUR\s+FROM/i.test(sql) &&
                sql.includes(encodedEventTime) &&
                sql.includes(encodedValue)
            );
        }, { timeout: 30000 });
        await dragFieldToChannel(page, 'value', 'Y-Axis');
        const chartEndpointResponse = await chartResponse;
        const chartRows = await chartEndpointResponse.json();

        const sql = new URL(chartEndpointResponse.url()).searchParams.get('sql') || '';
        expect(sql).toContain('gwalkr_mid_table');
        expect(sql).toMatch(/EXTRACT\s*\(\s*YEAR\s+FROM/i);
        expect(sql).toMatch(/EXTRACT\s*\(\s*QUARTER\s+FROM/i);
        expect(sql).toMatch(/EXTRACT\s*\(\s*MONTH\s+FROM/i);
        expect(sql).toMatch(/EXTRACT\s*\(\s*DAY\s+FROM/i);
        expect(sql).toMatch(/EXTRACT\s*\(\s*HOUR\s+FROM/i);
        expect(sql).not.toContain('DATE_TRUNC');
        expect(sql).toContain(encodedEventTime);
        expect(sql).toContain(encodedValue);
        expect(sql).not.toMatch(/LIMIT\s+50000/i);
        expect(chartRows.length).toBeGreaterThan(24);
        expect(chartRows.some((row) => Number(row[`${encodedValue}_sum`]) > 0)).toBeTruthy();

        const canvas = page.locator('canvas.marks').first();
        await expect(canvas).toBeVisible({ timeout: 30000 });
        const pixels = await canvas.evaluate((node) => {
            const context = node.getContext('2d');
            const data = context.getImageData(0, 0, node.width, node.height).data;
            let nonWhite = 0;
            for (let i = 0; i < data.length; i += 4) {
                const visible = data[i + 3] !== 0;
                const white = data[i] > 245 && data[i + 1] > 245 && data[i + 2] > 245;
                if (visible && !white) {
                    nonWhite += 1;
                }
            }
            return { width: node.width, height: node.height, nonWhite };
        });
        expect(pixels.width).toBeGreaterThan(0);
        expect(pixels.height).toBeGreaterThan(0);
        expect(pixels.nonWhite).toBeGreaterThan(100);
        expect(consoleWarnings.filter((text) => text.includes('encoding should be discrete'))).toEqual([]);

        const telemetry = await page.evaluate(() => window.__gwalkrKernelEvents || []);
        expect(telemetry.length).toBeGreaterThan(0);
        expect(telemetry.some((event) => event.rowCount > 0 && event.jsonBytes > 0 && ['network', 'server-cache', 'client-cache', 'in-flight'].includes(event.cacheSource))).toBeTruthy();

        const requestCountBeforeResize = endpointRequests.length;
        await page.setViewportSize({ width: 1365, height: 880 });
        await page.waitForTimeout(500);
        expect(endpointRequests.length).toBe(requestCountBeforeResize);
    });
});
