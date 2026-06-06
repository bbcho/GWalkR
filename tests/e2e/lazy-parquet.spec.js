const { test, expect } = require('@playwright/test');
const { spawn } = require('child_process');
const http = require('http');
const path = require('path');

const root = path.resolve(__dirname, '..', '..');
const port = Number(process.env.GWALKR_E2E_PORT || 3857);
const baseURL = `http://127.0.0.1:${port}`;

function waitForHttp(url, timeoutMs = 30000) {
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

function extractEndpointPath(html) {
    const match = html.match(/"endpointPath"\s*:\s*"([^"]+)"/);
    return match ? match[1].replace(/\\\//g, '/') : null;
}

test.describe('lazy Parquet GWalkR', () => {
    let app;
    let output = '';

    test.beforeAll(async () => {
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
        page.on('request', (req) => {
            if (req.url().includes('sql=')) {
                endpointRequests.push(req.url());
            }
        });

        await page.goto(baseURL);
        await page.waitForFunction(() => Array.from(document.querySelectorAll('*')).some((el) => el.shadowRoot), null, { timeout: 30000 });

        const html = await page.content();
        expect(html).toContain('endpointPath');
        expect(html).not.toContain('"dataSource":[{"');
        expect(html).not.toContain('alpha');
        expect(html).not.toContain('beta');

        const endpointPath = extractEndpointPath(html);
        expect(endpointPath).toBeTruthy();

        const endpointURL = new URL(endpointPath, baseURL);
        endpointURL.search += `${endpointURL.search ? '&' : '?'}sql=${encodeURIComponent('SELECT count(*) AS n FROM "gwalkr_mid_table" LIMIT 1')}`;
        const response = await request.get(endpointURL.toString());
        expect(response.ok()).toBeTruthy();
        expect(await response.json()).toEqual([{ n: 2 }]);

        expect(endpointRequests.every((url) => url.length < 20000)).toBeTruthy();
    });
});
