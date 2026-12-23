import { test, expect } from '@playwright/test';
import { startForge, ForgeInstance, selectAndRunCommand } from '../helpers/forge-runner';

test.describe('Sterling counterfactuals', () => {
  let forge: ForgeInstance;

  test.afterEach(() => forge?.cleanup());

  test('shows each minimal correction and preserves the diagram after a failed refinement', async ({ page }) => {
    forge = await startForge('e2e/fixtures/unsat-model.frg');
    await page.goto(forge.sterlingUrl);
    await selectAndRunCommand(page, 'unsatRun');

    const panel = page.getByRole('region', { name: 'Counterfactual' });
    const rows = panel.getByRole('row');
    const none = rows.filter({ hasText: 'no edges' });
    const some = rows.filter({ hasText: 'some edges' });
    await expect(some).toContainText('Relaxed', { timeout: 15000 });
    await expect(none).toContainText('Holds');
    await expect(panel).toContainText('edges = none');
    await expect(some).toContainText('unsat-model.frg:11');

    const next = panel.getByRole('button', { name: 'Next counterfactual' });
    await next.click();
    await expect(none).toContainText('Relaxed');
    await expect(some).toContainText('Holds');
    await expect(next).toBeDisabled();
    await panel.getByRole('button', { name: 'Previous counterfactual' }).click();
    await expect(some).toContainText('Relaxed');
    await some.getByRole('checkbox').check();
    await panel.getByRole('button', { name: 'Find counterfactual' }).click();
    await expect(none).toContainText('Relaxed');
    await none.getByRole('checkbox').check();
    await panel.getByRole('button', { name: 'Find counterfactual' }).click();
    await expect(panel.getByRole('status')).toContainText('previous instance is still shown');
    await expect(none).toContainText('Relaxed');
    await panel.getByRole('button', { name: 'Reset' }).click();
    await expect(none.getByRole('checkbox')).not.toBeChecked();
    await expect(some.getByRole('checkbox')).toBeChecked();
  });
});
