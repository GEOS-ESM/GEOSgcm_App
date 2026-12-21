import os
import glob
import argparse
import numpy as np
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
import matplotlib.colors as mcolors

REGIONS = ['global', 'n.hem', 'tropics', 's.hem', 'nw.quad', 'ne.quad',
           'sw.quad', 'se.quad', 'america', 'europe', 'npolar', 'spolar', 'xpolar']
LEVS = [1000, 975, 950, 925, 900, 875, 850, 825, 800, 775, 750, 700, 650, 600, 550,
        500, 450, 400, 350, 300, 250, 225, 200, 175, 150, 125, 100, 70, 50, 30, 20, 10, 7, 5, 3, 2, 1]
VARS = [
    ('pcor', 1), ('ucor', 37), ('vcor', 37), ('tcor', 37), ('qcor', 37), ('hcor', 37),
    ('prms', 1), ('urms', 37), ('vrms', 37), ('trms', 37), ('qrms', 37), ('hrms', 37),
    ('prms_ran', 1), ('urms_ran', 37), ('vrms_ran', 37), ('trms_ran', 37), ('qrms_ran', 37), ('hrms_ran', 37),
    ('prms_bar', 1), ('urms_bar', 37), ('vrms_bar', 37), ('trms_bar', 37), ('qrms_bar', 37), ('hrms_bar', 37),
    ('prms_dis', 1), ('urms_dis', 37), ('vrms_dis', 37), ('trms_dis', 37), ('qrms_dis', 37), ('hrms_dis', 37),
    ('prms_dsp', 1), ('urms_dsp', 37), ('vrms_dsp', 37), ('trms_dsp', 37), ('qrms_dsp', 37), ('hrms_dsp', 37),
]
NREC_PER_STEP = sum(nz for _, nz in VARS)

SCORECARD_ROWS = [
    ('H 250 hPa', 'h', 250),
    ('H 500 hPa', 'h', 500),
    ('H 850 hPa', 'h', 850),
    ('T 250 hPa', 't', 250),
    ('T 500 hPa', 't', 500),
    ('T 850 hPa', 't', 850),
    ('U 250 hPa', 'u', 250),
    ('U 500 hPa', 'u', 500),
    ('U 850 hPa', 'u', 850),
    ('V 250 hPa', 'v', 250),
    ('V 500 hPa', 'v', 500),
    ('V 850 hPa', 'v', 850),
    ('Q 500 hPa', 'q', 500),
    ('Q 700 hPa', 'q', 700),
    ('Q 850 hPa', 'q', 850),
    ('SLP',       'p', None),
]

LEAD_HOURS = [24, 48, 72, 96, 120]
LEAD_IDXS = [h // 6 for h in LEAD_HOURS]
SC_REGIONS = [('n.hem', 'NH (20N-80N)'), ('tropics', 'Tropics (20S-20N)'), ('s.hem', 'SH (80S-20S)')]

def read_stats_exact(path, nt=21, nx=13):
    with open(path, 'rb') as f:
        buf = f.read()
    rec_bytes = 4 + nx * 4 + 4
    nrec = len(buf) // rec_bytes
    raw = np.frombuffer(buf[:nrec * rec_bytes], dtype=np.uint8).reshape(nrec, rec_bytes)
    recs = np.frombuffer(raw[:, 4:4 + nx * 4].tobytes(), dtype='>f4').reshape(nrec, nx).copy()
    recs = np.where(np.abs(recs) > 1e14, np.nan, recs)

    actual_nt = nrec // NREC_PER_STEP
    recs = recs[:actual_nt * NREC_PER_STEP].reshape(actual_nt, NREC_PER_STEP, nx)

    data = {}
    idx = 0
    for v, nz in VARS:
        arr = np.full((nt, nz, nx), np.nan, dtype=np.float32)
        arr[:actual_nt] = recs[:, idx:idx+nz, :]
        data[v] = arr
        idx += nz
    return data

def load_exp(exp_dir, month="*", days=5):
    pattern = os.path.join(exp_dir, f"CYCLED_REPLAY_P10800_C21600_T21600.stats.ERA5_ERA5.{month}.f{days:02d}day", "*.stats.*.data")
    files = sorted(glob.glob(pattern))
    if not files:
        raise FileNotFoundError(f"No .stats.*.data files found matching {pattern}")
    all_cycles = [read_stats_exact(fn) for fn in files]
    stack = {v: np.stack([c[v] for c in all_cycles], axis=0) for v, _ in VARS}
    return stack, len(files)

def print_terminal_summary(base_stack, exp_stack, exp_name, base_name):
    base = {v: np.nanmean(base_stack[v], axis=0) for v, _ in VARS}
    exp = {v: np.nanmean(exp_stack[v], axis=0) for v, _ in VARS}
    z500 = LEVS.index(500)
    z850 = LEVS.index(850)

    print(f"\n120h NH H500 AC -> {base_name}: {base['hcor'][20,z500,1]:.4f}, {exp_name}: {exp['hcor'][20,z500,1]:.4f}", flush=True)
    for reg in ['n.hem', 'tropics', 's.hem']:
        ix = REGIONS.index(reg)
        print(f"\n=== {reg.upper()} ({exp_name} - {base_name}) ===", flush=True)
        for t_idx, hr in [(12, '72h'), (20, '120h')]:
            print(f"  [{hr}] H500 AC: {exp['hcor'][t_idx,z500,ix]-base['hcor'][t_idx,z500,ix]:+.4f} | "
                  f"H500 RMSE: {exp['hrms'][t_idx,z500,ix]-base['hrms'][t_idx,z500,ix]:+.2f} "
                  f"(Ran: {exp['hrms_ran'][t_idx,z500,ix]-base['hrms_ran'][t_idx,z500,ix]:+.2f}, "
                  f"Bar: {exp['hrms_bar'][t_idx,z500,ix]-base['hrms_bar'][t_idx,z500,ix]:+.2f}) | "
                  f"T850 Bar: {exp['trms_bar'][t_idx,z850,ix]-base['trms_bar'][t_idx,z850,ix]:+.3f} | "
                  f"Q850 Bar: {exp['qrms_bar'][t_idx,z850,ix]-base['qrms_bar'][t_idx,z850,ix]:+.5f}", flush=True)

def build_matrices(base_stack, exp_stack, metric='cor'):
    results = {}
    for reg_key, reg_title in SC_REGIONS:
        ix = REGIONS.index(reg_key)
        norm_mat = np.zeros((len(SCORECARD_ROWS), len(LEAD_HOURS)))
        diff_mat = np.zeros((len(SCORECARD_ROWS), len(LEAD_HOURS)))
        pval_mat = np.ones((len(SCORECARD_ROWS), len(LEAD_HOURS)))

        for r_i, (_, vbase, lev) in enumerate(SCORECARD_ROWS):
            vname = f"{vbase}{metric}"
            z_i = 0 if lev is None else LEVS.index(lev)
            for c_i, t_i in enumerate(LEAD_IDXS):
                b_vals = base_stack[vname][:, t_i, z_i, ix]
                e_vals = exp_stack[vname][:, t_i, z_i, ix]
                diffs = e_vals - b_vals
                mean_diff = np.nanmean(diffs)
                diff_mat[r_i, c_i] = mean_diff

                valid = np.isfinite(diffs)
                if np.sum(valid) > 1:
                    std_d = np.nanstd(diffs[valid], ddof=1)
                    if std_d > 0:
                        t_stat = abs(mean_diff) / (std_d / np.sqrt(np.sum(valid)))
                        pval_mat[r_i, c_i] = 0.04 if t_stat >= 2.57 else (0.09 if t_stat >= 2.01 else 0.5)

                if metric == 'cor':
                    norm_mat[r_i, c_i] = np.clip(mean_diff / 0.05, -1.0, 1.0)
                else:
                    b_mean = np.nanmean(b_vals)
                    rel = -(mean_diff / b_mean) if b_mean > 0 else 0.0
                    norm_mat[r_i, c_i] = np.clip(rel / 0.10, -1.0, 1.0)

        results[reg_key] = (reg_title, norm_mat, diff_mat, pval_mat)
    return results

def render_png(results, exp_name, base_name, ncycles, metric, out_png):
    cmap = mcolors.LinearSegmentedColormap.from_list(
        'cherry_royal', ['#C8102E', '#F87171', '#FFFFFF', '#60A5FA', '#1D4ED8']
    )

    fig, axes = plt.subplots(1, 3, figsize=(16, 7.5), sharey=True)
    title_metric = "Anomaly Correlation (ACC)" if metric == 'cor' else "RMSE"
    fig.suptitle(
        f"NWP Verification Scorecard: {exp_name} vs. {base_name} ({ncycles} Cycles, Jul 2026)\n"
        f"Metric: {title_metric} | Royal Blue = Better, Crisp Cherry Red = Worse (* p < 0.05)",
        fontsize=13, fontweight='bold', y=0.98
    )

    row_labels = [r[0] for r in SCORECARD_ROWS]
    col_labels = [f"{h}h" for h in LEAD_HOURS]

    for ax, (reg_key, _) in zip(axes, SC_REGIONS):
        reg_title, norm_mat, diff_mat, pval_mat = results[reg_key]
        ax.imshow(norm_mat, cmap=cmap, vmin=-1.0, vmax=1.0, aspect='auto')
        ax.set_title(reg_title, fontsize=11, fontweight='bold', pad=8)
        ax.set_xticks(range(len(col_labels)))
        ax.set_xticklabels(col_labels, fontsize=9.5, fontweight='bold')
        ax.set_yticks(range(len(row_labels)))
        if ax is axes[0]:
            ax.set_yticklabels(row_labels, fontsize=9.5, fontweight='bold')

        ax.set_xticks(np.arange(-0.5, len(col_labels), 1), minor=True)
        ax.set_yticks(np.arange(-0.5, len(row_labels), 1), minor=True)
        ax.grid(which='minor', color='#CBD5E1', linestyle='-', linewidth=0.8)
        ax.tick_params(which='minor', bottom=False, left=False)

        for r in range(len(row_labels)):
            vbase = SCORECARD_ROWS[r][1]
            for c in range(len(col_labels)):
                val = diff_mat[r, c]
                nval = norm_mat[r, c]
                sig = "*" if pval_mat[r, c] < 0.05 else ""
                if metric == 'cor':
                    txt = f"{val:+.3f}{sig}"
                elif vbase == 'q':
                    txt = f"{val*1e3:+.2f}{sig}"
                else:
                    txt = f"{val:+.2f}{sig}"
                txt_color = 'white' if abs(nval) > 0.55 else '#0F172A'
                ax.text(c, r, txt, ha='center', va='center', fontsize=8,
                        fontweight='bold' if sig else 'normal', color=txt_color)

    plt.tight_layout(rect=[0, 0.02, 1, 0.92])
    fig.savefig(out_png, dpi=180)
    plt.close(fig)

def render_html(acc_res, rms_res, exp_name, base_name, ncycles, out_html):
    def cell_style(nval):
        if nval >= 0.6:
            return "background:#1D4ED8;color:#FFFFFF;font-weight:bold;"
        elif nval >= 0.2:
            return "background:#93C5FD;color:#0F172A;"
        elif nval <= -0.6:
            return "background:#C8102E;color:#FFFFFF;font-weight:bold;"
        elif nval <= -0.2:
            return "background:#FCA5A5;color:#0F172A;"
        return "background:#F8FAFC;color:#334155;"

    lines = [
        "<!DOCTYPE html>",
        f"<html><head><meta charset='utf-8'><title>NWP Scorecard: {exp_name} vs {base_name}</title>",
        "<style>",
        "  body { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif; margin: 24px; color: #0F172A; }",
        "  h1 { font-size: 20px; margin-bottom: 4px; }",
        "  p.sub { color: #475569; margin-top: 0; font-size: 13px; }",
        "  table { border-collapse: collapse; margin-bottom: 28px; font-size: 12px; width: 100%; max-width: 1200px; }",
        "  th, td { border: 1px solid #CBD5E1; padding: 5px 8px; text-align: center; }",
        "  th { background: #1E293B; color: #F8FAFC; }",
        "  th.subhdr { background: #334155; }",
        "  td.lbl { text-align: left; font-weight: 600; background: #F1F5F9; white-space: nowrap; }",
        "  .legend span { padding: 2px 8px; border-radius: 3px; font-weight: 600; margin-right: 8px; }",
        "</style></head><body>",
        f"<h1>NWP Verification Scorecard: {exp_name} &minus; {base_name}</h1>",
        f"<p class='sub'>{ncycles} Cycles (2026-07-01 to 2026-07-16, 00z) vs. ERA5 | * p &lt; 0.05 (paired t-test)</p>",
        "<p class='legend'>",
        "  <span style='background:#1D4ED8;color:#fff;'>Royal Blue = Better</span>",
        "  <span style='background:#C8102E;color:#fff;'>Crisp Cherry Red = Worse</span>",
        "</p>",
        "<img src='scorecard_acc.png' style='max-width:1200px;width:100%;border:1px solid #CBD5E1;margin-bottom:20px;'/><br/>",
        "<img src='scorecard_rms.png' style='max-width:1200px;width:100%;border:1px solid #CBD5E1;margin-bottom:24px;'/>",
    ]

    for title, res_dict, is_acc in [("Anomaly Correlation Diff (Exp - Base)", acc_res, True),
                                    ("RMSE Diff (Exp - Base; Q in g/kg)", rms_res, False)]:
        lines.append(f"<h2>{title}</h2><table><tr><th rowspan='2'>Field</th>")
        for _, reg_title in SC_REGIONS:
            lines.append(f"<th colspan='{len(LEAD_HOURS)}'>{reg_title}</th>")
        lines.append("</tr><tr>")
        for _ in SC_REGIONS:
            for h in LEAD_HOURS:
                lines.append(f"<th class='subhdr'>{h}h</th>")
        lines.append("</tr>")

        for r_i, (label, vbase, _) in enumerate(SCORECARD_ROWS):
            lines.append(f"<tr><td class='lbl'>{label}</td>")
            for reg_key, _ in SC_REGIONS:
                _, norm_mat, diff_mat, pval_mat = res_dict[reg_key]
                for c_i in range(len(LEAD_HOURS)):
                    val = diff_mat[r_i, c_i]
                    nval = norm_mat[r_i, c_i]
                    sig = "*" if pval_mat[r_i, c_i] < 0.05 else ""
                    if is_acc:
                        txt = f"{val:+.4f}{sig}"
                    elif vbase == 'q':
                        txt = f"{val*1e3:+.3f}{sig}"
                    else:
                        txt = f"{val:+.2f}{sig}"
                    lines.append(f"<td style='{cell_style(nval)}'>{txt}</td>")
            lines.append("</tr>")
        lines.append("</table>")

    lines.append("</body></html>")
    with open(out_html, 'w') as f:
        f.write("\n".join(lines))

def main():
    parser = argparse.ArgumentParser(description="Generate NWP Scorecard")
    parser.add_argument("--base", required=True, help="Baseline forecast directory ($EXPDIR/forecasts/<label>)")
    parser.add_argument("--exp", required=True, help="Test forecast directory ($EXPDIR/forecasts/<label>)")
    parser.add_argument("--expdir", default=None,
                        help="Subdirectory under the publish root (default: <exp>_vs_<base>)")
    parser.add_argument("--month", default="*", help="YYYYMM of the stats directories to use (default: all)")
    parser.add_argument("--days", type=int, default=5, help="Forecast length in days of the stats directories")
    parser.add_argument("--pubroot",
                        default=os.environ.get("REMIP_PUBROOT", "/discover/nobackup/projects/gmao/g6dev/pub/REPLAYS/REMIP"),
                        help="Root directory for published scorecards (env REMIP_PUBROOT)")
    args = parser.parse_args()
    if args.expdir is None:
        args.expdir = f"{os.path.basename(os.path.normpath(args.exp))}_vs_{os.path.basename(os.path.normpath(args.base))}"

    out_dir = os.path.join(args.pubroot, args.expdir)
    os.makedirs(out_dir, exist_ok=True)

    base_stack, n_base = load_exp(args.base, args.month, args.days)
    exp_stack, n_exp = load_exp(args.exp, args.month, args.days)
    ncycles = min(n_base, n_exp)

    print_terminal_summary(base_stack, exp_stack, args.exp, args.base)

    acc_res = build_matrices(base_stack, exp_stack, metric='cor')
    rms_res = build_matrices(base_stack, exp_stack, metric='rms')

    acc_png = os.path.join(out_dir, "scorecard_acc.png")
    rms_png = os.path.join(out_dir, "scorecard_rms.png")
    out_html = os.path.join(out_dir, "index.html")

    render_png(acc_res, args.exp, args.base, ncycles, 'cor', acc_png)
    render_png(rms_res, args.exp, args.base, ncycles, 'rms', rms_png)
    render_html(acc_res, rms_res, args.exp, args.base, ncycles, out_html)

    print(f"\nScorecard written to: {out_dir}", flush=True)
    print(f"  - HTML: {out_html}", flush=True)
    print(f"  - PNGs: {acc_png}, {rms_png}", flush=True)

if __name__ == "__main__":
    main()
