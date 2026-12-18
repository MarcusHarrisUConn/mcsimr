# High-contrast Light & Dark theme styling and client interactions for mcsimr.

app_css <- "
:root {
  --mc-bg: #F5F6F9;
  --mc-panel: #FFFFFF;
  --mc-input: #FFFFFF;
  --mc-soft: #FBF3F4;
  --mc-text: #161922;
  --mc-muted: #4A5264;
  --mc-border: #D6DBE5;
  --mc-brand: #8A1120;
  --mc-brand-dark: #680B17;
  --mc-accent-text: #8A1120;
  --mc-focus: rgba(138, 17, 32, 0.24);
  --mc-ok-bg: #ECFDF5;
  --mc-ok-fg: #065F46;
  --mc-warn-bg: #FFFBEB;
  --mc-warn-fg: #92400E;
  --mc-err-bg: #FEF2F2;
  --mc-err-fg: #991B1B;
  --mc-code-bg: #F2F4F8;
  --mc-code-fg: #1F2430;
}

body.mc-dark {
  --mc-bg: #111318;
  --mc-panel: #1B1F27;
  --mc-input: #252A35;
  --mc-soft: #251F26;
  --mc-text: #F4F6FA;
  --mc-muted: #C2CAD8;
  --mc-border: #3A4150;
  --mc-brand: #C92438;
  --mc-brand-dark: #E03549;
  --mc-accent-text: #FF8E9B;
  --mc-focus: rgba(255, 142, 155, 0.35);
  --mc-ok-bg: #0E2F24;
  --mc-ok-fg: #6EE7B7;
  --mc-warn-bg: #3A270B;
  --mc-warn-fg: #FDE68A;
  --mc-err-bg: #3F151A;
  --mc-err-fg: #FCA5A5;
  --mc-code-bg: #232834;
  --mc-code-fg: #F4F6FA;

  /* Override Bootstrap 5 core color tokens so every native element stays crisp */
  --bs-body-color: #F4F6FA;
  --bs-body-bg: #111318;
  --bs-emphasis-color: #FFFFFF;
  --bs-secondary-color: #C2CAD8;
  --bs-tertiary-color: #A4AEBF;
  --bs-border-color: #3A4150;
  --bs-heading-color: #FFFFFF;
  --bs-card-bg: #1B1F27;
  --bs-card-color: #F4F6FA;
  --bs-card-cap-bg: transparent;
  --bs-card-cap-color: #FFFFFF;
  --bs-secondary-bg: #222731;
  --bs-tertiary-bg: #1B1F27;
  --bs-link-color: #FF8E9B;
  --bs-link-hover-color: #FFB3BC;
  --bs-table-color: #F4F6FA;
  --bs-table-bg: #1B1F27;
  --bs-table-striped-color: #F4F6FA;
  --bs-table-striped-bg: #222731;
  --bs-table-hover-color: #FFFFFF;
  --bs-table-hover-bg: #2A303D;
  --bs-table-border-color: #3A4150;
}

body {
  background: var(--mc-bg) !important;
  color: var(--mc-text) !important;
  font-size: 0.94rem;
}
h1, h2, h3, h4, h5, h6, strong, label, .form-label, .control-label, .form-check-label {
  color: var(--mc-text);
}
.text-muted, .help-block, .shiny-input-container .help-block {
  color: var(--mc-muted) !important;
}
code {
  background: var(--mc-code-bg);
  color: var(--mc-accent-text);
  padding: 0.1rem 0.35rem;
  border-radius: 5px;
  font-size: 0.86em;
}

/* Navbar & Layout */
.bslib-page-sidebar > .navbar {
  background: linear-gradient(90deg, #5F0A15, #8A1120) !important;
  color: #FFFFFF !important;
  border-bottom: 1px solid rgba(255, 255, 255, 0.14);
}
.bslib-page-sidebar > .navbar .navbar-brand {
  color: #FFFFFF !important;
  font-weight: 700;
  letter-spacing: -0.01em;
}
.bslib-sidebar-layout > .sidebar {
  background: var(--mc-panel) !important;
  color: var(--mc-text) !important;
  border-right: 1px solid var(--mc-border) !important;
}
.bslib-sidebar-layout > .main {
  background: var(--mc-bg) !important;
  color: var(--mc-text) !important;
  min-width: 0;
  overflow-x: hidden;
}
body.mc-dark .bslib-sidebar-layout > .collapse-toggle {
  color: var(--mc-text) !important;
}

/* Prominent easy-to-click Dark Mode toggle at top of sidebar */
.theme-toggle-bar {
  display: flex;
  align-items: center;
  justify-content: space-between;
  padding: 0.5rem 0.75rem;
  margin-bottom: 0.75rem;
  border-radius: 10px;
  background: var(--mc-bg);
  border: 1px solid var(--mc-border);
}
.theme-toggle-bar .shiny-input-container {
  margin-bottom: 0 !important;
  width: 100%;
}
.theme-toggle-bar .form-switch {
  display: flex;
  align-items: center;
  justify-content: space-between;
  padding-left: 0;
  margin: 0;
  width: 100%;
}
.theme-toggle-bar .form-switch .form-check-input {
  order: 2;
  margin-left: 0.5rem;
  width: 2.5rem;
  height: 1.3rem;
  cursor: pointer;
}
.theme-toggle-bar .form-check-label {
  order: 1;
  font-weight: 700;
  font-size: 0.86rem;
  color: var(--mc-text) !important;
  cursor: pointer;
}

/* Highlighted Parallel Workers card in sidebar (ON by default, 1-click toggle) */
.parallel-toggle-card {
  padding: 0.55rem 0.75rem;
  margin-bottom: 0.75rem;
  border-radius: 10px;
  background: var(--mc-ok-bg);
  border: 1px solid var(--mc-border);
  border-left: 4px solid #059669;
}
.parallel-toggle-card .shiny-input-container {
  margin-bottom: 0.15rem !important;
  width: 100%;
}
.parallel-toggle-card .form-switch {
  display: flex;
  align-items: center;
  justify-content: space-between;
  padding-left: 0;
  margin: 0;
  width: 100%;
}
.parallel-toggle-card .form-switch .form-check-input {
  order: 2;
  margin-left: 0.5rem;
  width: 2.4rem;
  height: 1.25rem;
  cursor: pointer;
}
.parallel-toggle-card .form-check-label {
  order: 1;
  font-weight: 700;
  font-size: 0.84rem;
  color: var(--mc-ok-fg) !important;
  cursor: pointer;
}
.parallel-card-note {
  font-size: 0.76rem;
  color: var(--mc-ok-fg) !important;
  opacity: 0.92;
  line-height: 1.3;
}
.parallel-toggle-card.is-off {
  background: var(--mc-bg);
  border-left-color: var(--mc-muted);
}
.parallel-toggle-card.is-off .form-check-label,
.parallel-toggle-card.is-off .parallel-card-note {
  color: var(--mc-muted) !important;
}

/* Top Stepper Navigation: single clean row */
#main_tabs {
  display: flex;
  flex-wrap: nowrap;
  overflow-x: auto;
  gap: 0.35rem;
  border-bottom: 2px solid var(--mc-border);
  padding-bottom: 0.5rem;
  margin-bottom: 1.1rem;
  scrollbar-width: thin;
}
#main_tabs > li {
  flex: 0 0 auto;
}
#main_tabs > li > a.nav-link {
  color: var(--mc-muted) !important;
  font-weight: 600;
  font-size: 0.89rem;
  padding: 0.48rem 0.9rem;
  border-radius: 999px;
  border: 1px solid transparent;
  white-space: nowrap;
  transition: background 0.15s ease, color 0.15s ease;
}
#main_tabs > li > a.nav-link:hover {
  color: var(--mc-accent-text) !important;
  background: var(--mc-soft);
}
#main_tabs > li > a.nav-link.active {
  background: var(--mc-brand) !important;
  color: #FFFFFF !important;
  border-color: var(--mc-brand) !important;
  box-shadow: 0 2px 8px rgba(138, 17, 32, 0.25);
}

/* Inner pill tabs */
.nav-pills .nav-link {
  color: var(--mc-text) !important;
  font-weight: 600;
  border-radius: 8px;
  padding: 0.42rem 0.85rem;
}
.nav-pills .nav-link:hover {
  background: var(--mc-soft);
  color: var(--mc-accent-text) !important;
}
.nav-pills .nav-link.active {
  background: var(--mc-brand) !important;
  color: #FFFFFF !important;
}

/* Cards */
.card {
  border: 1px solid var(--mc-border) !important;
  background: var(--mc-panel) !important;
  color: var(--mc-text) !important;
  border-radius: 12px;
  box-shadow: 0 2px 10px rgba(0, 0, 0, 0.05);
  margin-bottom: 1rem;
}
.card-header,
.card > .card-header,
.bslib-card > .card-header,
body.mc-dark .card-header,
body.mc-dark .bslib-card > .card-header {
  background: transparent !important;
  color: var(--mc-text) !important;
  border-bottom: 1px solid var(--mc-border) !important;
  font-weight: 700;
  font-size: 0.96rem;
  padding: 0.78rem 1.05rem;
}
body.mc-dark a, body.mc-dark .shiny-bound-input.action-button {
  color: var(--mc-accent-text);
}
.info-callout {
  background: var(--mc-soft);
  color: var(--mc-text) !important;
  border: 1px solid var(--mc-border);
  border-left: 4px solid var(--mc-brand);
  border-radius: 10px;
  padding: 0.72rem 0.92rem;
  font-size: 0.86rem;
  line-height: 1.48;
}
.card-body {
  padding: 1rem 1.05rem;
  color: var(--mc-text) !important;
}

/* Overview Hero & Educational Blocks */
.mc-hero {
  background: linear-gradient(135deg, #5F0A15 0%, #8A1120 65%, #A61C2E 100%);
  color: #FFFFFF !important;
  border-radius: 14px;
  padding: 1.35rem 1.5rem;
  margin-bottom: 1.05rem;
  box-shadow: 0 6px 20px rgba(95, 10, 21, 0.22);
}
.mc-hero h3 {
  color: #FFFFFF !important;
  font-weight: 800;
  margin: 0 0 0.4rem 0;
  font-size: 1.32rem;
}
.mc-hero p {
  color: rgba(255, 255, 255, 0.92) !important;
  margin: 0 0 0.95rem 0;
  font-size: 0.94rem;
  max-width: 72ch;
}
.btn-hero {
  background: #FFFFFF !important;
  color: #7A0610 !important;
  border: none !important;
  font-weight: 700 !important;
  border-radius: 8px;
  padding: 0.5rem 1.1rem;
}
.btn-hero:hover {
  background: #FCEEEF !important;
  color: #5F0A15 !important;
}
.mc-cycle-grid {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(Min(185px, 100%), 1fr));
  gap: 0.7rem;
  margin-top: 0.6rem;
}
.mc-cycle-tile {
  border: 1px solid var(--mc-border);
  border-radius: 10px;
  padding: 0.75rem 0.85rem;
  background: var(--mc-soft);
}
.mc-cycle-num {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  width: 1.55rem;
  height: 1.55rem;
  border-radius: 50%;
  background: var(--mc-brand);
  color: #FFFFFF !important;
  font-weight: 800;
  font-size: 0.82rem;
  margin-right: 0.4rem;
}
.mc-cycle-tile p {
  margin: 0.35rem 0 0 0;
  font-size: 0.84rem;
  color: var(--mc-muted);
  line-height: 1.4;
}

/* Live Condition Multiplier Formula Bar */
.cond-formula-bar {
  background: var(--mc-soft);
  border: 1px solid var(--mc-border);
  border-left: 4px solid var(--mc-brand);
  border-radius: 10px;
  padding: 0.75rem 0.9rem;
  margin-bottom: 0.85rem;
}
.cond-formula-row {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  gap: 0.4rem;
  margin-bottom: 0.35rem;
}
.cond-pill {
  display: inline-block;
  padding: 0.22rem 0.6rem;
  border-radius: 999px;
  background: var(--mc-panel);
  border: 1px solid var(--mc-border);
  color: var(--mc-text) !important;
  font-size: 0.82rem;
  font-weight: 700;
}
.cond-pill-total {
  background: var(--mc-brand);
  border-color: var(--mc-brand);
  color: #FFFFFF !important;
}
.cond-op {
  font-weight: 800;
  color: var(--mc-accent-text);
  font-size: 0.95rem;
}
.cond-formula-note {
  font-size: 0.81rem;
  color: var(--mc-muted);
  margin: 0;
}

/* Step Intro Header */
.step-intro {
  display: flex;
  align-items: center;
  gap: 0.85rem;
  margin-bottom: 1rem;
  padding: 0.8rem 1.05rem;
  background: var(--mc-panel);
  border: 1px solid var(--mc-border);
  border-left: 4px solid var(--mc-brand);
  border-radius: 10px;
}
.step-badge {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  flex: 0 0 auto;
  width: 2rem;
  height: 2rem;
  border-radius: 50%;
  background: var(--mc-brand);
  color: #FFFFFF !important;
  font-weight: 800;
  font-size: 0.95rem;
}
.step-intro h4 {
  margin: 0;
  font-size: 1.08rem;
  font-weight: 700;
  color: var(--mc-text) !important;
}
.step-intro p {
  margin: 0.15rem 0 0 0;
  font-size: 0.87rem;
  color: var(--mc-muted) !important;
}

/* Step Footer */
.step-footer {
  display: flex;
  flex-wrap: wrap;
  justify-content: space-between;
  align-items: center;
  gap: 0.75rem;
  margin-top: 1.15rem;
  padding-top: 0.9rem;
  border-top: 1px solid var(--mc-border);
}

/* 2-Level Model Picker: 4 Clean Domain Cards + Inline Sub-Model Pills */
.domain-grid {
  display: grid;
  grid-template-columns: repeat(4, minmax(0, 1fr));
  gap: 0.7rem;
  margin-bottom: 0.95rem;
}
@media (max-width: 1020px) {
  .domain-grid {
    grid-template-columns: repeat(2, minmax(0, 1fr));
  }
}
@media (max-width: 560px) {
  .domain-grid {
    grid-template-columns: 1fr;
  }
}
.domain-card, .domain-card:hover, .domain-card:focus {
  display: flex;
  flex-direction: column;
  justify-content: space-between;
  width: 100%;
  text-align: left;
  text-decoration: none !important;
  padding: 0.85rem 0.95rem;
  border-radius: 12px;
  border: 1.5px solid var(--mc-border);
  background: var(--mc-panel);
  color: var(--mc-text) !important;
  cursor: pointer;
  transition: border-color 0.15s ease, box-shadow 0.15s ease, transform 0.12s ease;
}
.domain-card * {
  text-decoration: none !important;
}
.domain-card:hover {
  border-color: var(--mc-accent-text);
  box-shadow: 0 4px 12px rgba(0, 0, 0, 0.10);
  transform: translateY(-1px);
}
.domain-card.active {
  border-color: var(--mc-brand);
  background: var(--mc-soft);
  box-shadow: 0 0 0 2px var(--mc-focus);
}
.domain-card-top {
  display: flex;
  justify-content: space-between;
  align-items: flex-start;
  gap: 0.4rem;
  margin-bottom: 0.35rem;
}
.domain-card-title {
  font-weight: 800;
  font-size: 0.95rem;
  line-height: 1.25;
  color: var(--mc-text) !important;
}
.domain-card-badge {
  font-size: 0.70rem;
  font-weight: 700;
  padding: 0.14rem 0.5rem;
  border-radius: 999px;
  background: var(--mc-bg);
  color: var(--mc-accent-text) !important;
  border: 1px solid var(--mc-border);
  white-space: nowrap;
  flex-shrink: 0;
}
.domain-card.active .domain-card-badge {
  background: var(--mc-brand);
  color: #FFFFFF !important;
  border-color: var(--mc-brand);
}
.domain-card-desc {
  font-size: 0.80rem;
  color: var(--mc-muted) !important;
  line-height: 1.38;
}
.submodel-strip {
  background: var(--mc-bg);
  border: 1px solid var(--mc-border);
  border-radius: 10px;
  padding: 0.65rem 0.8rem;
  margin-bottom: 0.9rem;
}
.submodel-label {
  font-size: 0.73rem;
  font-weight: 800;
  text-transform: uppercase;
  letter-spacing: 0.04em;
  color: var(--mc-muted) !important;
  margin-bottom: 0.45rem;
}
.submodel-pills {
  display: flex;
  flex-wrap: wrap;
  gap: 0.4rem;
}
.submodel-pill, .submodel-pill:hover, .submodel-pill:focus {
  display: inline-flex;
  align-items: center;
  text-decoration: none !important;
  padding: 0.36rem 0.75rem;
  border-radius: 999px;
  border: 1.5px solid var(--mc-border);
  background: var(--mc-panel);
  color: var(--mc-text) !important;
  font-size: 0.82rem;
  font-weight: 600;
  cursor: pointer;
  transition: all 0.14s ease;
}
.submodel-pill:hover {
  border-color: var(--mc-accent-text);
  color: var(--mc-accent-text) !important;
}
.submodel-pill.active {
  background: var(--mc-brand) !important;
  border-color: var(--mc-brand) !important;
  color: #FFFFFF !important;
  box-shadow: 0 2px 6px rgba(138, 17, 32, 0.22);
}
.submodel-hint {
  margin-top: 0.48rem;
  font-size: 0.80rem;
  color: var(--mc-muted) !important;
  line-height: 1.38;
}

/* Legacy family-grid alias kept clean */
.family-grid {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(Min(220px, 100%), 1fr));
  gap: 0.7rem;
  margin-bottom: 0.85rem;
}
.family-card, .family-card:hover, .family-card:focus {
  display: block;
  width: 100%;
  text-align: left;
  text-decoration: none !important;
  padding: 0.8rem 0.9rem;
  border-radius: 10px;
  border: 1.5px solid var(--mc-border);
  background: var(--mc-panel);
  color: var(--mc-text) !important;
  cursor: pointer;
  transition: border-color 0.15s ease, box-shadow 0.15s ease, transform 0.12s ease;
}
.family-card * {
  text-decoration: none !important;
}
.family-card:hover {
  border-color: var(--mc-accent-text);
  box-shadow: 0 4px 12px rgba(0, 0, 0, 0.12);
  transform: translateY(-1px);
}
.family-card.active {
  border-color: var(--mc-brand);
  background: var(--mc-soft);
  box-shadow: 0 0 0 2px var(--mc-focus);
}
.family-card-top {
  display: flex;
  justify-content: space-between;
  align-items: center;
  gap: 0.4rem;
  margin-bottom: 0.3rem;
}
.family-card-title {
  font-weight: 700;
  font-size: 0.95rem;
  color: var(--mc-text) !important;
}
.family-card-pill {
  font-size: 0.72rem;
  font-weight: 700;
  padding: 0.14rem 0.52rem;
  border-radius: 999px;
  background: var(--mc-soft);
  color: var(--mc-accent-text) !important;
  border: 1px solid var(--mc-border);
  white-space: nowrap;
}
.family-card.active .family-card-pill {
  background: var(--mc-brand);
  color: #FFFFFF !important;
  border-color: var(--mc-brand);
}
.family-card-desc {
  font-size: 0.82rem;
  color: var(--mc-muted) !important;
  line-height: 1.38;
}

/* Condition Toggle Blocks in Step 2 */
.cond-block {
  border: 1px solid var(--mc-border);
  border-radius: 10px;
  background: var(--mc-panel);
  padding: 0.7rem 0.9rem;
  margin-bottom: 0.65rem;
}
.cond-block .shiny-input-container {
  margin-bottom: 0.5rem;
}
.cond-block-body {
  padding-top: 0.55rem;
  margin-top: 0.4rem;
  border-top: 1px dashed var(--mc-border);
}

/* Sidebar Snapshot Card */
.sidebar-snapshot {
  border: 1px solid var(--mc-border);
  border-left: 4px solid var(--mc-brand);
  border-radius: 10px;
  background: var(--mc-soft);
  padding: 0.75rem 0.85rem;
  margin-bottom: 0.8rem;
}
.sidebar-snapshot.is-warn {
  border-left-color: #D97706;
  background: var(--mc-warn-bg);
}
.sidebar-snapshot.is-error {
  border-left-color: #DC2626;
  background: var(--mc-err-bg);
}
.snap-family {
  font-size: 0.74rem;
  font-weight: 800;
  text-transform: uppercase;
  letter-spacing: 0.05em;
  color: var(--mc-accent-text) !important;
}
.snap-counts {
  font-size: 0.94rem;
  font-weight: 700;
  color: var(--mc-text) !important;
  margin-top: 0.2rem;
}
.snap-note {
  font-size: 0.8rem;
  color: var(--mc-muted) !important;
  margin-top: 0.25rem;
}

/* Buttons */
.btn-primary, .btn-mc-primary {
  background: var(--mc-brand) !important;
  border-color: var(--mc-brand) !important;
  color: #FFFFFF !important;
  font-weight: 600;
  border-radius: 8px;
}
.btn-primary:hover, .btn-mc-primary:hover {
  background: var(--mc-brand-dark) !important;
  border-color: var(--mc-brand-dark) !important;
  color: #FFFFFF !important;
}
.btn-mc-secondary {
  background: var(--mc-panel) !important;
  border: 1.5px solid var(--mc-accent-text) !important;
  color: var(--mc-accent-text) !important;
  font-weight: 600;
  border-radius: 8px;
}
.btn-mc-secondary:hover {
  background: var(--mc-soft) !important;
}
.btn-mc-ghost {
  background: var(--mc-panel) !important;
  border: 1px solid var(--mc-border) !important;
  color: var(--mc-text) !important;
  font-weight: 600;
  border-radius: 8px;
}
.btn-mc-ghost:hover {
  background: var(--mc-soft) !important;
}

/* KPI Grid */
.kpi-grid {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(150px, 1fr));
  gap: 0.7rem;
  margin-bottom: 1rem;
}
.kpi-box {
  background: var(--mc-panel);
  border: 1px solid var(--mc-border);
  border-radius: 10px;
  padding: 0.75rem 0.9rem;
}
.kpi-label {
  font-size: 0.74rem;
  text-transform: uppercase;
  letter-spacing: 0.04em;
  color: var(--mc-muted) !important;
  font-weight: 700;
}
.kpi-value {
  font-size: 1.25rem;
  font-weight: 800;
  color: var(--mc-accent-text) !important;
  margin-top: 0.15rem;
}

/* Status Callouts */
.status-pill-ok {
  background: var(--mc-ok-bg); color: var(--mc-ok-fg) !important;
  padding: 0.55rem 0.85rem; border-radius: 8px; font-weight: 600; margin-bottom: 0.6rem;
}
.status-pill-warn {
  background: var(--mc-warn-bg); color: var(--mc-warn-fg) !important;
  padding: 0.55rem 0.85rem; border-radius: 8px; font-weight: 600; margin-bottom: 0.6rem;
}
.status-pill-err {
  background: var(--mc-err-bg); color: var(--mc-err-fg) !important;
  padding: 0.55rem 0.85rem; border-radius: 8px; font-weight: 600; margin-bottom: 0.6rem;
}

/* Empty states & bars */
.empty-state {
  border: 1.5px dashed var(--mc-border);
  border-radius: 12px;
  background: var(--mc-panel);
  padding: 2rem 1.5rem;
  text-align: center;
  margin-bottom: 1rem;
}
.download-bar {
  display: flex;
  flex-wrap: wrap;
  gap: 0.5rem;
  align-items: center;
}
.scroll-table {
  max-height: 360px;
  overflow: auto;
}
.scroll-table table {
  font-size: 0.84rem;
  margin-bottom: 0;
  width: 100%;
}
.scroll-table th {
  white-space: nowrap;
}
.scroll-table td {
  word-break: normal;
  overflow-wrap: normal;
}
.summary-list {
  padding-left: 1.15rem;
  margin-bottom: 0;
}
.summary-list li {
  margin-bottom: 0.35rem;
  font-size: 0.89rem;
  color: var(--mc-text);
}

/* Inputs, Selects, Selectize, Tables & Accordions (Full Dark Mode Support) */
.form-control, .form-select, .selectize-input, .selectize-input > input {
  background: var(--mc-input) !important;
  color: var(--mc-text) !important;
  border-color: var(--mc-border) !important;
  border-radius: 8px;
}
.form-select {
  padding-right: 2.1rem !important;
  text-overflow: ellipsis;
}
.selectize-control.single .selectize-input {
  padding-right: 2.1rem !important;
  overflow: hidden;
  display: flex;
  align-items: center;
}
.selectize-control.single .selectize-input > .item {
  display: inline-block;
  max-width: 100%;
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
}
.selectize-control.single .selectize-input > input {
  min-width: 4px !important;
  max-width: 100%;
}
.form-control::placeholder {
  color: var(--mc-muted) !important;
  opacity: 0.8;
}
.form-select option, .selectize-dropdown, .selectize-dropdown-content .option {
  background: var(--mc-panel) !important;
  color: var(--mc-text) !important;
}
.selectize-dropdown-content .option.active,
.selectize-dropdown-content .option:hover {
  background: var(--mc-soft) !important;
  color: var(--mc-accent-text) !important;
}
.selectize-control.multi .selectize-input > div {
  background: var(--mc-brand) !important;
  color: #FFFFFF !important;
  border-radius: 6px;
}
.form-control:focus, .form-select:focus, .selectize-input.focus {
  border-color: var(--mc-accent-text) !important;
  box-shadow: 0 0 0 0.2rem var(--mc-focus) !important;
}
body.mc-dark .form-check-input {
  background-color: var(--mc-input);
  border-color: var(--mc-muted);
}
body.mc-dark .form-check-input:checked {
  background-color: var(--mc-brand);
  border-color: var(--mc-brand);
}

table.table, .shiny-html-output table {
  color: var(--mc-text) !important;
  background-color: var(--mc-panel) !important;
  border-color: var(--mc-border) !important;
}
table.table th, table.table td, .shiny-html-output table th, .shiny-html-output table td {
  color: var(--mc-text) !important;
  border-color: var(--mc-border) !important;
}
body.mc-dark table.table-striped > tbody > tr:nth-of-type(odd) > * {
  background-color: #222731 !important;
  color: #F4F6FA !important;
}
body.mc-dark table.table-striped > tbody > tr:nth-of-type(even) > * {
  background-color: #1B1F27 !important;
  color: #F4F6FA !important;
}

.accordion-item {
  background: var(--mc-panel) !important;
  border-color: var(--mc-border) !important;
  color: var(--mc-text) !important;
}
.accordion-button {
  background: var(--mc-soft) !important;
  color: var(--mc-text) !important;
  font-weight: 600;
  font-size: 0.89rem;
  padding: 0.65rem 0.9rem;
}
.accordion-button:not(.collapsed) {
  background: var(--mc-soft) !important;
  color: var(--mc-accent-text) !important;
}
body.mc-dark .accordion-button::after {
  filter: invert(1) brightness(1.4);
}
.accordion-body {
  background: var(--mc-panel) !important;
  color: var(--mc-text) !important;
}

pre, pre.shiny-text-output {
  background: var(--mc-code-bg) !important;
  color: var(--mc-code-fg) !important;
  border: 1px solid var(--mc-border) !important;
  border-radius: 8px;
  padding: 0.85rem;
  font-size: 0.83rem;
}

/* Readable wrapped manuscript prose box for Step 5 Methods paragraph */
#methods_text_out {
  white-space: pre-wrap !important;
  word-wrap: break-word !important;
  overflow-wrap: break-word !important;
  font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif !important;
  font-size: 0.92rem !important;
  line-height: 1.62 !important;
  max-height: 290px;
  overflow-y: auto;
  overflow-x: hidden;
  padding: 1rem 1.1rem !important;
}

/* Sub-section headers & live parameter/model preview boxes */
.sub-section-head {
  display: flex;
  align-items: center;
  gap: 0.45rem;
  font-size: 0.86rem;
  font-weight: 800;
  text-transform: uppercase;
  letter-spacing: 0.04em;
  color: var(--mc-accent-text) !important;
  margin: 0.85rem 0 0.45rem 0;
  padding-bottom: 0.3rem;
  border-bottom: 1px solid var(--mc-border);
}
.param-preview-box {
  background: var(--mc-soft);
  border: 1px solid var(--mc-border);
  border-left: 3px solid var(--mc-brand);
  border-radius: 8px;
  padding: 0.55rem 0.75rem;
  margin: 0.45rem 0 0.65rem 0;
  font-size: 0.83rem;
  color: var(--mc-text) !important;
  line-height: 1.45;
}
.param-preview-box code {
  font-size: 0.82em;
}
.paired-info-bar {
  background: var(--mc-soft);
  border: 1px solid var(--mc-border);
  border-left: 4px solid var(--mc-brand);
  border-radius: 10px;
  padding: 0.7rem 0.9rem;
  margin-bottom: 0.75rem;
  font-size: 0.85rem;
  color: var(--mc-text) !important;
}

/* Per-factor visual SEM builder rows */
.factor-row-card {
  border: 1px solid var(--mc-border);
  border-radius: 8px;
  background: var(--mc-bg);
  padding: 0.45rem 0.65rem 0.2rem 0.65rem;
  margin-bottom: 0.45rem;
}
.factor-row-card .shiny-input-container {
  margin-bottom: 0.35rem !important;
}
.factor-row-badge {
  display: inline-block;
  font-weight: 800;
  font-size: 0.82rem;
  color: var(--mc-accent-text);
  margin-bottom: 0.2rem;
}
.cr-hint-banner {
  background: var(--mc-warn-bg);
  color: var(--mc-warn-fg) !important;
  border: 1px solid var(--mc-border);
  border-radius: 7px;
  padding: 0.35rem 0.6rem;
  font-size: 0.79rem;
  font-weight: 600;
  margin-bottom: 0.5rem;
}

/* APA table styling */
table.apa-table {
  width: 100%;
  border-collapse: collapse;
  color: var(--mc-text) !important;
  font-size: 0.88rem;
}
table.apa-table caption {
  caption-side: top;
  text-align: left;
  font-weight: 700;
  color: var(--mc-text) !important;
  padding-bottom: 0.45rem;
}
table.apa-table thead tr {
  border-top: 2px solid var(--mc-text);
  border-bottom: 1px solid var(--mc-text);
}
table.apa-table tbody {
  border-bottom: 2px solid var(--mc-text);
}
table.apa-table th, table.apa-table td {
  padding: 0.4rem 0.6rem;
  text-align: left;
  color: var(--mc-text) !important;
}
.apa-note {
  font-size: 0.82rem;
  color: var(--mc-muted) !important;
  margin-top: 0.45rem;
}
.advanced-link-bar {
  display: flex;
  flex-wrap: wrap;
  justify-content: space-between;
  align-items: center;
  gap: 0.5rem;
  padding: 0.55rem 0.85rem;
  border-radius: 8px;
  background: var(--mc-soft);
  border: 1px solid var(--mc-border);
  font-size: 0.85rem;
  color: var(--mc-text) !important;
}

/* High-contrast validation/error banners (never black-on-dark in Dark Mode) */
.shiny-output-error,
.shiny-output-error-validation {
  background: var(--mc-err-bg) !important;
  color: var(--mc-err-fg) !important;
  border: 1px solid #DC2626 !important;
  border-left: 4px solid #DC2626 !important;
  border-radius: 8px !important;
  padding: 0.65rem 0.85rem !important;
  font-weight: 600 !important;
  font-size: 0.88rem !important;
  line-height: 1.45 !important;
  margin-bottom: 0.6rem !important;
}
.shiny-output-error::before,
.shiny-output-error-validation::before {
  content: 'Action needed: ';
  font-weight: 800;
}

/* Prominent Top-Center Live Progress Bar & High-Contrast Notifications */
#shiny-notification-panel {
  position: fixed !important;
  top: 64px !important;
  left: 50% !important;
  right: auto !important;
  bottom: auto !important;
  transform: translateX(-50%);
  width: Min(520px, 92vw) !important;
  z-index: 99999 !important;
}
.shiny-notification {
  background: var(--mc-panel) !important;
  color: var(--mc-text) !important;
  border: 2px solid var(--mc-brand) !important;
  border-radius: 12px !important;
  box-shadow: 0 12px 32px rgba(0, 0, 0, 0.28) !important;
  padding: 0.9rem 1.1rem !important;
  opacity: 1 !important;
  font-size: 0.90rem !important;
}
.shiny-notification-close {
  color: var(--mc-muted) !important;
  opacity: 0.85 !important;
}
.shiny-notification-close:hover {
  color: var(--mc-text) !important;
  opacity: 1 !important;
}
.shiny-notification-error {
  background: var(--mc-err-bg) !important;
  color: var(--mc-err-fg) !important;
  border-color: #DC2626 !important;
}
.shiny-notification-warning {
  background: var(--mc-warn-bg) !important;
  color: var(--mc-warn-fg) !important;
  border-color: #D97706 !important;
}
.shiny-notification-message {
  background: var(--mc-ok-bg) !important;
  color: var(--mc-ok-fg) !important;
  border-color: #059669 !important;
}
.shiny-progress-notification .progress-text {
  display: flex;
  flex-direction: column;
  gap: 0.22rem;
  margin-bottom: 0.55rem;
}
.shiny-progress-notification .progress-message {
  color: var(--mc-text) !important;
  font-weight: 700 !important;
  font-size: 0.94rem !important;
}
.shiny-progress-notification .progress-detail {
  color: var(--mc-muted) !important;
  font-size: 0.83rem !important;
  font-weight: 500;
}
.shiny-progress-notification .progress {
  height: 12px !important;
  background: var(--mc-border) !important;
  border-radius: 999px !important;
  overflow: hidden !important;
  margin-bottom: 0.15rem !important;
}
.shiny-progress-notification .progress-bar {
  background-color: var(--mc-brand) !important;
  background-image: linear-gradient(45deg, rgba(255,255,255,0.22) 25%, transparent 25%, transparent 50%, rgba(255,255,255,0.22) 50%, rgba(255,255,255,0.22) 75%, transparent 75%, transparent) !important;
  background-size: 1.1rem 1.1rem !important;
  animation: mc-progress-stripes 0.8s linear infinite !important;
  transition: width 0.22s ease !important;
}
@keyframes mc-progress-stripes {
  0% { background-position: 1.1rem 0; }
  100% { background-position: 0 0; }
}
.btn-mc-running {
  opacity: 0.82 !important;
  cursor: wait !important;
}

/* Live Non-Blocking Simulation Progress Banner (Elapsed, ETA, Stop button) */
.live-run-banner {
  background: var(--mc-panel);
  border: 2px solid var(--mc-brand);
  border-radius: 12px;
  padding: 0.85rem 1.1rem;
  margin-bottom: 1rem;
  box-shadow: 0 8px 24px rgba(0, 0, 0, 0.14);
}
.live-run-top {
  display: flex;
  flex-wrap: wrap;
  justify-content: space-between;
  align-items: center;
  gap: 0.75rem;
  margin-bottom: 0.55rem;
}
.live-run-title {
  font-weight: 800;
  font-size: 0.96rem;
  color: var(--mc-text) !important;
  display: flex;
  align-items: center;
  gap: 0.5rem;
}
.live-run-meta {
  display: flex;
  flex-wrap: wrap;
  gap: 0.9rem;
  font-size: 0.83rem;
  color: var(--mc-muted) !important;
  margin-top: 0.45rem;
}
.live-run-meta strong {
  color: var(--mc-text) !important;
}
.live-run-track {
  height: 13px;
  background: var(--mc-border);
  border-radius: 999px;
  overflow: hidden;
  width: 100%;
}
.live-run-fill {
  height: 100%;
  background-color: var(--mc-brand);
  background-image: linear-gradient(45deg, rgba(255,255,255,0.24) 25%, transparent 25%, transparent 50%, rgba(255,255,255,0.24) 50%, rgba(255,255,255,0.24) 75%, transparent 75%, transparent);
  background-size: 1.1rem 1.1rem;
  animation: mc-progress-stripes 0.8s linear infinite;
  transition: width 0.25s ease;
}
.btn-mc-stop {
  background: #DC2626 !important;
  border-color: #B91C1C !important;
  color: #FFFFFF !important;
  font-weight: 700 !important;
  border-radius: 8px;
}
.btn-mc-stop:hover {
  background: #B91C1C !important;
  border-color: #991B1B !important;
  color: #FFFFFF !important;
}
"

app_script <- "
function syncMcDark() {
  var dark = $('#theme_dark').is(':checked');
  $('body').toggleClass('mc-dark', dark);
  var parOn = $('#use_parallel').is(':checked');
  $('.parallel-toggle-card').toggleClass('is-off', !parOn);
}
$(document).on('shiny:connected shiny:inputchanged', syncMcDark);
$(document).on('change', '#theme_dark, #use_parallel', syncMcDark);
/* Prevent accidental mouse-wheel/trackpad scrolling from changing focused number inputs */
$(document).on('wheel', 'input[type=number]', function() {
  if (document.activeElement === this) {
    this.blur();
  }
});
function bindMcRunningHandler() {
  if (window._mcRunningHandlerBound) return;
  if (window.Shiny && Shiny.addCustomMessageHandler) {
    window._mcRunningHandlerBound = true;
    Shiny.addCustomMessageHandler('mc_running', function(msg) {
      var btns = ['#run', '#run_pilot', '#step3_run', '#step3_pilot'];
      btns.forEach(function(sel) {
        var el = $(sel);
        if (!el.length) return;
        if (msg && msg.active) {
          if (!el.data('mc-orig-html')) el.data('mc-orig-html', el.html());
          el.prop('disabled', true).addClass('btn-mc-running');
          if (sel === '#run' || sel === '#step3_run') {
            el.html('<span class=\"spinner-border spinner-border-sm me-2\" role=\"status\" aria-hidden=\"true\"></span>Running simulation...');
          }
        } else {
          el.prop('disabled', false).removeClass('btn-mc-running');
          if (el.data('mc-orig-html')) {
            el.html(el.data('mc-orig-html'));
            el.removeData('mc-orig-html');
          }
        }
      });
    });
  }
}
$(bindMcRunningHandler);
$(document).on('shiny:connected', bindMcRunningHandler);
$(document).on('click', '#copy_methods_btn', function() {
  var txt = $('#methods_text_out').text();
  if (navigator.clipboard && txt) {
    navigator.clipboard.writeText(txt);
    var btn = $(this);
    var orig = btn.text();
    btn.text('Copied!');
    setTimeout(function() { btn.text(orig); }, 1600);
  }
});
"
