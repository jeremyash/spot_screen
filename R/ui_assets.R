# ui_assets_formatted.R
# Purpose: Embedded JavaScript, CSS, map controls, and UI styling.
# Source: RxSmoke Spot Screen & Superfog Screener.

# 1. Superfog Overlay JavaScript ----

sfog_overlay_js <- function() {
  htmltools::tags$script(htmltools::HTML("
    Shiny.addCustomMessageHandler('sfog_set_overlay', function(data) {

      var widgets = HTMLWidgets.findAll('.leaflet');
      if (!widgets.length) return;

      var map = null;

      for (var i = 0; i < widgets.length; i++) {
        if (widgets[i].getMap) {

          var candidate = widgets[i].getMap();

          if (candidate._container.id === 'sfog_map') {
            map = candidate;
            break;
          }
        }
      }

      if (!map) return;

      if (window.sfogRiskOverlay && map.hasLayer(window.sfogRiskOverlay)) {
        map.removeLayer(window.sfogRiskOverlay);
      }

      var bounds = [
        [data.south, data.west],
        [data.north, data.east]
      ];

      window.sfogRiskOverlay = L.imageOverlay(data.url, bounds, {
        opacity: 0.7,
        className: 'sfog-png-overlay'
      }).addTo(map);
    });
  "))
}

# 2. Superfog Overlay CSS ----

sfog_overlay_css <- function() {
  htmltools::tags$style(htmltools::HTML("
    .sfog-png-overlay {
      image-rendering: pixelated;
      image-rendering: crisp-edges;
      -ms-interpolation-mode: nearest-neighbor;
    }
  "))
}


# 3. Spot Map Controls JavaScript ----

spot_map_controls_js <- function() {
  htmltools::tags$script(htmltools::HTML("
    // Reset the Spot Map.
    $(document).on('click', '#reset_map', function () {
      Shiny.setInputValue('reset_map_click', Math.random(), {priority: 'event'});
    });

    // Reset the Superfog Risk map.
    $(document).on('click', '#sfog_reset_map', function (e) {
      e.preventDefault();
      e.stopPropagation();

      Shiny.setInputValue(
        'sfog_reset_map_click',
        Math.random(),
        {priority: 'event'}
      );
    });

    // Update the selected Spot Map date layer.
    $(document).on('change', 'input[name=\"date_layer_choice\"]', function () {
      Shiny.setInputValue('map_layer_choice', $(this).val(), {priority: 'event'});
    });

    // Scroll to selected Spot Map forecast details on mobile.
    Shiny.addCustomMessageHandler('spot_map_scroll_to_details', function (data) {
      if (!window.matchMedia('(max-width: 767px)').matches) return;

      window.setTimeout(function () {
        var target = document.querySelector('.sa-spot-details-heading');

        if (target) {
          target.scrollIntoView({
            behavior: 'smooth',
            block: 'start'
          });
        }
      }, 250);
    });

    // Reveal the Superfog point-risk plot after selecting a location.
    // Scroll to it on mobile, but leave desktop scrolling unchanged.
    Shiny.addCustomMessageHandler('sfog_scroll_to_plot', function (data) {
      var target = document.querySelector('.sa-sfog-plot-wrap');
      if (!target) return;

      target.style.display = 'block';

      // Notify Shiny that the plot container is now visible.
      $(target).find('.shiny-plot-output').trigger('resize');

      if (!window.matchMedia('(max-width: 767px)').matches) return;

      window.setTimeout(function () {
        target.scrollIntoView({
          behavior: 'smooth',
          block: 'start'
        });
      }, 250);
    });

    // Hide the Superfog plot when Reset Map View is selected.
    Shiny.addCustomMessageHandler('sfog_hide_plot', function (data) {
      var target = document.querySelector('.sa-sfog-plot-wrap');

      if (target) {
        target.style.display = 'none';
      }
    });

    // Track selections made directly in the Spot Table.
    var pendingSpotTableScroll = false;

    $(document).on('click', '.sa-burn-select-row', function () {
      pendingSpotTableScroll =
        window.matchMedia('(max-width: 767px)').matches;
    });

    // Scroll to forecast details after the Spot Table output updates.
    $(document).on('shiny:value', function (event) {
      if (event.name !== 'selected_info_table' || !pendingSpotTableScroll) {
        return;
      }

      pendingSpotTableScroll = false;

      window.setTimeout(function () {
        var target = document.getElementById('spot-table-details');

        if (target && window.matchMedia('(max-width: 767px)').matches) {
          target.scrollIntoView({
            behavior: 'smooth',
            block: 'start'
          });
        }
      }, 100);
    });

    // When switching from Spot Map to Spot Table, scroll to an
    // already-selected forecast on mobile.
    $(document).on('shown.bs.tab', 'a[data-toggle=tab]', function () {
      if (!window.matchMedia('(max-width: 767px)').matches) return;
      if ($(this).attr('data-value') !== 'Spot Table') return;

      window.setTimeout(function () {
        var target = document.getElementById('spot-table-details');
        var selectedForecast =
          document.querySelector('#selected_info_table h3');

        if (
          target &&
          selectedForecast &&
          window.matchMedia('(max-width: 767px)').matches
        ) {
          target.scrollIntoView({
            behavior: 'smooth',
            block: 'start'
          });
        }
      }, 120);
    });
  "))
}


# 4. Spot Map Forecast Legend ----

spot_map_toggle_legend <- function(
    fire_icon_url_today,
    fire_icon_url_yesterday
) {

  paste0(

    "<div class='sa-map-control'>",

    "<div class='sa-map-control-title'>",
    "Spot Forecasts",
    "</div>",

    "<label style='display:grid;
      grid-template-columns:30px 1fr 18px;
      align-items:center;
      column-gap:8px;
      margin-bottom:6px;
      cursor:pointer;'>",

    "<span style='display:flex;
      align-items:center;
      justify-content:center;'>",

    "<img src='", fire_icon_url_today,
    "' style='width:24px;height:24px;'>",

    "</span>",

    "<span style='font-size:15px;'>Today</span>",

    "<input type='radio'
      name='date_layer_choice'
      value='Today'
      checked>",

    "</label>",


    "<label style='display:grid;
      grid-template-columns:30px 1fr 18px;
      align-items:center;
      column-gap:8px;
      cursor:pointer;'>",

    "<span style='display:flex;
      align-items:center;
      justify-content:center;'>",

    "<img src='", fire_icon_url_yesterday,
    "' style='width:24px;height:24px;'>",

    "</span>",

    "<span style='font-size:15px;'>Yesterday</span>",

    "<input type='radio'
      name='date_layer_choice'
      value='Yesterday'>",

    "</label>",

    "</div>"
  )
}

# 5. Spot Map Reset Button ----

spot_map_reset_button <- function() {

  "
  <button
    id='reset_map'
    class='sa-primary-btn'
    style='
      padding:6px 12px;
      cursor:pointer;
      box-shadow:0 1px 4px rgba(0,0,0,0.25);
    '>
    Reset Map View
  </button>
  "
}

# 6. Superfog Risk Legend ----

sfog_risk_legend <- htmltools::HTML("
  <div class='sa-map-legend'>
    <div class='sa-map-legend-title'>Superfog Risk</div>

    <div class='sa-map-legend-row'>
      <span class='sa-map-legend-swatch' style='background:#58AFDD;'></span>
      <span>Minimal</span>
    </div>

    <div class='sa-map-legend-row'>
      <span class='sa-map-legend-swatch' style='background:#FFB000;'></span>
      <span>Moderate</span>
    </div>

    <div class='sa-map-legend-row'>
      <span class='sa-map-legend-swatch' style='background:#CA0020;'></span>
      <span>High</span>
    </div>
  </div>
")

# 7. Superfog Map Reset Button ----

sfog_map_reset_button <- function() {

  "
  <button
    id='sfog_reset_map'
    class='sa-primary-btn'
    style='
      padding:6px 12px;
      cursor:pointer;
      box-shadow:0 1px 4px rgba(0,0,0,0.25);
    '>
    Reset Map View
  </button>
  "
}

# 8. Map Loading Overlay ----

map_loading_overlay <- function(message) {
  htmltools::div(
    class = "sa-fade-in",
    style = "
      position:absolute;
      top:50%;
      left:50%;
      transform:translate(-50%, -50%);
      z-index:2000;
      background:rgba(255,255,255,0.92);
      backdrop-filter:blur(4px);
      padding:18px 26px;
      border-radius:12px;
      box-shadow:0 4px 18px rgba(0,0,0,0.12);
      text-align:center;
      min-width:220px;
    ",
    htmltools::div(

      htmltools::span(
        class = "fa fa-spinner fa-spin",
        style = "
      font-size:24px;
      color:#2b2f36;
    "
      ),

      htmltools::div(
        style = "
      font-size:16px;
      font-weight:700;
      color:#243447;
      margin-top:10px;
      letter-spacing:0.01em;
    ",
        message
      )
    )
  )
}

# 9. Application Theme CSS ----

app_theme_css <- function() {
  htmltools::tags$style(htmltools::HTML("
    .sa-card {
      background: #ffffff;
      border: 1px solid #d9e2d9;
      border-radius: 10px;
      padding: 14px;
      margin-bottom: 14px;
      box-shadow: 0 1px 4px rgba(0,0,0,0.08);
      transition:
        box-shadow 0.18s ease,
        transform 0.18s ease;
    }

      .sa-card:hover {
        box-shadow: 0 4px 14px rgba(0,0,0,0.12);
        transform: translateY(-1px);
      }

    .sa-card-title {
      font-size: 18px;
      font-weight: 700;
      color: #243447;
      margin-bottom: 10px;
      letter-spacing: 0.01em;
    }

    .sa-muted {
      color: #5f6b7a;
      font-size: 14px;
      line-height: 1.5;
    }

    .sa-section-accent {
      border-left: 5px solid #228B22;
      background: #f7faf7;
    }

    .sa-time-card {
      background: linear-gradient(135deg, #f7faf7, #ffffff);
      border: 1px solid #cfe0cf;
      border-radius: 10px;
      padding: 12px;
      margin-bottom: 14px;
    }

    .sa-point-card {
      background: #f8fbff;
      border: 1px solid #cbdff2;
      border-radius: 10px;
      padding: 14px;
      margin-top: 14px;
    }

    .sa-small-label {
      font-size: 13px;
      font-weight: 700;
      color: #444444;
      text-transform: uppercase;
      letter-spacing: 0.04em;
      margin-bottom: 6px;
    }

    .btn-default, .btn {
      border-radius: 8px;
      font-weight: 600;
    }

    .sa-primary-btn {
      background: #2b2f36 !important;
      color: white !important;
      border: 1px solid #1f2328 !important;
      border-radius: 8px !important;
      font-weight: 700 !important;
    }

    .sa-primary-btn:hover {
      background: #1f2328 !important;
    }

    body {
      font-family: -apple-system, BlinkMacSystemFont,
        'Segoe UI', Roboto, Helvetica, Arial, sans-serif;
    }

    .form-control {
      border-radius: 8px !important;
      border: 1px solid #cfd8e3 !important;
      box-shadow: none !important;
    }

    .form-control:focus {
      border-color: #5b7ea6 !important;
      box-shadow: 0 0 0 2px rgba(91,126,166,0.15) !important;
    }

    .irs-bar,
    .irs-bar-edge,
    .irs-single {
      background: #2b2f36 !important;
      border-color: #2b2f36 !important;
    }

    .irs-slider {
      border: 2px solid #2b2f36 !important;
      background: white !important;
    }

    .radio label {
      font-weight: 600;
    }

    .sa-fade-in {
      animation: saFadeIn 0.22s ease-out;
    }

    @keyframes saFadeIn {
      from {
        opacity: 0;
        transform: translateY(4px);
      }

      to {
        opacity: 1;
        transform: translateY(0);
      }
    }

    .sa-header {
      background: linear-gradient(
        135deg,
        #243447 0%,
        #2b2f36 100%
      );

      padding: 16px 22px;

      margin-top: 8px;
      margin-bottom: 16px;

      border-radius: 12px;

      box-shadow:
        0 3px 14px rgba(0,0,0,0.12);
    }

    .sa-header-title {
      color: white;
      font-size: 30px;
      font-weight: 800;
      line-height: 1.1;
      letter-spacing: -0.01em;
    }

    .nav-tabs {
      border-bottom: 2px solid #d7dee7 !important;
      margin-bottom: 18px;
      padding-left: 4px;
    }

    .nav-tabs > li {
      margin-bottom: -2px;
    }

    .nav-tabs > li > a {
      border: 1px solid transparent !important;
      border-radius: 10px 10px 0 0 !important;

      background: #eef2f6 !important;
      color: #4c5a6a !important;

      font-weight: 700;
      font-size: 15px;

      padding: 11px 20px;
      margin-right: 6px;

      transition:
        background 0.18s ease,
        color 0.18s ease;
    }

    .nav-tabs > li > a:hover {
      background: #e3e9ef !important;
      color: #243447 !important;
    }

    .nav-tabs > li.active > a,
    .nav-tabs > li.active > a:hover,
    .nav-tabs > li.active > a:focus {

      background: white !important;
      color: #243447 !important;

      border: 2px solid #243447 !important;
      border-bottom: 2px solid white !important;

      box-shadow: none !important;
    }

    .leaflet-control-zoom a {
      background: white !important;
      color: #243447 !important;
      border: none !important;

      box-shadow:
        0 2px 8px rgba(0,0,0,0.12);

      font-weight: 700;
    }

    .leaflet-control-zoom a:hover {
      background: #f3f5f7 !important;
    }

    .leaflet-control-layers {
      border: none !important;

      border-radius: 10px !important;

      box-shadow:
        0 3px 12px rgba(0,0,0,0.14) !important;

      overflow: hidden;
    }

    .leaflet-control-layers-toggle {
      background-color: white !important;
    }

    .leaflet-control-layers-expanded {
      padding: 12px !important;
      background: white !important;
    }

    .leaflet-control-attribution {
      background: rgba(255,255,255,0.78) !important;
      backdrop-filter: blur(4px);
    }

    .sa-map-legend {
      background: rgba(255,255,255,0.94);
      backdrop-filter: blur(4px);

      border: 1px solid #d9e2d9;
      border-radius: 10px;

      padding: 14px 16px;

      box-shadow: 0 3px 12px rgba(0,0,0,0.14);

      font-family:
        -apple-system,
        BlinkMacSystemFont,
        'Segoe UI',
        Roboto,
        Helvetica,
        Arial,
        sans-serif;

      min-width: 165px;
    }

    .sa-map-legend-title {
      font-size: 16px;
      font-weight: 800;
      color: #243447;

      margin-bottom: 10px;
    }

    .sa-map-legend-row {
      display: flex;
      align-items: center;

      gap: 10px;

      font-size: 15px;
      font-weight: 700;
      color: #344054;

      margin-bottom: 7px;
    }

    .sa-map-legend-row:last-child {
      margin-bottom: 0;
    }

    .sa-map-legend-swatch {
      width: 22px;
      height: 15px;

      border-radius: 4px;
      border: 1px solid rgba(0,0,0,0.18);

      display: inline-block;

      flex-shrink: 0;
    }
    .sa-map-control {
      background: rgba(255,255,255,0.94);
      backdrop-filter: blur(4px);
      border: 1px solid #d9e2d9;
      border-radius: 10px;
      padding: 12px 14px;

      box-shadow:
        0 3px 12px rgba(0,0,0,0.14);

      min-width: 170px;
    }

    .sa-map-control-title {
      font-size: 16px;
      font-weight: 800;
      color: #243447;
      margin-bottom: 10px;
    }

    .sa-map-control label {
      font-weight: 600;
      color: #344054;
    }

    .sa-empty-state {
      display: flex;
      flex-direction: column;
      align-items: center;
      justify-content: center;

      text-align: center;

      padding: 34px 24px;

      background: #f8fafc;

      border: 1px dashed #cfd8e3;
      border-radius: 12px;

      color: #526071;
    }

   .sa-empty-state-text {
      font-size: 18px;
      font-weight: 700;
      line-height: 1.5;
      max-width: 340px;
   }

    .leaflet-popup-content-wrapper {
      border-radius: 12px !important;

      box-shadow:
        0 6px 18px rgba(0,0,0,0.18) !important;

      padding: 2px !important;
    }

  .leaflet-popup-content {
    margin: 12px 14px !important;

    font-family:
      -apple-system,
      BlinkMacSystemFont,
      'Segoe UI',
      Roboto,
      Helvetica,
      Arial,
      sans-serif;
  }

  .leaflet-popup-tip {
    box-shadow:
      0 3px 10px rgba(0,0,0,0.12) !important;
  }

  .sfog-slider-wrap .form-group {
    width: 100% !important;
    margin-bottom: 0 !important;
  }

  .sfog-slider-wrap .irs {
    width: 100% !important;
  }

  .sfog-time-card {
      background: #f7f9fb;
      border: 1px solid #d7dee7;
      border-radius: 10px;

      padding: 10px 12px;

      min-height: 58px;

      display: flex;
      align-items: center;
      justify-content: center;

      text-align: center;

      box-shadow:
        0 1px 4px rgba(0,0,0,0.05);
    }

    .sfog-time-card-value {
      font-size: 18px;
      font-weight: 700;
      color: #243447;
      line-height: 1.2;
    }

   .sa-sfog-sidebar-warning {
      margin-top: 14px;
      padding: 10px 12px;
      background: #fff8e1;
      border-left: 4px solid #d97706;
      border-radius: 8px;
      box-shadow: 0 1px 4px rgba(0,0,0,0.05);
    }

    .sa-sfog-sidebar-warning-label {
      font-weight: 800;
      text-transform: uppercase;
      letter-spacing: 0.05em;
      color: #92400e;
      margin-bottom: 4px;
      font-size: 11px;
    }

    .sa-sfog-sidebar-warning-text {
      font-size: 13px;
      line-height: 1.45;
      color: #5b4630;
      font-weight: 600;
    }

    .sa-spot-details-heading, .sa-map-swipe-hint { display: none; }
    .sa-sfog-swipe-hint { display: none; }


    /* Scroll to newly rendered Spot Table details after a mobile selection. */

    /* Mobile Spot Map layout; desktop layout is unchanged. */
    @media (max-width: 767px) {
      .container-fluid { padding-left: 10px; padding-right: 10px; }
      .sa-header { padding: 12px 14px; margin: 6px 0 12px; }
      .sa-header-title { font-size: 21px; line-height: 1.25; }
      /* Keep all four navigation tabs on one row on mobile. */
      .nav-tabs {
        display: flex;
        flex-wrap: nowrap;
        gap: 3px;
        padding-left: 0;
        width: 100%;
      }

      .nav-tabs > li {
        float: none;
        flex: 1 1 0;
        min-width: 0;
        margin-bottom: 0;
      }

      .nav-tabs > li > a {
        display: flex;
        align-items: center;
        justify-content: center;
        min-height: 44px;
        padding: 8px 3px;
        margin-right: 0;
        font-size: 12px;
        line-height: 1.15;
        text-align: center;
        white-space: normal;
      }
      .sa-spot-map .leaflet { height: min(58vh, 480px) !important; min-height: 310px; }
      .sa-map-swipe-hint { display: block; font-size: 12px; line-height: 1.4; color: #46566a; background: #edf3f7; padding: 9px 11px; border-radius: 0 0 8px 8px; }
      .sa-spot-details-heading { display: flex; flex-direction: column; gap: 4px; padding: 4px 2px 12px; color: #243447; }
      .sa-spot-details-heading strong { font-size: 18px; }
      .sa-spot-details-heading span { font-size: 13px; color: #526579; }

      .sa-spot-details { height: auto !important; max-height: none; overflow: visible !important; padding: 10px !important; margin-top: 4px; }
      /* Spot Table: remove nested scrolling and use full-width tap targets. */
      .sa-spot-table-list,
      .sa-spot-table-details {
        height: auto !important;
        max-height: none !important;
        overflow: visible !important;
        padding: 10px !important;
      }
      .sa-spot-table-details { margin-top: 10px; scroll-margin-top: 12px; }
      .sa-burn-list-table { table-layout: auto !important; font-size: 14px !important; }
      .sa-burn-list-table colgroup { display: none; }
      .sa-burn-list-table th:last-child,
      .sa-burn-list-table td:last-child {
        width: 120px !important;
        white-space: normal !important;
        overflow-wrap: anywhere;
      }
      .sa-burn-list-table td { padding: 12px 7px !important; }
      .sa-burn-select-row { touch-action: manipulation; }
      .sa-spot-details > .sa-card { margin-bottom: 0; }
      .sa-spot-map .leaflet-control-container .sa-map-control { min-width: 0; padding: 8px 10px; }
      .sa-spot-map .sa-map-control-title { font-size: 14px; margin-bottom: 5px; }
      .sa-spot-map .sa-map-control label { margin-bottom: 3px !important; }
      .sa-spot-map .leaflet-control .sa-primary-btn { padding: 8px 10px !important; font-size: 12px; }
      .sa-spot-map .leaflet-control-zoom a { width: 36px; height: 36px; line-height: 36px; }

      /* Superfog Risk: page scrolling, time controls, and point plot. */
      .sa-sfog-layout { display: flex; flex-direction: column; }
      .sa-sfog-map-column,
      .sa-sfog-sidebar-column { display: contents; }
      .sa-sfog-loading { order: 0; }
      .sa-sfog-map-wrap { order: 1; width: 100%; }
      .sa-sfog-map-wrap .leaflet { height: min(58vh, 480px) !important; min-height: 310px; }
      .sa-sfog-swipe-hint {
        display: block; order: 2; width: 100%;
        font-size: 12px; line-height: 1.4; color: #46566a;
        background: #edf3f7; padding: 9px 11px;
        border-radius: 0 0 8px 8px; margin-bottom: 10px;
      }
      .sa-sfog-sidebar {
        order: 3; width: 100%; height: auto !important;
        max-height: none !important; overflow: visible !important;
        padding: 10px !important;
      }
      .sa-sfog-plot-wrap { order: 4; width: 100%; min-width: 0; scroll-margin-top: 12px; }
      .sa-sfog-plot-wrap .sa-card { overflow-x: auto; }
      .sa-sfog-sidebar .sa-time-card .row { margin-left: -5px; margin-right: -5px; }
      .sa-sfog-sidebar .sa-time-card .row > div { padding-left: 7px; padding-right: 7px; }
      .sa-sfog-sidebar .sa-time-card .row > div:first-child,
      .sa-sfog-sidebar .sa-time-card .row > div:last-child { width: 25%; }
      .sa-sfog-sidebar .sa-time-card .row > div:nth-child(2) { width: 50%; }
      .sa-sfog-sidebar #sfog_prev_hour,
      .sa-sfog-sidebar #sfog_next_hour { min-height: 48px; min-width: 44px; }
      .sa-sfog-sidebar .sfog-time-card { padding: 8px 4px; }
      .sa-sfog-sidebar .sfog-time-card-value { font-size: 15px; overflow-wrap: anywhere; }
      .sa-sfog-map-wrap .leaflet-control .sa-primary-btn { padding: 8px 10px !important; font-size: 12px; }
      .sa-sfog-map-wrap .sa-map-legend { min-width: 0; padding: 9px 10px; }
      .sa-sfog-map-wrap .sa-map-legend-title { font-size: 14px; margin-bottom: 5px; }
      .sa-sfog-map-wrap .sa-map-legend-row { font-size: 12px; margin-bottom: 3px; }
      .sa-sfog-map-wrap .leaflet-control-zoom a { width: 36px; height: 36px; line-height: 36px; }
      /* Fit the five-column screening table within mobile forecast cards. */
      .sa-screening-table {
        width: 100%;
        min-width: 0;
      }

      .sa-screening-table table {
        width: 100% !important;
        max-width: 100%;
        table-layout: fixed;
        font-size: 11px !important;
      }

      .sa-screening-table th,
      .sa-screening-table td {
        padding: 7px 2px !important;
        text-align: center !important;
        overflow-wrap: anywhere;
        vertical-align: middle !important;
      }

      .sa-screening-table th {
        font-size: 10px !important;
        line-height: 1.25;
      }

      .sa-screening-table td {
        font-size: 11px !important;
        line-height: 1.4;
      }

      .sa-screening-table td span {
        max-width: 100%;
        box-sizing: border-box;
      }

    }

  "))
}
