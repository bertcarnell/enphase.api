# enphase.api 0.1.0

## New endpoints

* `search_systems()` — `POST /api/v4/systems/search`: search and filter systems by IDs, name, reference, or status (up to 1000 results per page)
* `get_production_meter_telemetry()` — `GET /api/v4/systems/{id}/telemetry/production_meter`: 15-minute production intervals (max 7-day range)
* `get_consumption_meter_telemetry()` — `GET /api/v4/systems/{id}/telemetry/consumption_meter`: 15-minute consumption intervals (max 7-day range)
* `get_battery_telemetry()` — `GET /api/v4/systems/{id}/telemetry/battery`: 15-minute battery charge/discharge intervals including aggregate SOC
* `get_battery_lifetime()` — `GET /api/v4/systems/{id}/battery_lifetime`: daily battery energy data with no date range restriction
* `get_consumption_lifetime()` — `GET /api/v4/systems/{id}/consumption_lifetime`: daily consumption data with no date range restriction
* `get_production_micro()` — `GET /api/v4/systems/{id}/production_micro`: 5-minute production intervals from microinverters (max 7-day range)
* `get_latest_telemetry()` — `GET /api/v4/systems/{id}/latest_telemetry`: most recently reported PV, consumption, and battery power in Watts
* `get_events()` — `GET /api/v4/systems/{id}/events`: system events within a time window (max 1-week range, 9-month history)
* `get_alarms()` — `GET /api/v4/systems/{id}/alarms`: system alarms with severity levels and optional cleared/active filter
* `get_event_types()` — `GET /api/v4/systems/event_types`: event type definitions with descriptions and recommended actions

## Bug fixes

* Fixed missing exports in `NAMESPACE` for `get_system_id()`, `get_inverters_summary()`, `get_production_meter_readings()`, and `get_rgm_stats()`
* Added missing `importFrom(RCurl, httpGET)` to `NAMESPACE`
* Fixed `get_devices()` to null-check device type sub-lists before converting timestamps (prevents errors when device types like encharges are absent)
* Removed hardcoded name redaction from `get_systems()` — callers can apply their own redaction if needed

## Other changes

* Moved `RCurl`, `httr`, and `jsonlite` from `Suggests` to `Imports` since they are required at runtime
* Extracted shared time-range validation into internal helper `.validate_time_range()`
* Added `.post_generic_api_call()` internal helper for JSON POST requests

# enphase.api 0.0.0.9000

* Added a `NEWS.md` file to track changes to the package.
