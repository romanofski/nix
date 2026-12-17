{ pkgs,config,secrets, ... }:

let
  pythonEnv = pkgs.python3.withPackages (ps: [ ps.paho-mqtt ]);
  batteryPublisher = pkgs.writeScript "publish-bat0-mqtt" ''
    #!${pythonEnv}/bin/python3
    ${builtins.readFile ../scripts/battery_mqtt.py}
  '';
  batterySensors = [
    {
      name = "BAT0 Capacity";
      state_topic = "home/battery/bat0/capacity";
      unit_of_measurement = "%";
      device_class = "battery";
    }
    {
      name = "BAT0 Status";
      state_topic = "home/battery/bat0/status";
    }
    {
      name = "BAT0 Charge Type";
      state_topic = "home/battery/bat0/charge_type";
    }
    {
      name = "BAT0 Cycle Count";
      state_topic = "home/battery/bat0/cycle_count";
    }
  ];
  soilSensors = [
    { name = "Garden Bed"; id = "0fe2fa"; }
  ];

  mkSoilSensors = { name, id }: [
    {
      name = "${name} Moisture";
      state_topic = "rtl_433/Fineoffset-WH51/${id}";
      value_template = "{{ value_json.moisture }}";
      unit_of_measurement = "%";
      device_class = "moisture";
      unique_id = "soil_${id}_moisture";
      force_update = true;
    }
    {
      name = "${name} Battery";
      state_topic = "rtl_433/Fineoffset-WH51/${id}";
      value_template = "{{ value_json.battery_mV }}";
      unit_of_measurement = "mV";
      unique_id = "soil_${id}_battery_mv";
      entity_category = "diagnostic";
      force_update = true;
    }
    {
      name = "${name} SNR";
      state_topic = "rtl_433/Fineoffset-WH51/${id}";
      value_template = "{{ value_json.snr | round(1) }}";
      unit_of_measurement = "dB";
      unique_id = "soil_${id}_snr";
      entity_category = "diagnostic";
      force_update = true;
    }
    {
      name = "${name} RSSI";
      state_topic = "rtl_433/Fineoffset-WH51/${id}";
      value_template = "{{ value_json.rssi | round(1) }}";
      unit_of_measurement = "dBm";
      device_class = "signal_strength";
      unique_id = "soil_${id}_rssi";
      entity_category = "diagnostic";
      force_update = true;
    }
    {
      name = "${name} Battery";
      state_topic = "rtl_433/Fineoffset-WH51/${id}";
      value_template = ''
        {{ [[((value_json.battery_mV - 1200) / (1800 - 1200) * 100) | round, 0] | max, 100] | min }}
      '';
      unit_of_measurement = "%";
      device_class = "battery";
      unique_id = "soil_${id}_battery_pct";
      entity_category = "diagnostic";
      force_update = true;
    }
  ];

  networkInterface = "enp0s20f0u3u3";
  vendorID = "4939";
  makeMotionSensors = { name, code }: [
    {
      name = "${name} Motion";
      state_topic = "rtl_433/PIR";
      value_template = ''
        {{ "ON" if "{25}${code}" in value_json.codes else "OFF" }}
      '';
      payload_on = "ON";
      payload_off = "OFF";
      device_class = "motion";
      unique_id = "pir_${code}_motion";
      off_delay = 300;
    }
  ];
  motionSensors = [
    { name = "Computer Room"; code = "17ffa88"; }
  ];
  sensorsDefinitions = [
    {
      name = "Roof Cavity";
      id = "213";
    }
    {
      name = "Living Room";
      id = "228";
    }
    {
      name = "Main Toilet";
      id = "252";
    }
    {
      name = "Outdoor";
      id = "197";
    }
    {
      name = "Garage";
      id = "179";
    }
    {
      name = "Fionns Bedroom";
      id = "35";
    }
    {
      name = "Felicias Bedroom";
      id = "172";
    }
  ];
  mkBatterySensors = { name, id, ... }: [
    {
      name = "${name} Battery";
      state_topic = "rtl_433/Bresser-3CH/${id}";
      value_template = "{{ value_json.battery_ok }}";
      payload_on = "0"; # battery_ok=0 means LOW
      payload_off = "1"; # battery_ok=1 means OK
      device_class = "battery";
      unique_id = "bresser_${id}_battery";
      entity_category = "diagnostic";
    }
  ];
  mkMQTTSensors = { name, id }: let
    topic = "rtl_433/Bresser-3CH/${id}";
  in
  [
    {
      name = "${name} Temperature";
      state_topic = topic;
      value_template = "{{ value_json.temperature_C }}";
      unit_of_measurement = "°C";
      device_class = "temperature";
      state_class = "measurement";
      unique_id = "bresser_${id}_temp";
      force_update = true;
    }
    {
      name = "${name} Humidity";
      state_topic = topic;
      value_template = "{{ value_json.humidity }}";
      unit_of_measurement = "%";
      device_class = "humidity";
      state_class = "measurement";
      unique_id = "bresser_${id}_humidity";
      force_update = true;
    }
    {
      name = "${name} RSSI";
      state_topic = topic;
      value_template = "{{ value_json.rssi | round(1) }}";
      unit_of_measurement = "dBm";
      device_class = "signal_strength";
      unique_id = "bresser_${id}_rssi";
      entity_category = "diagnostic";
    }
    {
      name = "${name} SNR";
      state_topic = topic;
      value_template = "{{ value_json.snr | round(1) }}";
      unit_of_measurement = "dB";
      device_class = "signal_strength";
      unique_id = "bresser_${id}_snr";
      entity_category = "diagnostic";
    }
    {
      name = "${name} Noise";
      state_topic = topic;
      value_template = "{{ value_json.noise | round(1) }}";
      unit_of_measurement = "dBm";
      device_class = "signal_strength";
      unique_id = "bresser_${id}_noise";
      entity_category = "diagnostic";
    }
  ];
  mkHumidityComfortSensors = { name, id, temperature, humidity }: [
    {
      name = "${name} Dew Point";
      unique_id = "${id}_dew_point";
      device_class = "temperature";
      unit_of_measurement = "°C";
      state_class = "measurement";
      availability = ''
        {% set temperature = states('${temperature}') | float(none) %}
        {% set humidity = states('${humidity}') | float(0) %}
        {{ temperature is not none and temperature > -243.12
        and 0 < humidity <= 100 }}
      '';
      state = ''
        {% set temperature = states('${temperature}') | float(none) %}
        {% set humidity = states('${humidity}') | float(0) %}
        {% if temperature is not none and temperature > -243.12 and 0 < humidity <= 100 %}
        {# Magnus approximation over liquid water, with temperature in Celsius. #}
        {% set gamma = log(humidity / 100) + 17.62 * temperature / (243.12 + temperature) %}
        {{ (243.12 * gamma / (17.62 - gamma)) | round(1) }}
        {% else %}
        {{ none }}
        {% endif %}
      '';
    }
    {
      name = "${name} Mugginess";
      unique_id = "${id}_mugginess";
      icon = "mdi:water-percent";
      availability = "{{ is_number(states('sensor.${id}_dew_point')) }}";
      # Subjective comfort bands, not heat-safety thresholds.
      state = ''
        {% set dew_point = states('sensor.${id}_dew_point') | float(none) %}
        {% if dew_point is none %}
        {{ none }}
        {% elif dew_point < 16 %}
        Comfortable
        {% elif dew_point < 18 %}
        Humid
        {% elif dew_point < 21 %}
        Muggy
        {% else %}
        Oppressive
        {% endif %}
      '';
    }
  ];
  humidityComfortLocations = [
    {
      name = "WS90";
      id = "ws90";
      temperature = "sensor.ws90_temperature";
      humidity = "sensor.ws90_humidity";
    }
    {
      name = "Alpstuga";
      id = "alpstuga";
      temperature = "sensor.alpstuga_air_quality_monitor_temperature";
      humidity = "sensor.alpstuga_air_quality_monitor_humidity";
    }
  ];

  mkTemperatureRecords = { period, format }: {
    trigger = [
      {
        trigger = "state";
        entity_id = "sensor.ws90_temperature";
        to = null;
      }
      { trigger = "time"; at = "00:00:00"; }
      { trigger = "homeassistant"; event = "start"; }
    ];

    sensor = builtins.map ({ name, operation }: {
      name = "WS90 ${name} Temperature This ${period}";
      unique_id = "ws90_${pkgs.lib.toLower name}_temperature_this_${pkgs.lib.toLower period}";
      device_class = "temperature";
      unit_of_measurement = "°C";

      state = ''
        {% set period = now().strftime('${format}') %}
        {# Home Assistant parses a year-only attribute as a number. #}
        {% set same_period = (this.attributes.get('record_period', period) | string) == period %}
        {% set old = this.state | float(none) if same_period else none %}
        {% set current = states('sensor.ws90_temperature') | float(none) %}
        {% if current is not none %}
        {{ current if old is none else [old, current] | ${operation} }}
        {% else %}
        {{ old }}
        {% endif %}
      '';

      attributes.record_period = "{{ now().strftime('${format}') }}";
    }) [
      { name = "Highest"; operation = "max"; }
      { name = "Lowest"; operation = "min"; }
    ];
  };

  # Temperature records use calendar periods starting at local midnight.
  temperatureRecordPeriods = [
    { period = "Week"; format = "%G-W%V"; }
    { period = "Month"; format = "%Y-%m"; }
    { period = "Year"; format = "%Y"; }
  ];

  mkYearlyMax = {
    name,
    uniqueId,
    source,
    unit,
    deviceClass,
    weather ? false,
  }: let
    resetTime = if weather then "09:00:00" else "00:00:00";
    recordYear =
      if weather
      then "(now() - timedelta(hours=9)).year"
      else "now().year";
  in {
    trigger = [
      {
        trigger = "state";
        entity_id = source;
        to = null; # State changes only; ignore attribute-only updates.
        id = "sample";
      }
      {
        trigger = "time";
        at = resetTime;
        id = "boundary";
      }
    ];

    condition = [{
      condition = "template";
      value_template = ''
        {{ (trigger.id == 'sample'
        and trigger.to_state is not none
        and is_number(trigger.to_state.state))
        or (trigger.id == 'boundary'
        and now().month == 1 and now().day == 1) }}
      '';
    }];

    sensor = [{
      inherit name;
      unique_id = uniqueId;
      unit_of_measurement = unit;
      device_class = deviceClass;

      state = ''
        {% set year = ${recordYear} %}
        {% set same_year = this.attributes.get('record_year') | int(0) == year %}
        {% set old = this.state | float(none) if same_year else none %}
        {% if trigger.id == 'sample' %}
        {% set sample = trigger.to_state.state | float %}
        {{ sample if old is none else [old, sample] | max }}
        {% else %}
        {# Keep a new-year sample if it arrived just before this trigger.
        Otherwise wait for the first valid reading of the new year. #}
        {{ old }}
        {% endif %}
      '';

      attributes.record_year = "{{ ${recordYear} }}";
    }];
  };

  yearlyMaxRecords = [
    {
      name = "WS90 Highest Wind Gust This Year";
      uniqueId = "ws90_highest_wind_gust_this_year";
      source = "sensor.ws90_wind_gust";
      unit = "km/h";
      deviceClass = "wind_speed";
      weather = true;
    }
    {
      name = "WS90 Highest Wind Speed This Year";
      uniqueId = "ws90_highest_wind_speed_this_year";
      source = "sensor.ws90_wind_speed";
      unit = "km/h";
      deviceClass = "wind_speed";
      weather = true;
    }
    {
      name = "Highest Daily PV Production This Year";
      uniqueId = "highest_daily_pv_production_this_year";
      source = "sensor.sigen_plant_daily_pv_energy";
      unit = "kWh";
      deviceClass = "energy";
    }
    {
      name = "Highest Daily Battery Discharge This Year";
      uniqueId = "highest_daily_battery_discharge_this_year";
      source = "sensor.sigen_plant_daily_battery_discharge_energy";
      unit = "kWh";
      deviceClass = "energy";
    }
    {
      name = "Highest Daily Consumption This Year";
      uniqueId = "highest_daily_consumption_this_year";
      source = "sensor.sigen_plant_daily_load_consumption";
      unit = "kWh";
      deviceClass = "energy";
    }
  ];
in
{
  sops.secrets.username = {
    restartUnits = [ "eufy-sdk-bridge.service" ];
  };
  sops.secrets.password = {
    restartUnits = [ "eufy-sdk-bridge.service" ];
  };

  networking.firewall.allowedUDPPorts = [
    5353  # mDNS/ how phone finds thread border router
    5540  # matter protocol
    49154  # MeshCoP / Thread commissioning service port
    8555 # Preserve go2rtc WebRTC media access
  ];
  networking.firewall.trustedInterfaces = [ "wpan0" ];

  users.users.hass.extraGroups = [ "dialout" ]; # ZBT-2

  services.mosquitto = {
    enable = true;
    listeners = [
      {
        address = "127.0.0.1";
        acl = [
          "topic readwrite #"
        ];
        omitPasswordAuth = true;
        settings.allow_anonymous = true;
      }
    ];
  };

  services.avahi = {
    enable = true;
    nssmdns4 = true;
  };

  services.matter-server.enable = false;
  services.matterjs-server = {
    enable = true;
    openFirewall = false;
    bluetoothSupport = true;
    extraArgs = [
      "--bluetooth-adapter=0"
      "--vendorid=${vendorID}"
    ];
  };

  services.eufy-sdk-bridge = {
    enable = true;
    package = pkgs.eufy-sdk-bridge;

    host = "127.0.0.1";
    port = 4000;
    openFirewall = false;

    credentials = {
      emailFile = config.sops.secrets.username.path;
      passwordFile = config.sops.secrets.password.path;
      country = "AU";
    };

    go2rtc = {
      apiPort = 1984;
      rtspPort = 8554;
      webrtcPort = 8555;
      openFirewall = false;
    };
  };

  services.openthread-border-router = {
    enable = true;
    backboneInterfaces = [ networkInterface ];
    radio = {
      device = "/dev/ttyACM0";
      baudRate = 460800;
      flowControl = true;
    };
  };

  systemd.services.publish-bat0-mqtt = {
    description = "Publish BAT0 battery stats to MQTT";
    serviceConfig = {
      Type = "oneshot";
      ExecStart = "${batteryPublisher}";
    };
  };
  systemd.timers.publish-bat0-mqtt = {
    description = "Timer for BAT0 MQTT publisher";
    wantedBy = ["timers.target"];
    timerConfig = {
      OnBootSec = "30s";
      OnUnitActiveSec = "30s";
      Unit = "publish-bat0-mqtt.service";
    };
  };

  # Ensure the directory exists with correct ownership
  systemd.tmpfiles.rules = [
    "d ${config.services.home-assistant.configDir}/www              0755 hass hass - -"
    "d ${config.services.home-assistant.configDir}/www/snapshots    0755 hass hass - -"
  ];

  services.home-assistant = {
    enable = true;
    extraPackages = python3Packages: with python3Packages; [
      gtts
      pymiele
      aiohue
      ical
      gcal-sync
      aioelectricitymaps
    ];
    customLovelaceModules = with pkgs.home-assistant-custom-lovelace-modules; [
      apexcharts-card
    ] ++ [
      (pkgs.callPackage ../pkgs/home-assistant-custom-lovelace-modules/power-flow-card-plus.nix {})
      (pkgs.callPackage ../pkgs/home-assistant-custom-lovelace-modules/bom-radar-card.nix {})
      (pkgs.callPackage ../pkgs/home-assistant-custom-lovelace-modules/lovelace-windrose-card.nix {})
    ];
    customComponents = [
      (pkgs.callPackage ../pkgs/home-assistant-custom-components/ha_eufy_sdk.nix {})
      (pkgs.callPackage ../pkgs/home-assistant-custom-components/ha_bom_australia.nix {})
      (pkgs.callPackage ../pkgs/home-assistant-custom-components/sigenergy_local_modbus.nix {})
    ];
    extraComponents = [
      "apple_tv"
      "default_config"
      "energy"
      "esphome"
      "forecast_solar"
      "frontend"
      "glances"
      "google_translate"
      "history"
      "history_stats"
      "homeassistant_hardware"
      "homeassistant_sky_connect"
      "hue"
      "logbook"
      "lovelace"
      "manual_mqtt"
      "matter"
      "met"
      "miele"
      "mobile_app"
      "modbus"
      "moon"
      "mqtt"
      "mqtt_eventstream"
      "mqtt_json"
      "mqtt_room"
      "mqtt_statestream"
      "openweathermap"
      "otbr"
      "persistent_notification"
      "radio_browser"
      "recorder"
      "statistics"
      "sun"
      "system_health"
      "systemmonitor"
      "thread"
      "utility_meter"
      "zeroconf"
      "zha"
    ];

    config = {
      history = {};
      mobile_app = {};
      logbook = {};
      energy = {};
      allowlist_external_dirs = [
        "/var/lib/hass/www/snapshots"
      ];
      mqtt = {
        sensor = builtins.concatMap mkMQTTSensors sensorsDefinitions
        ++ (builtins.concatMap mkSoilSensors soilSensors)
        ++ batterySensors
        ++ (pkgs.callPackage ./home-automation/ws90-sensors.nix {});
        binary_sensor = (builtins.concatMap mkBatterySensors sensorsDefinitions)
        ++ (builtins.concatMap makeMotionSensors motionSensors);
      };
      utility_meter = {
        ws90_rain_week = {
          name = "WS90 Rain This Week";
          unique_id = "ws90_rain_week";
          source = "sensor.ws90_rain_total";
          cycle = "weekly";
          offset = {
            hours = 9;
          };
        };

        ws90_rain_month = {
          name = "WS90 Rain This Month";
          unique_id = "ws90_rain_month";
          source = "sensor.ws90_rain_total";
          cycle = "monthly";
          offset = {
            hours = 9;
          };
        };

        ws90_rain_year = {
          name = "WS90 Rain This Year";
          unique_id = "ws90_rain_year";
          source = "sensor.ws90_rain_total";
          cycle = "yearly";
          offset = {
            hours = 9;
          };
        };
      };
      template = [
        {
          sensor = builtins.concatMap mkHumidityComfortSensors humidityComfortLocations;
        }
        {
          sensor = [{
            name = "WS90 Apparent Temperature";
            unique_id = "ws90_apparent_temperature";
            device_class = "temperature";
            unit_of_measurement = "°C";
            state_class = "measurement";
            availability = ''
              {% set temperature = states('sensor.ws90_temperature') | float(none) %}
              {% set humidity = states('sensor.ws90_humidity') | float(none) %}
              {% set wind = states('sensor.ws90_wind_speed') | float(none) %}
              {{ temperature is not none and temperature > -237.7
              and humidity is not none and 0 <= humidity <= 100
              and wind is not none and wind >= 0 }}
            '';
            state = ''
              {% set temperature = states('sensor.ws90_temperature') | float(none) %}
              {% set humidity = states('sensor.ws90_humidity') | float(none) %}
              {% set wind = states('sensor.ws90_wind_speed') | float(none) %}
              {% if temperature is not none and temperature > -237.7
              and humidity is not none and 0 <= humidity <= 100
              and wind is not none and wind >= 0 %}
              {# BOM shade approximation; wind in m/s, nominally measured at 10 m. #}
              {% set vapour_pressure = humidity / 100 * 6.105 * e ** (17.27 * temperature / (237.7 + temperature)) %}
              {{ (temperature + 0.33 * vapour_pressure - 0.70 * wind - 4.00) | round(1) }}
              {% else %}
              {{ none }}
              {% endif %}
            '';
          }
          {
            name = "WS90 Warmth";
            unique_id = "ws90_warmth";
            icon = "mdi:thermometer";
            availability = "{{ is_number(states('sensor.ws90_apparent_temperature')) }}";
            state = ''
              {% set temperature = states('sensor.ws90_apparent_temperature') | float(none) %}
              {% if temperature is none %}
              {{ none }}
              {% elif temperature < 10 %}
              Cold
              {% elif temperature < 18 %}
              Chilly
              {% elif temperature < 25 %}
              Mild
              {% elif temperature < 30 %}
              Warm
              {% else %}
              Hot
              {% endif %}
            '';
          }];
        }
        {
          trigger = [{ trigger = "state"; entity_id = ["sensor.ws90_rain_since_9am"]; }];
          condition = [{
            condition = "template";
            value_template = ''
              {{ trigger.from_state is not none
              and trigger.to_state is not none
              and is_number(trigger.from_state.state)
              and is_number(trigger.to_state.state)
              and trigger.to_state.state | float > trigger.from_state.state | float }}
            '';
          }];
          sensor = [{
            name = "WS90 Last Rain Timestamp";
            unique_id = "ws90_last_rain_timestamp";
            device_class = "timestamp";
            state = "{{ now().isoformat() }}";
          }];
        }
        {
          trigger = [{ trigger = "state"; entity_id = ["sensor.ws90_rain_since_9am"]; }];
          condition = [{
            condition = "template";
            value_template = ''
              {% set threshold = states('input_number.ws90_rain_threshold_mm') | float(5) %}
              {{ trigger.from_state is not none
              and trigger.to_state is not none
              and is_number(trigger.from_state.state)
              and is_number(trigger.to_state.state)
              and trigger.to_state.state | float >= threshold
              and trigger.from_state.state | float < threshold }}
            '';
          }];
          sensor = [{
            name = "WS90 Last Heavy Rain Timestamp";
            unique_id = "ws90_last_heavy_rain_timestamp";
            device_class = "timestamp";
            state = "{{ now().isoformat() }}";
          }];
        }
        {
          trigger = [{ trigger = "time_pattern"; hours = "/1"; }];
          sensor = [{
            name = "Days Since Last Rain";
            unique_id = "ws90_days_since_rain";
            unit_of_measurement = "d";
            state_class = "measurement";
            state = ''
              {% set last = as_datetime(states('sensor.ws90_last_rain_timestamp'), none) %}
              {{ (now() - last).days if last is not none else none }}
            '';
          }];
        }
        {
          trigger = [{ trigger = "time_pattern"; hours = "/1"; }];
          sensor = [{
            name = "Days Since Last Heavy Rain";
            unique_id = "ws90_days_since_heavy_rain";
            unit_of_measurement = "d";
            state_class = "measurement";
            state = ''
              {% set last = as_datetime(states('sensor.ws90_last_heavy_rain_timestamp'), none) %}
              {{ (now() - last).days if last is not none else none }}
            '';
          }];
        }
        {
          trigger = [
            { trigger = "time"; at = "09:00:00"; id = "reset"; }
            { trigger = "state"; entity_id = ["sensor.ws90_rain_total"]; id = "update"; }
          ];
          sensor = [{
            name = "WS90 Rain Since 9am";
            unique_id = "ws90_rain_since_9am";
            unit_of_measurement = "mm";
            state_class = "measurement";
            state = ''
              {% set total = states('sensor.ws90_rain_total') %}
              {% if trigger.id == 'reset' %}
              0.0
              {% elif is_number(total) %}
              {% set baseline = this.attributes.get('baseline', total | float) | float %}
              {{ ([total | float - baseline, 0] | max) | round(1) }}
              {% else %}
              {{ this.state }}
              {% endif %}
            '';
            attributes = {
              baseline = ''
                {% set total = states('sensor.ws90_rain_total') %}
                {% if trigger.id == 'reset' and is_number(total) %}
                {{ total | float }}
                {% else %}
                {{ this.attributes.get('baseline', total | float(0)) | float }}
                {% endif %}
              '';
            };
          }];
        }
        {
          trigger = [
            {
              trigger = "state";
              entity_id = [
                "sensor.sigen_plant_battery_state_of_charge"
                "sensor.home_battery_charge_rate"
              ];
            }
            {
              trigger = "time_pattern";
              minutes = "/1";
            }
          ];

          sensor = [
            {
              name = "Home Battery Time to Full";
              unique_id = "home_battery_time_to_full";
              device_class = "duration";
              unit_of_measurement = "h";
              state_class = "measurement";

              availability = ''
                {% set soc = states('sensor.sigen_plant_battery_state_of_charge') %}
                {% set rate = states('sensor.home_battery_charge_rate') %}
                {{ is_number(soc)
                and is_number(rate)
                and soc | float < 100
                and rate | float > 0.1 }}
              '';

              state = ''
                {% set soc = states('sensor.sigen_plant_battery_state_of_charge') | float %}
                {% set rate = states('sensor.home_battery_charge_rate') | float %}
                {{ ((100 - soc) / rate) | round(1) }}
              '';
            }

            {
              name = "Home Battery Time to Empty";
              unique_id = "home_battery_time_to_empty";
              device_class = "duration";
              unit_of_measurement = "h";
              state_class = "measurement";

              availability = ''
                {% set soc = states('sensor.sigen_plant_battery_state_of_charge') %}
                {% set rate = states('sensor.home_battery_charge_rate') %}
                {{ is_number(soc)
                and is_number(rate)
                and soc | float > 0
                and rate | float < -0.1 }}
              '';

              state = ''
                {% set soc = states('sensor.sigen_plant_battery_state_of_charge') | float %}
                {% set rate = states('sensor.home_battery_charge_rate') | float %}
                {{ (soc / (rate | float | abs)) | round(1) }}
              '';
            }
          ];
        }
        {
          trigger = [
            {
              trigger = "state";
              entity_id = [
                "sensor.ws90_rain_since_9am"
              ];
              id = "update";
            }
            {
              trigger = "time";
              at = "09:00:00";
              id = "year_check";
            }
          ];

          # Process sensor updates normally, and reset records
          # at 9am on January 1.
          condition = [{
            condition = "template";
            value_template = ''
              {{ trigger.id == 'update'
              or (now().month == 1 and now().day == 1) }}
            '';
          }];

          sensor = [
            {
              name = "WS90 Wettest Day This Year";
              unique_id = "ws90_wettest_day_this_year";
              device_class = "precipitation";
              unit_of_measurement = "mm";

              state = ''
                {% set current = states('sensor.ws90_rain_since_9am') %}
                {% if trigger.id == 'year_check' %}
                0
                {% elif is_number(current) %}
                {{ ([this.state | float(0),
                current | float] | max) | round(1) }}
                {% else %}
                {{ this.state }}
                {% endif %}
              '';
            }
          ];
        }
      ] ++ builtins.map mkTemperatureRecords temperatureRecordPeriods
        ++ builtins.map mkYearlyMax yearlyMaxRecords;

      sensor = [
        {
          platform = "derivative";
          name = "Master Bathroom Humidity Rate";
          source = "sensor.timmerflotte_temp_hmd_sensor_humidity_2";
          time_window = "00:05:00";
          unit_time = "min";
        }
        {
          platform = "derivative";
          name = "Main Bedroom Bathroom Humidity Rate";
          source = "sensor.timmerflotte_temp_hmd_sensor_humidity";
          time_window = "00:05:00";
          unit_time = "min";
        }
        {
          platform = "derivative";
          name = "BAT0 Charge Rate";
          unique_id = "home_battery_charge_rate";
          source = "sensor.sigen_plant_battery_state_of_charge";
          unit_time = "h";
          time_window = "01:00:00";
          round = 2;
        }
      ];
      automation = "!include automations.yaml";
      logger = {
        default = "warning";
        logs = {
          "homeassistant.components.automation" = "info";
          "homeassistant.config" = "info";
          "homeassistant.core" = "info";
          "homeassistant.helpers.entity_platform" = "info";
        };
      };
      homeassistant = {
        name = "Home";
        latitude = secrets.homeassistant.latitude;
        longitude = secrets.homeassistant.longitude;
        elevation = secrets.homeassistant.elevation;
        unit_system = "metric";
        temperature_unit = "C";
        time_zone = "Australia/Brisbane";
      };
    };
  };
}
