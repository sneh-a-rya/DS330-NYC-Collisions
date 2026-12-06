//Create the map variable
var map = L.map('map', {
    minZoom: 10
}).setView({
    lat: 40.7128,
    lon: -73.95
}, 12);

//Establish the map from openstreetmap.org
L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', {
    maxZoom: 19,
    attribution: '&copy; <a href="https://openstreetmap.org/copyright">OpenStreetMap contributors</a>'
}).addTo(map);

L.control.scale({imperial: true, metric: true}).addTo(map);

//Create the heatmap layer
var heat = L.heatLayer([], {
    radius: 20,
    blur: 15,
    maxZoom: 17,
    max: 200,
    gradient: {
        0.0: "blue",
        0.25: "cyan",
        0.5: "lime",
        0.75: "yellow",
        1.0: "red"
    }
}).addTo(map);

//Create variables to store collision data
var collisions = [];
var totalCollisions = 0;
var filteredCount = 0;

//Generate the hour options
for (var h = 0; h < 24; h++) {

    var hourLabel;

    if (h == 0) {
        hourLabel = "12 AM";
    } else if (h < 12) {
        hourLabel = h + " AM";
    } else if (h == 12) {
        hourLabel = "12 PM";
    } else {
        hourLabel = (h - 12) + " PM";
    }

    var startOption = document.createElement("option");
    startOption.value = h;
    startOption.textContent = hourLabel;

    var endOption = document.createElement("option");
    endOption.value = h;
    endOption.textContent = hourLabel;

    document.getElementById("start-hour").appendChild(startOption);
    document.getElementById("end-hour").appendChild(endOption);
}

//Set the default hour range
document.getElementById("start-hour").value = 0;
document.getElementById("end-hour").value = 23;

//Load the compressed collision data
async function loadCollisionData() {

    try {

        //Download the compressed CSV file
        document.getElementById("status").textContent =
            "Downloading collision data...";

        var response = await fetch("collisions_spatial.csv.gz");

        //Check whether the file loaded successfully
        if (!response.ok) {
            throw new Error("HTTP error: " + response.status);
        }

        //Read the downloaded data
        var buffer = await response.arrayBuffer();
        var bytes = new Uint8Array(buffer);
        var csvText;

        //Check whether the data is still gzip compressed
        if (bytes[0] == 31 && bytes[1] == 139) {

            document.getElementById("status").textContent =
                "Decompressing collision data...";

            //Decompress the gzip file
            var compressedData = new Blob([buffer]);

            var decompressedStream = compressedData
                .stream()
                .pipeThrough(new DecompressionStream("gzip"));

            //Convert decompressed data to CSV text
            csvText = await new Response(
                decompressedStream
            ).text();

        } else {

            //Handle data already decompressed by the browser
            csvText = new TextDecoder("utf-8").decode(buffer);
        }

        //Parse the CSV data using D3
        document.getElementById("status").textContent =
            "Processing collision data...";

        collisions = d3.csv.parse(csvText, function(d) {

            return {
                point: [
                    Number(d.latitude),
                    Number(d.longitude),
                    1
                ],
                year: Number(d.year),
                borough: d.borough,
                severity: d.severity,
                weekday: d.weekday,
                hour: Number(d.hour)
            };
        });

        //Check whether collision records were loaded
        if (collisions.length == 0) {
            throw new Error("No collision records found.");
        }

        //Store the total number of collisions
        totalCollisions = collisions.length;

        console.log("Collisions loaded:", totalCollisions);

        //Identify available years
        var years = [];

        for (var j = 0; j < collisions.length; j++) {
            if (years.indexOf(collisions[j].year) == -1) {
                years.push(collisions[j].year);
            }
        }

        years.sort(function(a, b) {
            return a - b;
        });

        //Generate the year filter options
        for (var j = 0; j < years.length; j++) {

            var option = document.createElement("option");

            option.value = years[j];
            option.textContent = years[j];

            document.getElementById("year").appendChild(option);
        }

        //Enable the controls
        document.getElementById("filters").disabled = false;
        document.getElementById("intensity-controls").disabled = false;

        //Display all collisions initially
        updateHeatmap();

    } catch (error) {

        //Display an error if the data could not be loaded
        console.error(error);

        document.getElementById("status").textContent =
            "Error loading collision data: " + error.message;
    }
}

//Filter the collision data
function updateHeatmap() {

    //Retrieve the selected filter values
    var selectedYear = document.getElementById("year").value;
    var selectedBorough = document.getElementById("borough").value;
    var selectedSeverity = document.getElementById("severity").value;
    var selectedWeekday = document.getElementById("weekday").value;

    var startHour = Number(
        document.getElementById("start-hour").value
    );

    var endHour = Number(
        document.getElementById("end-hour").value
    );

    //Create an array to store matching collision locations
    var heatPoints = [];

    //Loop through the collision data
    for (var j = 0; j < collisions.length; j++) {

        var collision = collisions[j];

        //Filter by year
        if (selectedYear != "all" &&
            collision.year != Number(selectedYear)) {
            continue;
        }

        //Filter by borough
        if (selectedBorough != "all" &&
            collision.borough != selectedBorough) {
            continue;
        }

        //Filter by collision severity
        if (selectedSeverity != "all" &&
            collision.severity != selectedSeverity) {
            continue;
        }

        //Filter by day of the week
        if (selectedWeekday != "all" &&
            collision.weekday != selectedWeekday) {
            continue;
        }

        //Filter by hour
        if (startHour <= endHour) {

            if (collision.hour < startHour ||
                collision.hour > endHour) {
                continue;
            }

        } else {

            //Handle overnight time ranges
            if (collision.hour < startHour &&
                collision.hour > endHour) {
                continue;
            }
        }

        //Store the collision location
        heatPoints.push(collision.point);
    }

    //Store the number of matching collisions
    filteredCount = heatPoints.length;

    //Update the heatmap intensity
    updateIntensity();

    //Replace the heatmap locations
    heat.setLatLngs(heatPoints);

    //Display the number of matching collisions
    document.getElementById("status").textContent =
        "Collisions matching filters: " +
        filteredCount.toLocaleString() +
        " of " +
        totalCollisions.toLocaleString() +
        " (" +
        (100 * filteredCount / totalCollisions).toFixed(2) +
        "%)";
}

//Adjust heatmap intensity based on zoom and filter settings
function updateIntensity() {

    var zoom = map.getZoom();
    var maxIntensity;

    //Set the maximum intensity based on zoom level
    if (zoom <= 13) {
        maxIntensity = 50 * Math.pow(2, 14 - zoom);
    } else if (zoom <= 15) {
        maxIntensity = 100;
    } else if (zoom == 16) {
        maxIntensity = 150;
    } else {
        maxIntensity = 200;
    }

    //Determine whether automatic adjustment is enabled
    var autoIntensity =
        document.getElementById("auto-intensity").checked;

    //Adjust intensity based on the number of matching collisions
    if (autoIntensity &&
        totalCollisions > 0 &&
        filteredCount > 0) {

        var proportion = filteredCount / totalCollisions;

        maxIntensity =
            maxIntensity * Math.pow(proportion, 0.7);
    }

    //Retrieve the sensitivity slider value
    var sliderValue = Number(
        document.getElementById("intensity").value
    );

    var sensitivity = Math.pow(2, sliderValue);

    //Adjust the maximum intensity using the slider
    maxIntensity = Math.max(
        0.01,
        maxIntensity / sensitivity
    );

    //Update the heatmap appearance
    heat.setOptions({
        max: maxIntensity
    });

    //Update the sensitivity label
    document.getElementById("intensity-value").textContent =
        sensitivity.toFixed(2) + "x";

    //Explain how the current color scale should be interpreted
    if (autoIntensity) {

        document.getElementById("scale-note").textContent =
            "Color intensity adjusts to the selected data and zoom level. " +
            "Colors are not directly comparable across different selections.";

    } else {

        document.getElementById("scale-note").textContent =
            "Automatic adjustment is disabled. Colors can be compared " +
            "across selections at the same zoom level and sensitivity.";
    }
}

//Update the heatmap whenever a filter changes
var filterIDs = [
    "year",
    "borough",
    "severity",
    "weekday",
    "start-hour",
    "end-hour"
];

for (var j = 0; j < filterIDs.length; j++) {

    document.getElementById(filterIDs[j])
        .addEventListener("change", updateHeatmap);
}

//Adjust intensity whenever the user zooms
map.on("zoomend", updateIntensity);

//Adjust intensity when the slider changes
document.getElementById("intensity")
    .addEventListener("change", updateIntensity);

//Update the slider label while dragging
document.getElementById("intensity")
    .addEventListener("input", function() {

        var sensitivity = Math.pow(2, Number(this.value));

        document.getElementById("intensity-value").textContent =
            sensitivity.toFixed(2) + "x";
    });

//Adjust intensity when automatic adjustment is toggled
document.getElementById("auto-intensity")
    .addEventListener("change", updateIntensity);

//Reset all filters and intensity settings
document.getElementById("reset")
    .addEventListener("click", function() {

        document.getElementById("year").value = "all";
        document.getElementById("borough").value = "all";
        document.getElementById("severity").value = "all";
        document.getElementById("weekday").value = "all";

        document.getElementById("start-hour").value = 0;
        document.getElementById("end-hour").value = 23;

        document.getElementById("intensity").value = 0;
        document.getElementById("auto-intensity").checked = true;

        updateHeatmap();
    });

//Load the collision data when the page opens
loadCollisionData();