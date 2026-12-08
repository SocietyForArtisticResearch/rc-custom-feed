#!/bin/sh



# build the rcfeed iframe and generator form
elm make src/Main.elm --output build/elm.js
elm make src/Generate.elm --output generate/elm.js

# build
echo "copying index.html and build/elm.js to /var/www/html/ and a json"
cp index.html /var/www/html/rcfeed/index.html
cp build/elm.js /var/www/html/rcfeed/build/elm.js

echo "also copy generate and assets using rsync"
cp -v generate/index.html /var/www/html/rcfeed/generate/index.html
cp -v generate/elm.js /var/www/html/rcfeed/generate/elm.js

sh fetch-portals.sh
cp all_portals.json /var/www/html/rcfeed/generate/all_portals.json

rsync -avh --delete assets /var/www/html/rcfeed/assets

chown -R www-data:www-data /var/www/html/rcfeed
