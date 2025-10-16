
Make sure to run the following commands to install graphics and str libraries

- opam install graphics
- opam install str

Not only that, if you are on Mac, you must install Xquartz and run the application on the Xquartz terminal.
The reason for this is that the Xquartz terminal allows us to implement our grapher. The steps for such are below

If you have homebrew
- brew install --cask xquartz

If not
- Go to the website https://www.xquartz.org
- Click on the download link and follow the steps that come with it

When you have it downloaded, open up XQuartz and at the top left corner of your Mac, click
on 'Applications' and then 'Terminal'

Once all installations are made, simply run the command below and follow the steps that pop up in the terminal.

dune exec bin/main.exe