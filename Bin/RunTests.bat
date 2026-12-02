@rem If you want to run the test with another deskew executable just pass it as 
@rem a parameter e.g. "RunTests.bat deskew64"
@set DESKEW=deskew

@set "param1=%~1"
@setlocal EnableDelayedExpansion
@if defined param1 set DESKEW=%param1%

%DESKEW% -h || goto :error
%DESKEW% -o TestOut/ToDir/ ../TestImages/2.png || goto :error
%DESKEW% -t a -a 10 -o TestOut ../TestImages/2.png || goto :error
%DESKEW% -a 10 -o TestOut ../TestImages/3.png || goto :error
%DESKEW% -o TestOut ../TestImages/4.png || goto :error
%DESKEW% -q lanczos -a 10 -o TestOut ../TestImages/5.png || goto :error
%DESKEW% -g c -o TestOut ../TestImages/F1550.jpg || goto :error
%DESKEW% -t 128 -o TestOut/Oute2.png ../TestImages/2.png || goto :error
%DESKEW% -t 180 -o TestOut/OuteF1550.jpg ../TestImages/F1550.jpg || goto :error
%DESKEW% -q nearest -b 00FFFF -o TestOut/Outb5.png ../TestImages/5.png || goto :error
%DESKEW% -r 214,266,933,1040 -o TestOut/Outr4.png ../TestImages/4.png || goto :error
%DESKEW% -m 15,10,%% -o TestOut/Outm4.png ../TestImages/4.png || goto :error
%DESKEW% -t 100 -a 11 -b aa55cc -r 314,366,833,940 -s sp -o TestOut/Outs4.png ../TestImages/4.png || goto :error
%DESKEW% -f b1 -o TestOut/Outf2.png ../TestImages/2.png || goto :error
%DESKEW% -f rgba32 -b 40ff00ff -o TestOut/Outa6.png ../TestImages/6.png || goto :error
%DESKEW% -f g8 -b 77 -s t -o TestOut/Outg6.png ../TestImages/6.png || goto :error
%DESKEW% -g d -m 5,2,% -s w -o TestOut/ ../TestImages/5.png || goto :error
%DESKEW% -a 5 -l 2 -o TestOut/OutlF1550.jpg ../TestImages/F1550.jpg || goto :error
%DESKEW% -d 0.5 -p 300 -m 10,mm -s w -o TestOut/Outdp3.png ../TestImages/3.png || goto :error
%DESKEW% -r auto -s s -o TestOut/Outra3.png ../TestImages/3.png || goto :error
%DESKEW% -o TestOut/OutBlank.png ../TestImages/blank.png || goto :error
%DESKEW% -g f -o TestOut/OutBlankForced.png ../TestImages/blank.png || goto :error
%DESKEW% -g f -l 5 -o TestOut/OutForced5.png ../TestImages/5.png || goto :error
%DESKEW% -s j -o TestOut/OutJson3.png ../TestImages/3.png > TestOut/OutJson3.json || goto :error
%DESKEW% -s r -o TestOut/OutJsonFile3.png ../TestImages/3.png || goto :error
%DESKEW% -s jr -g d -o TestOut/OutJsonDetect5.png ../TestImages/5.png > TestOut/OutJsonDetect5.json || goto :error
%DESKEW% -s l -g d ../TestImages/F1550.jpg || goto :error
%DESKEW% -s rw -g d -o TestOut/Reports/ ../TestImages/3.png || goto :error
%DESKEW% -a 30 -r auto -s h -o TestOut/OutDebug1.png ../TestImages/1big.png || goto :error

%DESKEW% -t a -a 5 -o TestOut/Out1.tif ../TestImages/1-lzw.tif || goto :error
%DESKEW% -b DD -c j95,tjpeg -o TestOut/Out1-lzw-to-jpeg.tif ../TestImages/1-lzw.tif || goto :error
%DESKEW% -t 128 -c tinput -o TestOut/Out1-g4.tif ../TestImages/1-g4.tif || goto :error
%DESKEW% -b DD -c tinput -o TestOut/Out-tiff-jpeg-also-jpeg.tif ../TestImages/tiff-jpeg.tif || goto :error
%DESKEW% -c tinput-lossless -o TestOut/Out-tiff-jpeg-to-lzw.tif ../TestImages/tiff-jpeg.tif || goto :error
%DESKEW% -b FF0000 -c tdeflate -o TestOut/Out1-deflate.tif ../TestImages/1-lzw.tif || goto :error
%DESKEW% -f b1 -o TestOut/Out1-b1.tif ../TestImages/1-lzw.tif || goto :error  

@echo:
@echo [92mTESTS PASSED![0m
@exit /b 0

:error
@echo [91mTESTS FAILED[0m
@exit /b 1
