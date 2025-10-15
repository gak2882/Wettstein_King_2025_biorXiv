// z_project_all.ijm
// 
// This script Z-projects all .dv image files (excluding _REF.dv image files) in a 
// directory called input. The Z-projected files are saved as Jpeg and Tif images in 
// the directory called output.

// User-specified parameters
input = "/Users/grantking/Desktop/temp";
output = "/Users/grantking/Desktop/tempout";

// z_project function takes as inputs:
// input = the directory containing unprocessed images
// output = the directory where processed images should be saved
// filename = the name of the file to be z-projected
// for the output file, appends _zproj to file name
function z_project(input, output, filename) {
	run("Bio-Formats Windowless Importer", "open="+input+"/"+filename+" color_mode=Composite view=Hyperstack stack_order=XYCZT use_virtual_stack");
	run("Z Project...", "projection=[Max Intensity] all");
	filenamelength = lengthOf(filename);
	filenamenoextension = substring(filename, 0, filenamelength - 4); // removes the .dv from filename
	//saveAs("Jpeg", output + "/" + filenamenoextension + "_zproj");
	saveAs("Tiff", output + "/" + filenamenoextension + "_zproj");
	run("Close All"); // This command is critical because it also clears memory!
}

// loops through files in the directory
// applies the z_project function to each file
list = getFileList(input);
for (i = 0; i < list.length; i++) {
	currentfilename = list[i];
	print("Now Processing: " + currentfilename);
	if (endsWith(currentfilename, ".tif")) {
		if (! endsWith(currentfilename, "REF.dv")) {
			z_project(input, output, currentfilename);
		}
	}
}