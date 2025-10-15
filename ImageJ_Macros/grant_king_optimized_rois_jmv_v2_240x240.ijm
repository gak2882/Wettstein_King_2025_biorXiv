//new version of macro for Grant King, NE and nucleoplasm measurements of Nups, using masks instead of line profiles.

//To do: check option to skip submask
//Faster/memory optimized way to crop ROIs?

#@ File (label = "Input Directory", style="directory") input
#@ File (label = "Output Directory", style="directory") output
#@ String (label = "Filetype", value = ".dv") type
#@ Integer (label = "Channel for nucleoplasmic marker", value = 1) nucCh
#@ Integer (label = "Channel for Nup marker", value = 2) nupCh
#@ Boolean (label = "Make substack?", value = 0) makeStack
#@ String (label = "Timepoints to subset (can leave blank)", value = "1-9") tpoints

roiManager("Show All with labels");

//make folders in output directory for TIFF substacks, ROIs and measurement CSVs

substacks = output + File.separator + "TIFF_substacks/";
if (!File.exists(substacks)) {
	File.makeDirectory(substacks);
}

rois = output + File.separator + "ROIs/";
if (!File.exists(rois)) {
	File.makeDirectory(rois);
}
roiManager("reset");

//make list of files in input directory, open virtually and have user define channels and ROIs

filelist = getFileList(input);
for (j = 0; j < lengthOf(filelist); j++) {
    if (endsWith(filelist[j], type)) { 
        run("Bio-Formats Importer", "open=["+input+File.separator + filelist[j]+"] color_mode=Default rois_import=[ROI manager] view=Hyperstack stack_order=XYCZT use_virtual_stack");
    	orig = getTitle();
    	run("Maximize");
    	dupname = substring(orig, 0, indexOf(orig, type));
    	Stack.setChannel(nucCh);
    	Stack.getDimensions(width, height, channels, slices, frames);
    	Stack.setSlice(slices/2);
    	run("Enhance Contrast", "saturated=0.15");
    	Stack.setChannel(nupCh);
    	run("Enhance Contrast", "saturated=0.15");
    	setTool("rectangle");
		makeRectangle(420, 101, 240, 240);
    	waitForUser("Set ROIs to be cropped for analysis");
    	count=roiManager("count");
    	roiManager("save", rois+dupname+"_nuclei_ROIs.zip");
    	close(orig);
    	
    	//Loop through and extract x and y locations for ROIs, use to open image stack and crop on import. Make substacks of relevant timepoints, save out individual nuclei/ROIs as TIFF stacks
    	//have to add open virtual stack every loop because opening with crop closes the virtual image stack
    	for (i = 0; i < count; i++) {
    		run("Bio-Formats Importer", "open=["+input+File.separator + filelist[j]+"] color_mode=Default rois_import=[ROI manager] view=Hyperstack stack_order=XYCZT use_virtual_stack");
    		orig = getTitle();
    		dupname = substring(orig, 0, indexOf(orig, type));
    		roiManager("select", i);
    		Roi.getBounds(x, y, width, height);
    		run("Bio-Formats Importer", "open=["+ input + File.separator + filelist[j]+"] color_mode=Default crop rois_import=[ROI manager] view=Hyperstack stack_order=XYCZT x_coordinate_1="+x+" y_coordinate_1="+y+" width_1="+width+" height_1="+height);
			cropped=getTitle();
			run("Subtract Background...", "rolling=15 stack");
			run("Maximize");
			Stack.setChannel(nucCh);
    		Stack.getDimensions(width, height, channels, slices, frames);
    		Stack.setSlice(slices/2);
    		run("Enhance Contrast", "saturated=0.15");
    		Stack.setChannel(nupCh);
    		run("Enhance Contrast", "saturated=0.15");
			
			if (lengthOf(tpoints) > 0) {
				run("Make Substack...", "channels=1-"+channels+" slices=1-"+slices+" frames="+tpoints);
			} else if (makeStack == 1) {
				//including this waitforuser because can't navigate through slices/channels in Make Substack window
				waitForUser("Examine stack to choose substack parameters");
				run("Make Substack...");
			}
			rename("substack");
			saveAs("Tiff...", substacks+dupname+"_nucleus_"+(i+1)+"_substack.tif");
			close();
			close(cropped);
			run("Collect Garbage");
    	}

    	//reset ROIs, close virtual image

    	roiManager("reset");
    	close(orig);
    	run("Collect Garbage");
    	wait(500); 	    
    } 

}

