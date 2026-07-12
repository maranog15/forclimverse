#' Function create_mngtxml
#'
#' It writes the managment xml file on your device.
#' @param outPathXml Char. A working directory into which the management xml should be written.
#' @param contolFileMngt Tibble. A data frame containing all parameters for the management xml.
#' You should use function 'make_mngtctrl' to produce it.
#' @return No reutrn value. Function writes the management xml onto your device.
#' @import XML
#' @export
create_mngtxml <- function(outPathXml, contolFileMngt){
    ## throw error message
    if(missing(contolFileMngt)) stop("Argument 'contolFileMngt' is missing with no default value.")
    if(missing(outPathXml)) stop("Argument 'outPathXml' is missing with no default value.")

    # loop over lines of controlFileSetup for one setup.xml per scenario
    for (i in 1:length(contolFileMngt$kStart)) {
        ## open new xml
        top <- XML::newXMLDoc()
        ### Node 1
        mngtData <- XML::newXMLNode("managementData", doc = top)

        ### node 2
        ops <- XML::newXMLNode("operations", parent = mngtData)
        # node 2.1
        phase <- XML::newXMLNode("phase", parent = ops)
        # node 2.1.1
        XML::newXMLNode("ID", contolFileMngt$IDph[[i]], parent = phase)
        # node 2.1.2
        XML::newXMLNode("kStart", contolFileMngt$kStart[[i]], parent = phase)
        # node 2.1.3
        XML::newXMLNode("kEnd", contolFileMngt$kEnd[[i]], parent = phase)
        # node 2.1.4
        XML::newXMLNode("kCycleLength", contolFileMngt$kCycleLength[[i]], parent = phase)
        # node 2.1.5
        phaseOp <- XML::newXMLNode("operation", parent = phase)
        # node 2.1.5.1 - 2.1.5.3
        XML::newXMLNode("ID", contolFileMngt$IDop[[i]], parent = phaseOp)
        XML::newXMLNode("kType", contolFileMngt$kType[[i]], parent = phaseOp)
        XML::newXMLNode("kCycleYear", contolFileMngt$kCycleYear[[i]], parent = phaseOp)
        # node 2.1.5.4
        specList <- XML::newXMLNode("speciesList", parent = phaseOp)
        # node 2.1.5.4.1 - 2.1.5.4.2
        XML::newXMLNode("name", contolFileMngt$nameSpList[[i]], parent = specList)
        XML::newXMLNode("path", contolFileMngt$pathSpList[[i]], parent = specList)
        specList # close node 2.1.5.4
        # node 2.1.5.5
        opPars <- XML::newXMLNode("operationParameters", parent = phaseOp)
        # node 2.1.5.5.1 - 2.1.5.5.2
        XML::newXMLNode("name", contolFileMngt$nameOp[[i]], parent = opPars)
        XML::newXMLNode("path", contolFileMngt$pathOp[[i]], parent = opPars)
        opPars # close node 2.1.5.5

        phaseOp # close node 2.1.5
        phase # close node 2.1
        ops # close node 2

        ### node 3
        harvest <- XML::newXMLNode("harvest", parent = mngtData)
        kT <- XML::newXMLNode("kType", parent = harvest)
        XML::newXMLNode("ID", "00", parent = kT)
        XML::newXMLNode("name", "Tending", parent = kT)
        XML::newXMLNode("kIntensity", contolFileMngt$kIntensity[[i]], parent = kT)
        XML::newXMLNode("kb", contolFileMngt$kb[[i]], parent = kT)
        kT

        kT <- XML::newXMLNode("kType", parent = harvest)
        XML::newXMLNode("ID", "01", parent = kT)
        XML::newXMLNode("name", "ThinningBelow", parent = kT)
        XML::newXMLNode("kIntensity", contolFileMngt$kIntensity[[i]], parent = kT)
        XML::newXMLNode("kb", contolFileMngt$kb[[i]], parent = kT)
        kT

        kT <- XML::newXMLNode("kType", parent = harvest)
        XML::newXMLNode("ID", "02", parent = kT)
        XML::newXMLNode("name", "ThinningAbove", parent = kT)
        XML::newXMLNode("kIntensity", contolFileMngt$kIntensity[[i]], parent = kT)
        XML::newXMLNode("kb", contolFileMngt$kb[[i]], parent = kT)
        kT
        kT <- XML::newXMLNode("kType", parent = harvest)
        XML::newXMLNode("ID", "03", parent = kT)
        XML::newXMLNode("name", "Stripfelling", parent = kT)
        XML::newXMLNode("kArea", contolFileMngt$kArea[[i]], parent = kT)
        kT
        kT <- XML::newXMLNode("kType", parent = harvest)
        XML::newXMLNode("ID", "04", parent = kT)
        XML::newXMLNode("name", "Groupselection", parent = kT)
        XML::newXMLNode("kArea", contolFileMngt$kArea[[i]], parent = kT)
        kT

        kT <- XML::newXMLNode("kType", parent = harvest)
        XML::newXMLNode("ID", "05", parent = kT)
        XML::newXMLNode("name", "Targetcut", parent = kT)
        XML::newXMLNode("kIntensity", contolFileMngt$kIntensity[[i]], parent = kT)
        XML::newXMLNode("kTargetDBH", contolFileMngt$kTargetDBH[[i]], parent = kT)
        kT

        kT <- XML::newXMLNode("kType", parent = harvest)
        XML::newXMLNode("ID", "06", parent = kT)
        XML::newXMLNode("name", "Clearcut", parent = kT)
        XML::newXMLNode("kIntensity", contolFileMngt$kIntensity[[i]], parent = kT)
        kT

        kT <- XML::newXMLNode("kType", parent = harvest)
        XML::newXMLNode("ID", "07", parent = kT)
        XML::newXMLNode("name", "Shelterwood", parent = kT)
        XML::newXMLNode("kIntensity", contolFileMngt$kIntensity[[i]], parent = kT)
        XML::newXMLNode("kShelterDens", contolFileMngt$kShelterDens[[i]], parent = kT)
        XML::newXMLNode("kMinH", contolFileMngt$kMinH[[i]], parent = kT)
        XML::newXMLNode("kMaxH", contolFileMngt$kMaxH[[i]], parent = kT)
        kT

        kT <- XML::newXMLNode("kType", parent = harvest) # Rasche 2012
        XML::newXMLNode("ID", "08", parent = kT)
        XML::newXMLNode("name", "Plenter", parent = kT)
        XML::newXMLNode("kResBA", contolFileMngt$kResBA[[i]], parent = kT)
        XML::newXMLNode("kq", contolFileMngt$kq[[i]], parent = kT)
        XML::newXMLNode("kTargetDBH", contolFileMngt$kTargetDBH[[i]], parent = kT)
        XML::newXMLNode("kClassWidth", contolFileMngt$kClassWidth[[i]], parent = kT)
        kT

        kT <- XML::newXMLNode("kType", parent = harvest) # Mina et al. (2017)
        XML::newXMLNode("ID", "09", parent = kT)
        XML::newXMLNode("name", "Removals", parent = kT)
        kT

        kT <- XML::newXMLNode("kType", parent = harvest) # Mina et al. (2017)
        XML::newXMLNode("ID", "10", parent = kT)
        XML::newXMLNode("name", "RDC", parent = kT)
        kT

        kT <- XML::newXMLNode("kType", parent = harvest) # Mina (2017)
        XML::newXMLNode("ID", "11", parent = kT)
        XML::newXMLNode("name", "ADC", parent = kT)
        kT

        kT <- XML::newXMLNode("kType", parent = harvest) # Schmid (2014, MSc)
        XML::newXMLNode("ID", "12", parent = kT)
        XML::newXMLNode("name", "ZTree", parent = kT)
        kT

        kT <- XML::newXMLNode("kType", parent = harvest)
        XML::newXMLNode("ID", "13", parent = kT)
        XML::newXMLNode("name", "KT13", parent = kT)
        kT

        kT <- XML::newXMLNode("kType", parent = harvest)
        XML::newXMLNode("ID", "14", parent = kT)
        XML::newXMLNode("name", "KT14", parent = kT)
        kT

        kT <- XML::newXMLNode("kType", parent = harvest) # Thrippleton et al. (2020)
        XML::newXMLNode("ID", "15", parent = kT)
        XML::newXMLNode("name", "MFPlenter", parent = kT)
        XML::newXMLNode("kVolLim", contolFileMngt$kVolLim[[i]], parent = kT)
        XML::newXMLNode("kIntensity", contolFileMngt$kIntensity[[i]], parent = kT)
        XML::newXMLNode("kTargetDBH", contolFileMngt$kTargetDBH[[i]], parent = kT)
        kT

        harvest # close node 3
        mngtData # close node 1

        ## save on device
        cat(XML::saveXML(top, file = paste0(outPathXml, contolFileMngt$fileName[[i]])))
        print("management.xml created successfully!")

    }
} # end create_mngtxml()

#' Function make_mngtctrl
#'
#' It creates a control file containing the management xml's parameters which are then required to run the function 'create_mngtxml'.
#' It takes ForClim parameters including their values as arguments.
#' For a parameter descriptions see ForClim Documentation or User's Guide.
#' @param fileName Char. Desired file name of management XML with default "Management_dry-submontane.xml",
#' @param IDph Char. ID of phase with default "00".
#' @param kStart Int. Start year of management with default 1000,
#' @param kEnd Int. End year of management interventions with default 2000.
#' @param kCycleLength Int. Period in which the whole area should be harvested, i.e. intervention cycle with default 30
#' @param IDop Char. Id per harvest intervention with default "00".
#' @param kType Char. Harvest technique with default "08", which is plentering.
#' See Rasche et al., 2011, Getting a virtual forester fit for the challenge of climatic change,
#' J. of Appl. Ecology, 48, p. 1174-1186.: http://doi.wiley.com/10.1111/j.1365-2664.2011.02014.x
#' @param kCycleYear Int. Year of 'kCycleLength' in which the operation should be performed with default 0.
#' @param nameSpList Char. Name of phase xml with default "Phase_allCanBeHarvested.xml".
#' Note there is no function to produce it automatically.
#' Please, see examples for further details. To the current state of the package, you need to create
#' it yourself if required.
#' @param pathSpList Char. Path to phase XML with default "Data/Management/".
#' @param nameOp Char. Name of harvest xml with default "harvests.xml". Note there is no
#' function to produce it automatically. Please, see ForClim User's Guide and Documentation for further details.
#' To the current state of the package, you need to create it yourself if required.
#' @param pathOp Char. Path to harvest XML with default "Data/Management/".
#' @param kIntensity Int. Harvest intensity with default  1.0.
#' @param kb Int. Used in kType 1 with default 2.5.
#' @param kTargetDBH Num. Target stem diameter with default 60 cm.
#' @param kShelterDens Num. Density of sheltering trees with default 1.0.
#' @param kArea Int. Area in strip felling with default 14.
#' @param kMinH Int. Desired minimum height of shelter trees in cm with default 1500.
#' @param kMaxH Int. Desired maximum height of shelter trees in cm with default 4500.
#' @param kResBA Num. Desired residual basal area of equilibrium state with default of 35 m2/ha,
#' @param kq Num. Used in kType 8 with default 1.3.
#' @param kClassWidth Num. Width of stem diameter class with default 4 cm.
#' @param kVolLim Int. Limit of total removal volume in percent with default 7%.
#' @import tibble
#' @return A data frame containing the parameters to be passed on to function
#' 'create_mngtxml'.
#' @export
make_mngtctrl <- function(fileName = "Management_dry-submontane.xml",
                          IDph = "00",
                          kStart = 1000,
                          kEnd = 2000,
                          kCycleLength = 30,
                          IDop = "00",
                          kType = "08",
                          kCycleYear = 0,
                          nameSpList = "Phase_allCanBeHarvested.xml",
                          pathSpList = "../../Data/Management/",
                          nameOp = "harvests.xml",
                          pathOp = "../../Data/Management/",
                          kIntensity = "1.0",
                          kb = 2.5,
                          kTargetDBH = 60,
                          kShelterDens = 1.0,
                          kArea = 14,
                          kMinH = 1500,
                          kMaxH = 4500,
                          kResBA = 50,
                          kq = 1.3,
                          kClassWidth = 4,
                          kVolLim = 7
){

    ## throw error message and warning
    warning("Note: Check if you need the deault values of FC-parameters
    that are passed to function 'makeCtrlFl_mngt' carefully!
            Any mistakes would lead to wrong simulation results!")

    ## create tibble for control file
    controlFile.mngt <- tibble::tibble(fileName = fileName,
                                       IDph = IDph,
                                       kStart = kStart,
                                       kEnd = kEnd,
                                       kCycleLength = kCycleLength,
                                       IDop = IDop,
                                       kType = kType,
                                       kCycleYear = kCycleYear,
                                       nameSpList = nameSpList,
                                       pathSpList = pathSpList,
                                       nameOp = nameOp,
                                       pathOp = pathOp,
                                       kIntensity = kIntensity,
                                       kb = kb,
                                       kArea = kArea,
                                       kTargetDBH = kTargetDBH,
                                       kShelterDens = kShelterDens,
                                       kMinH = kMinH,
                                       kMaxH = kMaxH,
                                       kResBA = kResBA,
                                       kq = kq,
                                       kClassWidth = kClassWidth,
                                       kVolLim = kVolLim
    )
    ## output of the function
    return(controlFile.mngt)

} # end make_mngtctrl


#'  Function make_mngtphasectrl
#'
#'  It reads in a species template containing the parameters for the tree species
#'  that have been parameterized for ForClim so far. This template can be used to define management steps and species to harvest.
#' @param pathPhaseTemp Char. Path to the template. Default is NA. If NA the function uses data provided with the package in '/inst/extdata/'
#' @param namePhaseTemp Char. Name of the template. Default is NA. If NA the function uses data provided with the package in 'SpeciesList_SpNaiS.txt'
#' @return A data frame containing all species that are allowed to be harvested.
#' It is used as input to 'create_mngtphasexml'.
#' @import xml2 tibble
#' @export
make_mngtphasectrl <- function(pathPhaseTemp = NA,
                               namePhaseTemp = NA){

    if(is.na(pathPhaseTemp) & is.na(namePhaseTemp)) {
        # read in default species template
        phaseXml <- xml2::read_xml(system.file("extdata", "Phase_allCanBeHarvested.xml", package = "forclimeth"))
        #phaseXml <- xml2::read_xml(paste0(getwd(), "/inst/extdata/Phase_allCanBeHarvested.xml"))
        # throw warning message
        warning("Arguments 'pathPhaseTemp' and 'namePhaseTemp' are 'NA'. Thus,
        you will use default data coming along with this package
                (see '/inst/extdata/Phase_allCanBeHarvested.xml').
                If you want to use other data than this default,
                please enter the path and file name to your desired phase xml file.")
    } else {
        ## read in individual species template
        phaseXml <- xml2::read_xml(paste0(pathPhaseTemp, namePhaseTemp))
    }

    # extract values from nodes in xml automatically
    # counters for loop (cols and rows)
    # counter for number species
    speciesCount <- xml2::xml_name(xml2::xml_find_all(phaseXml, ".//harvestSpecies"))
    # read distinct names of tags per 'harvestSpecies' node
    kNodes <- base::unique(xml2::xml_name(xml2::xml_children(xml2::xml_children(phaseXml))))
    # create empty result data frame
    ctrlFl.phase <- tibble::tibble(matrix(ncol = length(kNodes), nrow = length(speciesCount)))
    # For every species, take common parameters (cols) and fill in parameter values (rows)
    for (i in 1:length(kNodes)) {

        ctrlFl.phase[i] <- xml2::xml_text(xml2::xml_find_all(phaseXml, paste0(".//", kNodes[i])))

    }
    # assign column headers
    colnames(ctrlFl.phase) <- kNodes

    # output of function
    return(ctrlFl.phase)

} # end make_mngtphasectrl


#' It writes the phase xml on your device. A 'phase' represents a series of steps or harvesting operations.
#' @param outPathXml Char. Working directory into which your phase xml should be stored.
#' @param controlFilePhase tibble: A data frame containing all parameters for the phase xml.
#' You should use the function 'make_mngtphasectrl' to produce it.
#' @param FCversion Char. The version of ForClimC with default "4.0.1". Do not change it.
#' @param namePhaseFile Char. Name of the output file, e.g. "Phase_allCanBeHarvested.xml"
#' @return There is no return because function writes phase xml on the device.
#' @import XML
#' @export
create_mngtphasexml <- function(outPathXml, controlFilePhase, FCversion = "4.0.1", namePhaseFile){
    ## throw error message
    if(missing(controlFilePhase)) stop("Argument 'controlFilePhase' is missing with no default.")
    if(missing(outPathXml)) stop("Argument 'outPathXml' is missing with no default.")
    if(missing(namePhaseFile)) stop("Argument 'namePhaseFile' is missing with no default.")

    ## open new xml
    top <- XML::newXMLDoc()

    phaseData <- XML::newXMLNode("harvestSpeciesData", doc = top) # open top node harvestSpeciesData

    ### node 1
    # loop over lines of controlFile for one xml
    for (i in 1:length(controlFilePhase$kID)) {
        species <- XML::newXMLNode("harvestSpecies", parent = phaseData)
        XML::newXMLNode("kID", controlFilePhase$kID[[i]], parent = species)
        species # close node species
    } # end-for loop species-specific parameters
    phaseData # close node speciesData

    ## save xml on device
    cat(XML::saveXML(top, file = paste0(outPathXml, namePhaseFile)))
    print("phase.xml created successfully!")

} # end function create_mngtphasexml()


