#' Import a single 'ELAN' '*.eaf' file
#' 
#' Advice: In most situations it is more convenient to use \code{act::corpus_new}, \code{act::corpus_import} for importing annotation files.
#'  
#' Imports the contents of a 'ELAN' .eaf file and returns a transcript object.
#' The input to this function is either the path to an .eaf file or the contents of a .eaf file obtained from the \code{@file.content} of an existing transcript object by \code{readLines()}.
#' The slot \code{@file.content} is only filled when the option \code{act.import.storefileContentInTranscript} is \code{TRUE} (default \code{FALSE}).
#' If you pass 'fileContent' you need to pass 'transcriptName' as parameter, too.
#' 
#' Please note:
#' - 'ELAN' offers a variety of tier types, some including dependencies from other tiers. Therefore not all annotations do actually have a time value. Missing values will be detected in the superordinate tier or will be interpolated. You will not be able to recognize interpolated values in the annotations.  
#' - Please also note that dependencies between tiers in you .eaf file are not reflected in the transcript object within the act package.
#' 
#' @param filePath Character string; input path of a single 'ELAN' .eaf file.
#' @param fileContent Vector of character strings; contents of an 'ELAN' .eaf file read by \code{readLines()}.
#' @param transcriptName Character string; name of the transcript.
#' 
#' @return Transcript object.
#' 
#' @seealso \link{corpus_import}, \link{corpus_new}, \link{import}, \link{import_exb}, \link{import_rpraat}, \link{import_textgrid}  
#' 
#' @export
#'
#' @example inst/examples/import_eaf.R
#' 
import_eaf <- function(filePath=NULL, 
					   fileContent=NULL, 
					   transcriptName=NULL) {
	
	# filePath<- rstudioapi::selectFile()
	# fileContent<-NULL
	# transcriptName<-NULL
	if (is.null(filePath) & is.null(fileContent)) {
		cli::cli_abort("You need to pass as parameter eiter a file path to a TextGrid file (filePath) or the contents of a TextGrid file (fileContent) as parameter.")
	}
	if (!is.null(filePath) & !is.null(fileContent)) {
		cli::cli_abort("Please pass only filePath or fileContent as parameter, not both.")
	}
	if (!is.null(fileContent) & is.null(transcriptName)) {
		cli::cli_abort("If you pass {.arg fileContent} you need to pass {.arg transcriptName} as parameter, too.")
	}

	#--- get transcript name
	t 					<- methods::new("transcript")
	t@file.path 			<- if(is.null(filePath)) {""} else {filePath}
	
	#--- get transcript name
	if (!is.null(transcriptName)) {
		t@name <- transcriptName
	} else {
		if(!is.null(filePath)) {
			t@name <- tools::file_path_sans_ext(basename(filePath))			
		} else {
			t@name <- "imported transcript"
		}
	}
	
	t@file.type 			 <- "eaf"
	t@file.encoding          <- "UTF-8"
	t@import.result 		 <- "ok"
	t@load.message 	         <- ""
	#t@annotations				<- .emptyAnnotations

	if (!is.null(filePath)) {
		#--- check if file exists
		if (!file.exists(filePath)) {
			t@import.result 		<- "error"
			t@load.message   <- "File does not exist."
			return(t)
		}
		
		#=== READ lines via robust encoding detection
		read_result <- helper_annotationfile_read(
			filePath       = filePath,
			expectedHeader = NULL,
			fileType       = "eaf",
			verbose        = TRUE
		)
		if (read_result$status != "ok") {
			t@import.result <- "error"
			t@load.message  <- if (nzchar(read_result$message)) read_result$message else "File could not be read."
			return(t)
		}
		myeaf <- read_result$lines
		t@file.encoding <- read_result$encoding_detected
		if (!length(options()$act.import.storefileContentInTranscript)==0) {
			if (options()$act.import.storefileContentInTranscript==TRUE) {
				t@file.content <- myeaf
			}
		}
	}
	if (!is.null(fileContent)) {
		myeaf <- fileContent 
	}
	
	if(is.null(myeaf)) 	{
		t@import.result 		<- "error"
		t@load.message   <- "File not read."
		return(t)
	} 
	
	annotations.empty.skipped <- 0L

	#=== merge lines into a long text
	myeaf.merge <- stringr::str_c(myeaf, collapse = "\n")
	if (!stringr::str_detect(myeaf.merge, pattern="http://www.mpi.nl/tools/elan/EAFv3.0.xsd" )) {
		t@import.result 		<- "error"
		t@load.message   <- "File not recognized as .eaf file version EAFv3.0.xsd"
		return(t)
	}
	#remove a strange unicode character
	myeaf.merge <- stringr::str_replace_all(myeaf.merge, pattern='\\x1B', replacement='')
	
	#== extract media links
	regex_media <- '(?s)(?<=\\bMEDIA_URL=").+?(?=")'
	medialinks <- stringr::str_match_all(myeaf.merge, regex_media)
	medialinks <- unique(unlist(medialinks))
	medialinks <- .eaf_media_path(medialinks)
	# ELAN writes "&amp;" for an ampersand in a folder name
	medialinks <- .xml_decode(medialinks)
	
	#=== extract linguistic_types and constraints
	regex_constraints <- '(?s)(<LINGUISTIC_TYPE)(.*?CONSTRAINTS="(.*?)")(.*?LINGUISTIC_TYPE_ID="(.*?)")(.*?/>)'
	constraints <- stringr::str_match_all(myeaf.merge, regex_constraints)
	constraints <- do.call(rbind, lapply(constraints, data.frame, stringsAsFactors=FALSE))
	constraints <- data.frame(cbind(type.id=constraints[,6], 
									constraint=constraints[,4]), 
							  stringsAsFactors=FALSE)
	if (nrow(constraints)==0) {
		constraints <- data.frame(type.id=as.character("no-constraint"), constraint=as.character("No_Constraint"), stringsAsFactors=FALSE)
	} else {
		constraints <- rbind(constraints, c(type.id="no-constraint",constraint="No_Constraint"), stringsAsFactors=FALSE)
	}
	#View(constraints)
	
	#== extract time slots
	regex_timeorder <- '(?s)<TIME_ORDER.+?/TIME_ORDER>'
	timeorder <- unlist(unlist(stringr::str_match(myeaf.merge, regex_timeorder)))
	regex_timeslots <- '(?s)(<TIME_SLOT.*?TIME_SLOT_ID="(.*?)")(.*?)(TIME_VALUE="(.*?)")?(/>)'
	timeslots <- stringr::str_match_all(timeorder, regex_timeslots)
	timeslots <- do.call(rbind, lapply(timeslots, data.frame, stringsAsFactors=FALSE))
	#View(timeslots)
	timeslots <- data.frame(cbind(timeSlotID=timeslots[,3], value=timeslots[,6]), stringsAsFactors=FALSE)
	timeslots$value <- as.double(timeslots$value)/1000
	#View(timeslots)
	
	#=== extract annotations
	#Split the entire eaf
	#get position of beginning of "<tier"
	pos.tier <- data.frame(stringr::str_locate_all(myeaf.merge, pattern="<TIER")[[1]],stringsAsFactors=FALSE )
	annotations.block <- c()
	if (nrow(pos.tier)>0) {
		pos.lingtype <- stringr::str_locate(myeaf.merge, pattern="<LINGUISTIC_TYPE")[1,1]
		if (nrow(pos.tier)==1) {
			annotations.block <- unlist(stringr::str_sub(myeaf.merge, pos.tier$start, pos.lingtype-1))
		} else {
			repl <- c(pos.tier$start[2:nrow(pos.tier)], pos.lingtype)
			pos.tier$end <- repl-1
			annotations.block <- unlist(stringr::str_sub(myeaf.merge, pos.tier$start, pos.tier$end))
		}
		#print(stringr::str_sub(annotations.block,1,200))
		#length(annotations.block)
		#cat(annotations.block)
	}
	
	#=== extract tier info
	tier.ling_type_ref <- '(<TIER)(.*LINGUISTIC_TYPE_REF="(.*?)")?'
	tier.ling_type_ref <- stringr::str_match_all(annotations.block, tier.ling_type_ref)
	tier.ling_type_ref <- do.call(rbind, lapply(tier.ling_type_ref, data.frame, stringsAsFactors=FALSE))
	tier.ling_type_ref <- tier.ling_type_ref[,4]
	#View(tier.ling_type_ref)
	
	regex_name <- '(?s)(<TIER)(.*TIER_ID="(.*?)")?'
	tierName <- stringr::str_match_all(annotations.block, regex_name)
	tierName <- do.call(rbind, lapply(tierName, data.frame, stringsAsFactors=FALSE))
	tierName <- tierName[,4]
	#View(tierName)
	
	regex_tierparent_ref <- '(?s)(<TIER)(.*PARENT_REF="(.*?)")?'
	tier.parent_ref <- stringr::str_match_all(annotations.block, regex_tierparent_ref)
	tier.parent_ref <- do.call(rbind, lapply(tier.parent_ref, data.frame, stringsAsFactors=FALSE))
	tier.parent_ref <- tier.parent_ref[,4]
	#View(tier.parent_ref)
	
	if (is.null (tierName)) {
		#if there are no tiers in the file
		tiers <- data.frame(tierName=as.character(), 
							tierType.ref=as.character(), 
							tier.parent.ref=as.character(), 
							tier.hierarchy=as.character(),
							stringsAsFactors = FALSE)
		
	} else {
		
		tiers <- data.frame(cbind(tierName=tierName, 
									 tierType.ref=tier.ling_type_ref, 
									 tier.parent.ref=tier.parent_ref, 
									 tier.hierarchy=NA),
							stringsAsFactors = FALSE)
		#View(tiers)
		
		#construct the hierarchy of the tiers
		tiers$tier.hierarchy[is.na(tiers$tier.parent.ref)]<- 1
		hierarchy <- 0
		
		for (i in 1:nrow(tiers)) {
			#exit loop if all tiers have already a place in the hierarcy   
			if (!any(is.na(tiers$tier.hierarchy))) {
				break
			}
			hierarchy <- hierarchy+1
			tierNames.currentlevel <- tiers$tierName[which(tiers$tier.hierarchy==hierarchy)]
			if (length(tierNames.currentlevel)!=0) {
				for (j in 1:length(tierNames.currentlevel)) {
					tierNames.currentlevel
					tiers$tier.hierarchy[which(tiers$tier.parent.ref==tierNames.currentlevel[j])] <- hierarchy+1
				}
			}
		}
		#View(tiers)
		
		#=get the actual constraint of the tier
		#remember the order
		tiers$order <- 1:nrow(tiers)
		#merge with constraints
		tiers <- merge(x = tiers, y = constraints, by.x = "tierType.ref", by.y="type.id", all.x = TRUE)
		#restore initial order
		tiers <- tiers[order(tiers$order),]
		tiers$constraint[is.na(tiers$constraint)]<- "No_Constraint"
		#View(constraints)
		#View(tiers.m)
		
		#---create unique tierNames
		if (length(tiers$tierName[duplicated(tiers$tierName)])>0) {
			renamed_tiers <- unique(tiers$tierName[duplicated(tiers$tierName)])
			tiers$tierName <- make.unique(tiers$tierName)
			t@import.result 		<- "ok"
			t@load.message   <- paste0("Some tiers have been renamed since their names were not unique: ", paste(renamed_tiers, collapse=", "))
		}
		
			
		annotations <- data.frame()
		if (nrow(tiers)>0) {
			#--- iterate through tiers and extract info
			# Those are the difficult referring types:
			regex_ann_referring <- '(?s)<REF_ANNOTATION\\b([^>]*)>(.*?)</REF_ANNOTATION>'
			constraints_ann_referring <- c("Symbolic_Association",    "Symbolic_Subdivision")
			
			#These are the other types (there might be more), but this is not checked: 
			regex_ann_alignable <- '(?s)<ALIGNABLE_ANNOTATION\\b([^>]*)>(.*?)</ALIGNABLE_ANNOTATION>'
			constraints_ann_alignable <- c("Time_Subdivision",    "Included_In", "No_Constraint")
			
			#i <- 1
			#tiers[i,]
			#annotations.block[i]
			#i <- 3
			#cat(annotations.block[i])
			#View(tiers)
			for (i in 1:nrow(tiers)) {
				#get the values of the annotations, using different regular expressions
				
				if (tiers$constraint[i] %in% constraints_ann_referring) {
					myRegEx <- regex_ann_referring
					annotations.tier <- .eaf_annotations_read(annotations.block[i], myRegEx)
					#View(annotations.tier)
					if (nrow(annotations.tier)>0) {
						annotations.tier <- data.frame(cbind(         tier=tiers$tierName[i], 
														   type=tiers$tierType[i],
														   hierarchy=tiers$tier.hierarchy[i],
														   id=annotations.tier$id,
														   content=annotations.tier$content,
														   ts1=NA,
														   ts2=NA, 
														   annotation.ref=annotations.tier$annotation.ref,
														   annotation.previous=annotations.tier$annotation.previous),
													   stringsAsFactors=FALSE)
					}
				} else {
					myRegEx <- regex_ann_alignable
					annotations.tier <- .eaf_annotations_read(annotations.block[i], myRegEx)
					#View(annotations.tier)
					if (nrow(annotations.tier)>0) {
						annotations.tier <- data.frame(cbind(         tier=tiers$tierName[i], 
														   type=tiers$tierType[i],
														   hierarchy=tiers$tier.hierarchy[i],
														   id=annotations.tier$id,
														   content=annotations.tier$content,
														   ts1=annotations.tier$ts1,
														   ts2=annotations.tier$ts2,
														   annotation.ref=NA, 
														   annotation.previous=NA),
													   stringsAsFactors=FALSE)
					}
				}
				if (nrow(annotations.tier)>0) {
					if (nrow(annotations)>0) {
						annotations <- rbind(annotations, annotations.tier)
					} else {
						annotations <-  annotations.tier
					}
				}
			}
			#View(annotations)
			#View(annotations.tier)
			
			#there are no annotations
			if (nrow(annotations)==0) {
				
			} else {
				
				#===replace ts IDs by real numbers
				# remember the order of the annotations
				annotations$order <- 1:nrow(annotations)
				
				#ts1
				annotations <- merge(x = annotations, y = timeslots, by.x = "ts1", by.y="timeSlotID", all.x = TRUE)
				mycolnames <- colnames(annotations)
				mycolnames[length(mycolnames)] <- "startsec"
				colnames(annotations) <- mycolnames
				
				#ts2
				annotations <- merge(x = annotations, y = timeslots, by.x = "ts2", by.y="timeSlotID", all.x = TRUE)
				mycolnames <- colnames(annotations)
				mycolnames[length(mycolnames)] <- "endsec"
				colnames(annotations) <- mycolnames
				
				#restore order!
				annotations <- annotations[order(annotations$order),]
				#View(annotations)
				annotations.safe <- annotations
				
				#=== resolve referring annotations
				allrefids <- unique(annotations$annotation.ref)
				allrefids <- allrefids[!is.na(allrefids)]
				tiers.copy <- tiers[order(tiers$tier.hierarchy), ]
				all_tiers <- tiers.copy$tierName
				#all_tiers <- unique(annotations$tier[which(annotations$annotation.ref!="")]) 
				
				#=mark which are the first and the last annotations in a group
				annotations <- cbind(annotations, position=NA)
				if (nrow(annotations)==1) {
					annotations$position[1] <- 1 # "first"
				} else {
					annotations$position[!is.na(annotations$annotation.ref) & is.na(annotations$annotation.previous)] <- 1# "first"
				}
				
				firstannotations <- which(annotations$position=="1") #"first"
				for (i in firstannotations) {
					counter <- 1
					lastannotation <- NA
					#print ("..")
					#print(i)
					#take their id and search for the next
					search <- annotations$id[i]
					#do a long loop
					for (j in 1:10) {
						#print(j)
						#get the annotation that is referred to
						nextannotation <- which(annotations$annotation.previous==search)
						if (length(nextannotation)==0) {
							if (!is.na(lastannotation)) {
								#	annotations$position[lastannotation]<-"last"
							}
							break
						} else {
							annotations$annotation.previous[nextannotation]<-"found"
							counter <- counter+1
							annotations$position[nextannotation] <- counter
							search <- annotations$id[nextannotation]
							#remember the last annotation
							lastannotation <- nextannotation
						}
						
					}
				}
				#View(annotations)
				annotations.safe <- annotations
				
				#iterate through all tiers with referring annotations tiers
				i <- 2
				#all_tiers[i]
				j <- 1
				#allrefids[j]
				#order / sort by tiers, annotarion referred to and Position()
				annotations <- annotations[order(annotations$tier, annotations$annotation.ref, annotations$position),]
				#View(annotations)
				for (i in 1:length(all_tiers)) {
					for (j in 1:length(allrefids)) {
						#cat ("i",i, " j",j, "\n")
						#cat(all_tiers[i],"\n" )
						#cat(allrefids[j],"\n" )
						
						ids <- which(annotations$tier==all_tiers[i] & annotations$annotation.ref==allrefids[j])
						
						if (length(ids)==1) {
							#if there is only one referring annotation
							#--> simply take the time values of the annotation referred to
							ann.referred.to <- annotations[which(annotations$id==allrefids[j])[1], ]
							annotations[ids, ]$startsec <- ann.referred.to$startsec
							annotations[ids, ]$endsec <-   ann.referred.to$endsec
							annotations[ids, ]$ts1 <- "fromsuperordinated"
						} 
						if (length(ids)>1) {
							
							#-- first annotation in group
							#--> split up the time values 
							ann.referred.to <- annotations[which(annotations$id==allrefids[j])[1], ]
							minSec <- ann.referred.to$startsec
							maxSec <- ann.referred.to$endsec
							
							newTimes		<- seq(from=minSec, to=maxSec, length.out=length(ids)+1)
							newTimes.start	<- newTimes[1:length(newTimes)-1]
							newTimes.end	<- newTimes[2:length(newTimes)]
							
							annotations[ids, ]$startsec <- newTimes.start
							annotations[ids, ]$endsec <- newTimes.end
							annotations[ids, ]$ts1 <- "interpolated"
						}
					}
				}
				
				#restore order()
				annotations <- annotations[order(annotations$order),]
				#View(annotations)
				#View(tiers)
				
				#=== resolve empty time slots of annotations
				#run through all annotations
				i <- 4
				for (m in 1:nrow(tiers)) {
					if (nrow(annotations)>1) {
	
						for (i in 1:(nrow(annotations)-1)) {
							#print(i)
							#check if the end value is empty
							if (is.na(annotations$endsec[i])) {
								#if we are lucky, the following annotation has a start value and we are done
								if (!is.na(annotations$startsec[i+1])) {
									annotations$endsec[i] <- annotations$startsec[i+1]
								}
								
								#otherwise search for the next end value
								counter <- 0
								for (j in i:nrow(annotations)) {
									if (!is.na(annotations$endsec[j])) {
										break
									}
								}
								#the span that we need to calculate is this from: i startsec to j endsec
								#how many annotations are spanned:  j-i+1
								# we this need even one more timevalue for the sequence: j-i+2
								if (!is.na(annotations$startsec[i]) & !is.na(annotations$endsec[j])) {
									newTimes		<- seq(from=annotations$startsec[i], to=annotations$endsec[j], length.out=j-i+2)
									newTimes.start	<- newTimes[1:length(newTimes)-1]
									newTimes.end	<- newTimes[2:length(newTimes)]
									
									#assign new time values to annotations
									l <- 0
									for (k in i:j) {
										l <- l+1
										annotations$startsec[k] <- newTimes.start[l]
										annotations$endsec[k] <- newTimes.end[l]
										annotations[k, ]$ts1 <- "interpolated"
										annotations[k, ]$ts2 <- "interpolated"				
									}					
								}
							}
						}					

					}
					if (!any(is.na(c(annotations$startsec, annotations$endsec)))) {
						break
					}
				}
			}
		}
		#View(annotations)
		
		if (nrow(annotations)==0) {
			#empty ann is already set at the beginning
			ann <- data.frame()
		} else {
			annotationID <- c(1:nrow(annotations))
			ann <- data.frame(
				annotationID  			= as.integer(annotationID),
				
				tierName  				= annotations$tier,
				startsec  				= as.double(annotations$startsec),
				endsec  				= as.double(annotations$endsec),
				content  				= as.character(annotations$content),
				
				content.norm  			= as.character(""),
				char.orig.bytime.start  = rep(as.integer(NA),nrow(annotations)),
				char.orig.bytime.end 	= rep(as.integer(NA),nrow(annotations)),
				char.norm.bytime.start 	= rep(as.integer(NA),nrow(annotations)),
				char.norm.bytime.end 	= rep(as.integer(NA),nrow(annotations)),
				char.orig.bytier.start  = rep(as.integer(NA),nrow(annotations)),
				char.orig.bytier.end  	= rep(as.integer(NA),nrow(annotations)),
				char.norm.bytier.start  = rep(as.integer(NA),nrow(annotations)),
				char.norm.bytier.end  	= rep(as.integer(NA),nrow(annotations)),
				row.names 				= annotationID, 
				stringsAsFactors		= FALSE)
			rownames(ann) 	<- ann$annotationID
			
			#===set correct column format
			t@annotations$annotationID	<- as.integer(t@annotations$annotationID)
			t@annotations$startsec		<- as.double(t@annotations$startsec)
			t@annotations$endsec  		<- as.double(t@annotations$endsec)
			t@annotations$content  		<- as.character(t@annotations$content)
			
		}
		
		#===set transcript length
		t@length.sec <- 0
		
		#=== if it is not a completely empty transcript
		if (!nrow(ann)==0)  	{
			ann$content <- .replace_newlines(.strip_invalid_xml_chars(.xml_decode(ann$content)))

			#=== get rid of empty intervals
			if (options()$act.import.readEmptyIntervals==FALSE) 		{
				# counted for the history entry: a file written from this transcript no longer holds them
				annotations.empty.skipped <- sum(.is_empty_content(ann$content))
				ann <- ann[!.is_empty_content(ann$content),]
			}
			ann <- ann[is.na(ann["content"])==FALSE,]
			
			if (nrow(ann)>0) 		{
				#=== sort transcript by start times
				ann <- ann[order(ann$startsec, ann$tierName), ]
				
				#=== set endsec of points to startsec
				ann$endsec[is.na(ann$endsec)] <- ann$startsec[is.na(ann$endsec)]
				
				#=== set annotations.id again
				ann$annotationID <- c(1:nrow(ann))
				
				#=== set the new row names
				rownames(ann) <- ann$annotationID
				#View(ann)
			}
			#make transcript 1 sec longer than last annotation
			t@length.sec <- max( t@length.sec, as.double(annotations$startsec)+1, as.double(annotations$endsec)+1)
			
			#=== html conversion
			ann$tierName    <- .xml_decode(ann$tierName)
			
		}
		#=== html conversion
		tiers$tierName     	   <- .xml_decode(tiers$tierName)
	}
	
	# a time slot after the last annotation is the length of the recording (export_eaf() writes it)
	slot_end <- suppressWarnings(max(c(-Inf, timeslots$value), na.rm = TRUE))
	ann_end <- if (nrow(ann) > 0 && "endsec" %in% colnames(ann)) suppressWarnings(max(c(0, as.double(ann$endsec)), na.rm = TRUE)) else 0
	if (is.finite(slot_end) && slot_end > ann_end) t@length.sec <- slot_end
	
	#=== assign other values to object
	#annotations
	# a file with tiers and no annotation: the table keeps its columns (like
	# import_textgrid), or the transcript cannot be exported or compared again
	t@annotations 	<- if (ncol(ann)==0) .emptyAnnotations else ann

	#media
	t@media <- media_build(medialinks)
	
	#tiers: all are interval tiers 
	t@tiers <- act::helper_tiers_new_table(tierNames=tiers$tierName)
	
	t@file.state <- if (is.null(filePath)) list() else if (exists("read_result", inherits = FALSE) && length(read_result$state)) read_result$state else helper_file_state(filePath, hash = NULL)
	t@history <- list(
				   c(list(modification = "import_eaf", systime = Sys.time(), annotations.empty.skipped = as.integer(annotations.empty.skipped)), .history_file_info(filePath))
	             )

	return(t)
}

# Attributes are read by name: ELAN writes them in alphabetical order, other tools do not, and
# further ones (CVE_REF, EXT_REF, LANG_REF) may stand anywhere. A value written as one closed
# tag (<ANNOTATION_VALUE/>) is no text - it must not take the text of the next annotation.
.eaf_annotations_read <- function(block, regex) {
	tags <- stringr::str_match_all(block, regex)[[1]]
	value <- stringr::str_match(tags[, 3], '(?s)<ANNOTATION_VALUE>(.*?)</ANNOTATION_VALUE>')[, 2]
	value[is.na(value)] <- ""
	data.frame(id                  = .eaf_attribute(tags[, 2], "ANNOTATION_ID"),
			   content             = value,
			   ts1                 = .eaf_attribute(tags[, 2], "TIME_SLOT_REF1"),
			   ts2                 = .eaf_attribute(tags[, 2], "TIME_SLOT_REF2"),
			   annotation.ref      = .eaf_attribute(tags[, 2], "ANNOTATION_REF"),
			   annotation.previous = .eaf_attribute(tags[, 2], "PREVIOUS_ANNOTATION"),
			   stringsAsFactors    = FALSE)
}

# ELAN writes an absolute path as file:///Users/x/rec.mp4 (the path starts at the third slash),
# act as file:////Users/x/rec.mp4. With the scheme cut off as a whole, a file saved in ELAN came
# back as Users/x/rec.mp4 - a relative path that does not exist. A bare file name and a Windows
# drive (C:/...) stay as they are.
.eaf_media_path <- function(urls) {
	if (!length(urls)) return(urls)
	schemed <- stringr::str_detect(urls, "^file:///")
	paths <- stringr::str_remove(urls, "^file:///")
	absolute <- schemed & stringr::str_detect(paths, "/") & !stringr::str_detect(paths, "^(/|[A-Za-z]:)")
	paths[absolute] <- paste0("/", paths[absolute])
	paths
}

.eaf_attribute <- function(tags, name) {
	stringr::str_match(tags, paste0('(?:^|\\s)', name, '="([^"]*)"'))[, 2]
}

