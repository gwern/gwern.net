Annotations = {
	basePathname: "/metadata/annotation/",

	annotatedLinkFullClass: "link-annotated",
	annotatedLinkPartialClass: "link-annotated-partial"
};

Annotations = { ...Annotations,
    /***********/
    /*  General.
     */

	isAnnotatedLink: (link) => {
		return link.classList.containsAnyOf([ Annotations.annotatedLinkFullClass,  Annotations.annotatedLinkPartialClass ]);
	},

	isAnnotatedLinkFull: (link) => {
		return link.classList.contains(Annotations.annotatedLinkFullClass);
	},

	isAnnotatedLinkPartial: (link) => {
		return link.classList.contains(Annotations.annotatedLinkPartialClass);
	},

    allAnnotatedLinksInContainer: (container) => {
        return Array.from(container.querySelectorAll("a[class*='link-annotated']")).filter(link => Annotations.isAnnotatedLink(link));
    },

    /*  Returns the target identifier: the relative url (for local links),
    	or the full URL (for foreign links).

        Used for loading annotations, and caching reference data.
     */
	targetIdentifier: (target) => {
		return (target.hostname == location.hostname
			   ? (target.pathname.endsWith("/")
			   	  ? target.pathname + "index"
			   	  : target.pathname) + target.hash
			   : (target instanceof HTMLAnchorElement
			   	  ? target.getAttribute("href")
			   	  : target.href));
	},

	shouldLocalizeContentFromLink: (link) => {
		return false;
	},

	/***********/
	/*	Caching.
	 */

	//	Convenience method.
	cachedResponseForLink: (link) => {
		return (Annotations.cachedReferenceDataForLink(link)?.response ?? null);
	},

	loadingFailedString: "LOADING_FAILED",

    /*  Storage for retrieved and cached annotations.
     */
    cachedReferenceData: { },

	referenceDataCacheKeyForLink: (link) => {
		return Annotations.targetIdentifier(link);
	},

	cachedReferenceDataForLink: (link) => {
		return Annotations.cachedReferenceData[Annotations.referenceDataCacheKeyForLink(link)];
	},

	cacheReferenceDataForLink: (referenceData, link) => {
		Annotations.cachedReferenceData[Annotations.referenceDataCacheKeyForLink(link)] = referenceData;
	},

    /*  Returns true iff cached reference data exists for the given link.
     */
    //	Called by: Extracts.setUpAnnotationLoadEventsWithin (extracts-annotations.js)
    cachedDataExists: (link) => {
    	let referenceData = Annotations.cachedReferenceDataForLink(link);
		return (   referenceData != null
				&& referenceData != Annotations.loadingFailedString);
    },

    /*  Returns cached annotation reference data for a given link, or else
    	either “LOADING_FAILED” (if loading the annotation was attempted but
    	failed) or null (if the annotation has not been loaded).
     */
    referenceDataForLink: (link) => {
    	return Annotations.cachedReferenceDataForLink(link);
    },

	/***********/
	/*	Loading.
	 */

	/*	Returns the URL of the annotation resource for the given link.
	 */
	//	Called by: Annotations.load
	//	Called by: Annotations.cachedAPIResponseForLink
	//	Called by: Annotations.cacheAPIResponseForLink
	sourceURLForLink: (link) => {
		return URLFromString(  Annotations.basePathname
							 + fixedEncodeURIComponent(fixedEncodeURIComponent(Annotations.targetIdentifier(link)))
							 + ".json");
	},

	waitForDataLoad: (link, loadHandler = null, loadFailHandler = null) => {
		let referenceData = Annotations.referenceDataForLink(link);
		if (referenceData != null) {
			if (referenceData == Annotations.loadingFailedString) {
				if (loadFailHandler)
					loadFailHandler(link);
			} else {
				if (loadHandler)
					loadHandler(link);
			}

			return;
		}

		let didLoadHandler = (info) => {
            if (loadHandler)
            	loadHandler(link);

			GW.notificationCenter.removeHandlerForEvent("Annotations.annotationLoadDidFail", loadDidFailHandler);
        };
        let loadDidFailHandler = (info) => {
            if (loadFailHandler)
            	loadFailHandler(link);

			GW.notificationCenter.removeHandlerForEvent("Annotations.annotationDidLoad", didLoadHandler);
        };
		let options = {
        	once: true,
        	condition: (info) => info.link == link
        };

        GW.notificationCenter.addHandlerForEvent("Annotations.annotationDidLoad", didLoadHandler, options);
        GW.notificationCenter.addHandlerForEvent("Annotations.annotationLoadDidFail", loadDidFailHandler, options);
	},

    /*  Load and process the annotation for the given link.
     */
    //	Called by: Extracts.setUpAnnotationLoadEventsWithin (extracts-annotations.js)
    load: (link, loadHandler = null, loadFailHandler = null) => {
        GWLog("Annotations.load", "annotations.js", 2);

		//	Get URL of the annotation resource.
        let sourceURL = Annotations.sourceURLForLink(link);

		//	Retrieve, parse, process, and cache the annotation data.
		doAjax({
			location: sourceURL.href,
			responseType: "json",
			onSuccess: (event) => {
				/*	Construct and cache a reference data object, then fire the
					appropriate event.
				 */
				Annotations.cacheReferenceDataForLink(Annotations.referenceDataFromParsedAPIResponse(event.target.response, link), link);

				GW.notificationCenter.fireEvent("Annotations.annotationDidLoad", {
					link: link
				});
			},
			onFailure: (event) => {
				Annotations.cacheReferenceDataForLink(Annotations.loadingFailedString, link);

				GW.notificationCenter.fireEvent("Annotations.annotationLoadDidFail", { link: link });

				//	Send request to record failure in server logs.
				GWServerLogError(sourceURL.href + `--${event.target.status}`, "missing annotation");
			}
		});

		//	Call any provided handlers, if/when appropriate.
		if (loadHandler || loadFailHandler)
			Annotations.waitForDataLoad(link, loadHandler, loadFailHandler);
    },

	//	Called by: Annotations.load
	referenceDataFromParsedAPIResponse: (response, link) => {
		//	Title link text content.
		let title = response["title"];

		//	Title link href.
		//	On mobile, use mobile-specific link href, if provided.
		let titleLinkHref = (   response["data"]["href-mobile"]
							 && GW.isMobile())
							? response["data"]["href-mobile"]
							: response["href"];

		//	Title link class.
		let titleLinkClass = response["class"];

		//	Title link data attributes.
		let titleLinkDataAttributes = [ ];
		for (let [ attrName, attrValue ] of Object.entries(response["data"]))
			titleLinkDataAttributes.push(`data-${attrName}="${attrValue}"`);

		/*	Import link icon data attributes from the annotated link itself
			(but do not replace ones already specified by the annotation
			 title-link).
		 */
		for (let [ attrName, attrValue ] of Object.entries(link.dataset))
			if (   attrName.startsWith("linkIcon")
				&& response["data"][attrName] == null)
				titleLinkDataAttributes.push(`data-${attrName}="${attrValue}"`);

		//	Stringify data attributes.
		titleLinkDataAttributes = (titleLinkDataAttributes.length > 0
								   ? titleLinkDataAttributes.join(" ")
								   : null);

		//	Helper function to wrap field values in classed data-field <span>s.
		function wrapDataField(dataFieldHTML, dataFieldClass = "") {
			return (dataFieldHTML == null
					? null
					: `<span class="data-field ${dataFieldClass}">${dataFieldHTML}</span>`);
		}

		//  Author list.
		let authorHTML = wrapDataField(response["author"], "author");

		//  Date.
		let dateHTML = wrapDataField(response["date"], "date");

		//	Link tags.
		let tagsHTML = wrapDataField(response["tags"], "link-tags");

		//	The backlinks link (if exists).
		let backlinksHTML = wrapDataField(response["backlinks"], "aux-links backlinks");

		//	The similar-links link (if exists).
		let similarsHTML = wrapDataField(response["similars"], "aux-links similars");

		//	The link-link-bibliography link (if exists).
		let linkbibHTML = wrapDataField(response["link-bibliography"], "aux-links link-bibliography");

		//	File size.
		let filesizeHTML = wrapDataField(response["fileSize"], "file-size");

		//	All the aux-links (file size, tags, backlinks, similars, link link-bib).
		let auxLinksFieldSeparatorHTML = `<span class="separator">; </span>`;
		let auxLinksHTML = ([ backlinksHTML, similarsHTML, linkbibHTML ].nonnull().join(auxLinksFieldSeparatorHTML) || null);
		if (auxLinksHTML || tagsHTML || filesizeHTML)
			auxLinksHTML = `<span class="aux-links-field-container"> (${([ filesizeHTML, tagsHTML, auxLinksHTML ].nonnull().join(auxLinksFieldSeparatorHTML) || null)})</span>`;

		//  Combined author, date, & aux-links.
		let authorDateAuxLinksHTML = ([ authorHTML, dateHTML, auxLinksHTML ].nonnull().join("") || null);

		//	Abstract (if exists).
		let abstractHTML = response["abstract"];
		let thumbnailFigureHTML = null;
		if (abstractHTML) {
			let abstractDocument = newDocument(abstractHTML);

			//	Request the page image thumbnail, to cache it.
			let pageImage = abstractDocument.querySelector(".page-thumbnail");
			if (   pageImage != null
				&& Images.isSVG(pageImage) == false)
				doAjax({ location: Images.thumbnailURLForImage(pageImage) });

			//	Request image inversion judgments from invertOrNot.
			requestImageInversionJudgmentsForImagesInContainer(abstractDocument);

			//	Request image outlining judgments from outlineOrNot.
			requestImageOutliningJudgmentsForImagesInContainer(abstractDocument);

			//	Post-process abstract.
			Annotations.postProcessAnnotationAbstract(abstractDocument, link);

			//	Retrieve thumbnail HTML (if set).
			thumbnailFigureHTML = abstractDocument.thumbnailFigureHTML;

			//	Get updated HTML.
			abstractHTML = abstractDocument.innerHTML;
		}

		//	File includes (if any).
		let fileIncludesHTML = response["fileIncludes"];
		if (fileIncludesHTML) {
			let fileIncludesDocument = newDocument(fileIncludesHTML);

			/*	Remove any file embed links that lack a valid content
				type (e.g., foreign-site links that have not been
				whitelisted for embedding).
			 */
			Transclude.allIncludeLinksInContainer(fileIncludesDocument).forEach(includeLink => {
				if (Content.contentTypeForLink(includeLink) == null)
					includeLink.remove();
			});

			/*	Set special template for file includes of content transforms.
			 */
			Transclude.allIncludeLinksInContainer(fileIncludesDocument).forEach(includeLink => {
				if (   Content.isContentTransformLink(includeLink)
					&& includeLink.dataset.includeTemplate == null)
					includeLink.dataset.includeTemplate = "$annotationFileIncludeTemplate";
			});

			/*	Do not include the file includes section if no valid
				include-links remain.
			 */
			fileIncludesHTML = isNodeEmpty(fileIncludesDocument)
							   ? null
							   : fileIncludesDocument.innerHTML;
		}

		return {
			response: response,
			content: {
				title:                    title,
				titleLinkHref:            titleLinkHref,
				titleLinkClass:           titleLinkClass,
				titleLinkDataAttributes:  titleLinkDataAttributes,
				author:                   authorHTML,
				date:                     dateHTML,
				auxLinks:                 auxLinksHTML,
				authorDateAuxLinks:       authorDateAuxLinksHTML,
				abstract:                 abstractHTML,
				thumbnailFigure:          thumbnailFigureHTML,
				fileIncludes:             fileIncludesHTML,
			},
			template:                     "annotation-blockquote-inside",
			popFrameTemplate:             "annotation-blockquote-not",
			popFrameTitle:                title.trimQuotes(),
			popFrameTitleLinkHref:        titleLinkHref
		};
	},

	/*  Post-process an already-constructed local annotation
		(do HTML cleanup, etc.).
	 */
	postProcessAnnotationAbstract: (abstractDocument, link = null) => {
		//	Unwrap extraneous <div>s, if present.
		if (   abstractDocument.firstElementChild == abstractDocument.lastElementChild
			&& abstractDocument.firstElementChild.tagName == "DIV"
			&& abstractDocument.firstElementChild.className == "")
			unwrap(abstractDocument.firstElementChild);

		//	If there’s a “See Also” section, rectify its classes.
		let seeAlsoList = abstractDocument.querySelector(_π(".see-also-append", " ", [ "ul", "ol" ]).join(", "));
		if (seeAlsoList) {
			seeAlsoList.classList.add("aux-links-list", "see-also-list");

			let listLabel = previousBlockOf(seeAlsoList, { notBlockElements: [ ".columns" ] });
			if (listLabel)
				listLabel.classList.add("aux-links-list-label", "see-also-list-label");
		}

		//	Prevent erroneous collapse class and superfluous iceberg indicator.
		abstractDocument.querySelectorAll(".aux-links-append.collapse").forEach(auxLinksAppendCollapse => {
			auxLinksAppendCollapse.classList.add("bare-content-not", "iceberg-not");
		});

		//	Unwrap more extraneous <div>s, if present.
		let pageDescriptionClass = "page-description-annotation";
		let pageDescription = abstractDocument.querySelector(`div.${pageDescriptionClass}`);
		if (pageDescription)
			pageDescription = unwrap(pageDescription, { moveClasses: [ pageDescriptionClass ] });

		//	Page thumbnail.
		let pageThumbnail = abstractDocument.querySelector("img.page-thumbnail");
		if (pageThumbnail) {
			//	Replace full-size page image with thumbnail.
			Images.thumbnailifyImage(pageThumbnail);

			//	Make page image thumbnail load eagerly instead of lazily.
			pageThumbnail.loading = "eager";
			pageThumbnail.decoding = "sync";

			/*	On sufficiently wide viewports, pull out thumbnail figure
				for proper floating.
			 */
			let pageThumbnailFigure = pageThumbnail.closest("figure");
			if (GW.mediaQueries.mobileWidth.matches == false) {
				abstractDocument.thumbnailFigureHTML = pageThumbnailFigure.outerHTML;
				pageThumbnailFigure.remove();
			} else if (pageDescription) {
				abstractDocument.insertBefore(pageThumbnailFigure, pageDescription.last.nextElementSibling);
			}
		}
	},
};

//	Fire load event.
GW.notificationCenter.fireEvent("Annotations.didLoad");
