/* Miscellaneous utility functions. */
/* author: Said Achmiz */
/* license: MIT */

/****************************************************************/
/*	Generates integer from a uniform distribution over [1, size].
 */
function rollDie(size) {
	return Math.floor(Math.random() * size + 1);
}

/**************************************************************************/
/*	Returns array, of given size, of consecutive integers, with given start
	value.
 */
function range(start, size) {
	return [...Array(size).keys()].map(i => i + start);
}

/*********************************************************/
/*  Returns val, or min if val < min, or max if val > max.
    (In other words, clamps val to [min,max].)
 */
function valMinMax(val, min, max) {
    return Math.max(Math.min(val, max), min);
}

/*************************/
/*	Real modulo operation.
	(See https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Operators/Remainder )
 */
function modulo(n, d) {
	return (((n % d) + d) % d);
}

/**************************************************************************/
/*	Returns true if an iterable object has no enumerable string properties.
 */
function isIterableEmpty(x) {
	for (k in x)
		return false;

	return true;
}

/***********************************************************/
/*  The first item of the array (or null if array is empty).
 */
Object.defineProperty(Array.prototype, "first", {
    get() {
        if (this.length == 0)
            return null;

        return this[0];
    }
});

/**********************************************************/
/*  The last item of the array (or null if array is empty).
 */
Object.defineProperty(Array.prototype, "last", {
    get() {
        if (this.length == 0)
            return null;

        return this[(this.length - 1)];
    }
});

/********************************/
/*  Remove given item from array.
 */
Array.prototype.remove = function (item) {
    let index = this.indexOf(item);
    if (index !== -1)
        this.splice(index, 1);
};

/***************************************************************************/
/*  Remove from array the first item that passes the provided test function.
    The test function should take an array item and return true/false.
    */
Array.prototype.removeIf = function (test) {
    let index = this.findIndex(test);
    if (index !== -1)
        this.splice(index, 1);
};

/******************************************************************************/
/*  Insert the given item into the array just before the first item that passes
    the provided test function. If no item passes the test function, append the
    item to the end of the array.
 */
Array.prototype.insertBefore = function (item, test) {
    let index = this.findIndex(test);
    if (index === -1) {
        this.push(item);
    } else {
        this.splice(index, 0, item);
    }
};

/*********************************************************/
/*	Polyfill for findLastIndex, for older browser versions
	(Firefox 103 and lower, Chrome 96 and lower).
	https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Array/findLastIndex
    NOTE: `findLastIndex` still has, as of 2025-10-27, <95% native support: <https://caniuse.com/?search=findLastIndex> and this polyfill cannot be removed.
	NOTE: Does not support the `thisArg` parameter.
 */
if (Array.prototype.findLastIndex === undefined) {
	Array.prototype.findLastIndex = function (test) {
		for (let i = this.length - 1; i >= 0; i--) {
			if (test(this[i], i, this))
				return i;
		}
		return -1;
	};
}

/************************************************************/
/*	Returns copy of the array, with duplicate values removed.
 */
Array.prototype.unique = function () {
	return this.filter((value, index, array) => array.indexOf(value) == index);
};

/*******************************************************/
/*	Returns copy of the array, with null values removed.
 */
Array.prototype.nonnull = function () {
	return this.filter(value => value);
};

/*********************************************/
/*	Returns the string with words capitalized.
 */
String.prototype.capitalizeWords = function () {
	return this.replace(/\b\w/g, l => l.toUpperCase());
};

/********************************************************/
/*  Returns the string trimmed of opening/closing quotes.
 */
String.prototype.trimQuotes = function () {
    return this.replace(/^["'“‘]?(.+?)["'”’]?$/, '$1');
};

/********************************************************************/
/*  Returns true if the string begins with any of the given prefixes.
 */
String.prototype.startsWithAnyOf = function (prefixes) {
    for (let prefix of prefixes)
        if (this.startsWith(prefix))
            return true;
    return false;
};

/******************************************************************/
/*  Returns true if the string ends with any of the given suffixes.
 */
String.prototype.endsWithAnyOf = function (suffixes) {
    for (let suffix of suffixes)
        if (this.endsWith(suffix))
            return true;
    return false;
};

/*******************************************************************/
/*  Returns true if the string includes any of the given substrings.
 */
String.prototype.includesAnyOf = function (substrings) {
    for (let substring of substrings)
        if (this.includes(substring))
            return true
    return false;
};

/*****************************************/
/*	Returns numeric hash code of a string.

	https://stackoverflow.com/questions/7616461/generate-a-hash-from-string-in-javascript
 */
String.prototype.hashCode = function () {
	return (this.split('').reduce((prevHash, currVal) => {
		return (((prevHash << 5) - prevHash) + currVal.charCodeAt(0))|0;
	}, 0) + 2147483648);
};

/**************************************************/
/*	Returns camelCase version of kebab-case string.
 */
String.prototype.kebabCaseToCamelCase = function () {
	return this.replace(/([a-z])-([a-z])/g, (match, p1, p2) => (p1 + p2.toUpperCase()));
};

/**************************************************/
/*	Returns kebab-case version of camelCase string.
 */
String.prototype.camelCaseToKebabCase = function () {
	return this.replace(/([a-z])([A-Z])/g, "$1-$2").toLowerCase()
};

/***************************************************************************/
/*	Returns the value of the search param with the given key for a the given
	URL object.
 */
URL.prototype.getQueryVariable = function (key) {
	return this.searchParams.get(key);
};

/**************************************************************************/
/*	Set a URL search parameter with the given key to the given value on the
	given URL object.
 */
URL.prototype.setQueryVariable = function (key, value) {
	let query = new URLSearchParams(this.search);
	query.set(key, value);
	this.search = query.toString();
};

/******************************************************************************/
/*	Delete a URL search parameter with the given key from the given URL object.
 */
URL.prototype.deleteQueryVariable = function (key) {
	let query = new URLSearchParams(this.search);
	query.delete(key);
	this.search = query.toString();
};

/************************************************************************/
/*	Return array of path segments for the given URL.
	(See https://developer.mozilla.org/en-US/docs/Web/API/URL/pathname .)
 */
Object.defineProperty(URL.prototype, "pathSegments", {
    get() {
        return this.pathname.slice(1).split("/").map(seg => "/" + seg);
    }
});

/*****************************************************************************/
/*	Returns a URL constructed from either a fully qualified URL string,
	or an absolute local URL (pathname starting at root), or a relative URL
	(pathname component replacing part of current URL after last slash), or
	a hash (URL fragment) only.

	(The existing URL() constructor only handles fully qualified URL strings.)

	The optional baseURL argument allows for qualifying non-fully-qualified
	URL strings relative to a base URL other than the current page location.
 */
function URLFromString(urlString, baseURL = location) {
	if (   urlString.startsWith("http://")
		|| urlString.startsWith("https://"))
		return new URL(urlString);

	if (urlString.startsWith("#"))
		return new URL(baseURL.origin + baseURL.pathname + urlString);

	return (urlString.startsWith("/")
			? new URL(baseURL.origin + urlString)
			: new URL(baseURL.href.replace(/[^\/]*$/, urlString)));
}

/****************************************************************************/
/*	Returns a modified URL constructed from the given URL or URL string, with
	the specified modifications in key-value form.
 */
function modifiedURL(url, mods) {
	let modURL = typeof url == "string"
				 ? URLFromString(url)
				 : URLFromString(url.href);
	for (let [ key, value ] of Object.entries(mods))
		modURL[key] = value;
	return modURL;
}

/***************************************************************************/
/*	Returns the value of the search param with the given key for a the given
	HTMLAnchorElement object.
 */
HTMLAnchorElement.prototype.getQueryVariable = function (key) {
	let url = URLFromString(this.href);
	return url.searchParams.get(key);
};

/**************************************************************************/
/*	Set a URL search parameter with the given key to the given value on the
	given HTMLAnchorElement.
 */
HTMLAnchorElement.prototype.setQueryVariable = function (key, value) {
	let url = URLFromString(this.href);
	url.setQueryVariable(key, value);
	this.search = url.search;
};

/******************************************************************/
/*	Delete a URL search parameter with the given key from the given
	HTMLAnchorElement.
 */
HTMLAnchorElement.prototype.deleteQueryVariable = function (key) {
	let url = URLFromString(this.href);
	url.deleteQueryVariable(key);
	this.search = url.search;
};

/****************************************************************************/
/*  Add an event listener to a button (or other clickable element), attaching
    it to both ‘click’ and ‘keyup’ events (for use with keyboard navigation).

	Available option fields:

	includeMouseDown (boolean)
		Also attach the listener to the ‘mousedown’ event, making the element
		activate on mouse down (rather than only mouse up, as normal).
 */
Element.prototype.addActivateEvent = function(fn, options) {
	options = Object.assign({
		includeMouseDown: false
	}, options);

    let ael = this.activateEventListener = (event) => {
        if (   event.button === 0
            || event.key    === ' ')
            fn(event);
    };
    this.addEventListener("click", ael);
    this.addEventListener("keyup", ael);
    if (options.includeMouseDown)
        this.addEventListener("mousedown", ael);
};

/******************************************************************************/
/*	Removes event listener from a clickable element, automatically detaching it
	from all relevant event types.
 */
Element.prototype.removeActivateEvent = function() {
	let ael = this.activateEventListener;
	this.removeEventListener("mousedown", ael);
	this.removeEventListener("click", ael);
	this.removeEventListener("keyup", ael);
}

/***************************************************************************/
/*  Swap classes on the given element.
    First argument is an array with two string elements (the classes).
    Second argument is 0 or 1 (index of class to add; the other is removed).
 */
Element.prototype.swapClasses = function (classes, whichToAdd) {
    this.classList.remove(classes[1 - whichToAdd]);
    this.classList.add(classes[whichToAdd]);
};

/***********************************************************************/
/*  Trims opening/closing quotes from the element’s contents (preserving
	internal HTML structure).

	Returns the now-modified element.
 */
Element.prototype.trimQuotes = function () {
	let [ first, last ] = [ this.firstTextNode, this.lastTextNode ];
	if (   /^['"‘“]/.test(first.textContent) == true
		&& /['"’”]$/.test(last.textContent)  == true) {
		first.textContent = first.textContent.slice(1);
		last.textContent = last.textContent.slice(0, -1);
	}
	return this;
};

/****************************************************************************/
/*	All text nodes of a node. If the node is itself a text node, return value
	is an array with just the node itself. If the node contains other nodes,
	return value is a possibly-empty array of all text nodes contained within
	the node (in document order).
 */
Object.defineProperty(Node.prototype, "textNodes", {
	get() {
		if (this.nodeType == Node.TEXT_NODE)
			return [ this ];

		if (this.childNodes.length == 0)
			return [ ];

		return Array.from(this.childNodes).flatMap(node => node.textNodes);
	}
});

/******************************************************************************/
/*  The first text node of a node or element (or null if an element contains no
    text nodes).
 */
Object.defineProperty(Node.prototype, "firstTextNode", {
    get() {
        if (this.nodeType == Node.TEXT_NODE)
            return this;

        if (this.childNodes.length == 0)
            return null;

        for (let i = 0; i < this.childNodes.length; i++) {
            let firstTextNodeWithinChildNode = this.childNodes[i].firstTextNode;
            if (firstTextNodeWithinChildNode)
                return firstTextNodeWithinChildNode;
        }

        return null;
    }
});

/******************************************************************************/
/*  The last text node of a node or element (or null if an element contains no
    text nodes).
 */
Object.defineProperty(Node.prototype, "lastTextNode", {
    get() {
        if (this.nodeType == Node.TEXT_NODE)
            return this;

        if (this.childNodes.length == 0)
            return null;

        for (let i = this.childNodes.length - 1; i >= 0; i--) {
            let lastTextNodeWithinChildNode = this.childNodes[i].lastTextNode;
            if (lastTextNodeWithinChildNode)
                return lastTextNodeWithinChildNode;
        }

        return null;
    }
});

/**************************************************************************/
/*  Returns true if the list contains any of the tokens in the given array.
 */
DOMTokenList.prototype.containsAnyOf = function (tokens) {
    for (let token of tokens)
        if (this.contains(token) == true)
            return true;
    return false;
};

/**************************************************************************/
/*  Returns true if the list contains all of the tokens in the given array.
 */
DOMTokenList.prototype.containsAllOf = function (tokens) {
    for (let token of tokens)
        if (this.contains(token) == false)
            return false;
    return true;
};

/**************************************************/
/*	The obvious equivalent of Element’s .innerHTML.
 */
Object.defineProperty(Document.prototype, "innerHTML", {
    get() {
        return Array.from(this.childNodes).map(node => {
        	switch (node.nodeType) {
			case Node.ELEMENT_NODE:
				return node.outerHTML;
			case Node.COMMENT_NODE:
				return `<!--${node.nodeValue}-->`;
			default:
				return node.nodeValue;
        	}
        }).join("");
    }
});

/**************************************************/
/*	The obvious equivalent of Element’s .innerHTML.
 */
Object.defineProperty(DocumentFragment.prototype, "innerHTML", {
    get() {
        return Array.from(this.childNodes).map(node => {
        	switch (node.nodeType) {
			case Node.ELEMENT_NODE:
				return node.outerHTML;
			case Node.COMMENT_NODE:
				return `<!--${node.nodeValue}-->`;
			default:
				return node.nodeValue;
        	}
        }).join("");
    }
});

/**************************/
/*  Selects the given node.
 */
Selection.prototype.selectNode = function (node) {
	let range = new Range();
	range.selectNode(node);
	this.removeAllRanges();
	this.addRange(range);
};

/*************************************************************/
/*	Polyfill for crypto.randomUUID, for older browser versions
	(Mainly Safari < 15.4)
	https://developer.mozilla.org/en-US/docs/Web/API/Crypto/randomUUID
    NOTE: `crypto.randomUUID` has, as of 2025-10-27, <95% native support and this polyfill cannot be removed: <https://caniuse.com/?search=crypto.randomUUID>
 */
if (crypto.randomUUID === undefined) {
	crypto.randomUUID = function () {
		return "10000000-1000-4000-8000-100000000000".replace(/[018]/g, c =>
			(c ^ crypto.getRandomValues(new Uint8Array(1))[0] & 15 >> c / 4).toString(16)
		);
	};
}

/***************************************************************/
/*	Create and return a new text node with the specified string.
 */
function newTextNode(text) {
	return document.createTextNode(text);
}

/*******************************************************************************/
/*  Create and return a new element with the specified tag name, attributes, and
    object properties.
 */
function newElement(tagName, attributes, properties) {
	attributes = Object.assign({ }, attributes);
	properties = Object.assign({ }, properties);

    let element = document.createElement(tagName);
    for (let [ attrName, attrValue ] of Object.entries(attributes))
		element.setAttribute(attrName, attrValue);
    for (let [ propName, propValue ] of Object.entries(properties))
		element[propName] = propValue;
    return element;
}

/*******************************************************************************/
/*  Create and return a DocumentFragment containing the given content.

    The content can be any of the following (yielding the listed return value):

    null
        an empty DocumentFragment

    a DocumentFragment
        a DocumentFragment containing the given DocumentFragment’s child nodes

    a string
        a DocumentFragment containing the HTML content that results from parsing
        the string

    a Node
        a DocumentFragment containing the node

    a NodeList
        a DocumentFragment containing the nodes
 */
function newDocument(content) {
    let docFrag = new DocumentFragment();

    if (content == null)
        return docFrag;

    if (content instanceof DocumentFragment) {
        content = content.childNodes;
    } else if (typeof content == "string") {
        let wrapper = newElement("DIV");
        wrapper.innerHTML = content;
        content = wrapper.childNodes;
    }

    if (content instanceof Node) {
        docFrag.append(document.importNode(content, true));
    } else if (   content instanceof NodeList
    		   || content instanceof Array) {
        docFrag.append(...(Array.from(content).map(node => document.importNode(node, true))));
    }

    return docFrag;
}

/************************************************************************/
/*	Creates element from HTML string. Returns null if given HTML does not
	define one, and only one, element.
 */
function elementFromHTML(elementHTML) {
	let doc = newDocument(elementHTML);
	if (doc.children.length != 1)
		return null;
	return doc.firstElementChild;
}

/***********************************************************************/
/*	Copy any of the given CSS classes that the source has to the target.
	(If no classes are specified, then copy all classes the source has.)
 */
function copyClasses(source, target, classes) {
	if (classes) {
		classes.forEach(cssClass => {
			if (source.classList.contains(cssClass))
				target.classList.add(cssClass);
		});
	} else {
        target.classList.add(...(source.classList));
	}
}

/**************************************************************************/
/*	Remove any of the given CSS classes that the element has.
	(If no classes are specified, then remove all classes the element has.)
 */
function removeClasses(element, classes) {
	if (classes) {
		element.classList.remove(...classes);
		if (element.className == "")
			element.removeAttribute("class");
	} else {
        element.removeAttribute("class");
	}
}

/***************************************************************************/
/*	Transfer any of the given CSS classes that the source has to the target.
	(If no classes are specified, then transfer all classes the source has.)
 */
function transferClasses(source, target, classes) {
	copyClasses(source, target, classes);
	removeClasses(source, classes);
}

/**********************************************************************/
/*	Copy any of the given attributes that the source has to the target.
 */
function copyAttributes(source, target, attributes) {
	attributes.forEach(attribute => {
		if (source.hasAttribute(attribute))
			target.setAttribute(attribute, source.getAttribute(attribute));
	});
}

/****************************************/
/*  Wrap an element in a wrapper element.

	The value of the `wrapperSpec` argument should be in the form "tagName" or
	"tagName.class-name-1.class-name-2" (etc.) or ".class-name-1.class-name-2"
	(in which case the tag name will default to "div").

	(Example: "span.foo-bar.baz-quux", which makes the wrapper
	 `<span class="foo-bar baz-quux"></span>`.)

	Available option fields:

	useExistingWrapper (boolean)
		If the value of `useExistingWrapper` is `true`, then, if the given
		element is already the only element child of an element with the same
		tag name as the specified wrapper, then do not inject any additional
		wrapper. If wrapper classes are specified, apply them to this existing
		wrapper.

	moveClasses (boolean|Array)
		If the value of `moveClasses` is `true`, then all classes are moved
		(not copied!) from the given element to the wrapper. If, instead, the
		value of `moveClasses` is an array, then all classes which are in the
		array are moved (not copied!) from the given element to the wrapper.
 */
function wrapElement(element, wrapperSpec = "", options) {
	options = Object.assign({
		useExistingWrapper: false,
		moveClasses: false
	}, options);

	let [ wrapperTagName, ...wrapperClasses ] = wrapperSpec.split(".");

	//	Default wrapper tag to <div>; capitalize tag name.
	wrapperTagName = (wrapperTagName == "" ? "div" : wrapperTagName).toUpperCase();

    if (   options.useExistingWrapper
        && element.parentElement?.tagName == wrapperTagName
        && isOnlyChild(element)) {
        if (wrapperClasses.length > 0)
            element.parentElement.classList.add(...wrapperClasses);
    } else {
        let wrapper = newElement(wrapperTagName);
        if (wrapperClasses.length > 0)
            wrapper.classList.add(...wrapperClasses);
        element.parentNode.insertBefore(wrapper, element);
        wrapper.appendChild(element);
    }

    if (options.moveClasses === true) {
    	transferClasses(element, element.parentElement);
    } else if (options.moveClasses instanceof Array) {
        transferClasses(element, element.parentElement, options.moveClasses);
    }

	return element.parentElement;
}

/****************************************************************************/
/*  Wrap all elements specified by the given selector.

	See the wrapElement() function for details on the `wrapperSpec` and
	`options` arguments.

	NOTE: The `wrapperSpec` argument may be a wrap function, in which case all
	option fields that pertain to the wrapElement() function are ignored (as
	that function is not called in such a case).

	Available option fields:

	root (Element|Document|DocumentFragment)
		Look for the given selector within the subtree of this node.
 */
function wrapAll(selector, wrapperSpec, options) {
	options = Object.assign({
		root: document
	}, options);

    let wrapperFunction = typeof wrapperSpec == "function"
    					  ? wrapperSpec
    					  : (element) => { wrapElement(element, wrapperSpec, options); };

    options.root.querySelectorAll(selector).forEach(wrapperFunction);
}

/**************************************************************************/
/*  Replace an element with its contents. Returns array of unwrapped nodes.

	Available option fields:

	moveID (boolean)
		If the value of this option field is `true`, and the wrapper has only a
		single child element, then that element is assigned the `id` attribute
		of the wrapper (if any).

	moveClasses (boolean|Array)
		If the value of this option field is `true`, then all classes are moved
		from the wrapper to each unwrapped child element. If, instead, the value
		of this option field is an array, then all classes which are in the
		array are moved from the wrapper to each element child.

	moveAttributes (Array)
		Like the `moveClasses` option, but *only* takes an array, not a boolean.

	preserveBlockSpacing (boolean)
		If the value of this option field is `true`, then the value of the
		`--bsm` CSS property of the wrapper (if any) is assigned to the first
		child element of the wrapper.
 */
function unwrap(wrapper, options) {
	options = Object.assign({
		moveID: false,
		moveClasses: false,
		moveAttributes: null,
		preserveBlockSpacing: false
	}, options);

	if (wrapper == null)
		return;

    if (wrapper.parentNode == null)
        return;

	let nodes = Array.from(wrapper.childNodes);

	//	Move ID, if specified.
	if (   options.moveID
		&& wrapper.id > ""
		&& wrapper.children.length == 1) {
		wrapper.firstElementChild.id = wrapper.id;
	}

	//	Preserve block spacing, if specified.
	if (   options.preserveBlockSpacing
		&& wrapper.children.length > 0) {
		let bsm = wrapper.style.getPropertyValue("--bsm");
		if (bsm > "")
			wrapper.firstElementChild.setProperty("--bsm", bsm);
	}

    while (wrapper.childNodes.length > 0) {
		let child = wrapper.firstChild;

        wrapper.parentNode.insertBefore(child, wrapper);

		if (!(child instanceof Element))
			continue;

		//	Move classes, if specified.
		if (options.moveClasses === true) {
			copyClasses(wrapper, child);
		} else if (options.moveClasses instanceof Array) {
			copyClasses(wrapper, child, options.moveClasses);
		}

		//	Move attributes, if specified.
		if (options.moveAttributes instanceof Array)
			copyAttributes(wrapper, child, options.moveAttributes);
    }

    wrapper.remove();

	return nodes;
}

/******************************************************************************/
/*  Wrap element’s contents, then unwrap the element itself and return wrapper.
 */
function rewrapContents(...args) {
	let wrapper = wrapElement(...args);
	unwrap(args[0]);
	return wrapper;
}

/*************************************************************************/
/*  Unwrap all elements specified by the given selector.

	Available option fields:

	root (Element|Document|DocumentFragment)
		Look for the given selector within the subtree of this node.

	(NOTE: All options used by unwrap() are also supported.)
 */
function unwrapAll(selector, options) {
	options = Object.assign({
		root: document
	}, options);

    options.root.querySelectorAll(selector).forEach(element => {
        unwrap(element, options);
    });
}

/*************************************************************************/
/*	Save an element’s inline styles in a .savedStyles DOM object property.

	Available option fields:

	saveProperties (Array)
		Array of property names which should be saved. If this is null, then
		all properties are saved.
 */
function saveStyles(element, options) {
	options = Object.assign({
		saveProperties: null
	}, options);

	let stylesToSave = { };

	for (let i = 0; i < element.style.length; i++) {
		let propertyName = element.style.item(i);
		if (   options.saveProperties == null
			|| options.saveProperties.includes(propertyName)) {
			let propertyValue = element.style.getPropertyValue(propertyName);
			stylesToSave[propertyName] = propertyValue;
		}
	}

	if (Object.entries(stylesToSave).length > 0)
		element.savedStyles = stylesToSave;
}

/******************************************************************************/
/*	Restore an element’s inline styles from a .savedStyles DOM object property.
 */
function restoreStyles(element) {
	if (element.savedStyles == null)
		return;

	for (let [ propertyName, propertyValue ] of Object.entries(element.savedStyles))
		element.style.setProperty(propertyName, propertyValue);

	element.savedStyles = null;
}

/*****************************************************************************/
/*	Strip an element’s inline styles, optionally only removing some styles,
	optionally keeping some styles.

	Available option fields:

	removeProperties (Array)
		Remove only properties whose names are in this array. If this is null,
		then all properties are removed.

	saveProperties (Array)
		Save the value of these properties; after removing some or all
		properties (depending on the value of the `removeProperties` option),
		restore these properties to their saved values.
 */
function stripStyles(element, options) {
	options = Object.assign({
		removeProperties: null,
		saveProperties: null
	}, options);

	if (options.saveProperties)
		saveStyles(element, { saveProperties: options.saveProperties });

	if (options.removeProperties) {
		for (let i = 0; i < element.style.length; i++) {
			let propertyName = element.style.item(i);
			if (options.removeProperties.includes(propertyName))
				element.style.removeProperty(propertyName);
		}
	} else {
		element.removeAttribute("style");
	}

	if (options.saveProperties)
		restoreStyles(element);

	if (element.style.length == 0)
		element.removeAttribute("style");
}

/**************************************************************************/
/*  Call the given function when the given element intersects the viewport.

	The `entries` parameter of the IntersectionObserver callback is passed
	to the called function (unless called immediately).

    Available option fields:

	root (optional; default is null, i.e. the viewport)
		See IntersectionObserver documentation.

	threshold (optional; default is 0)
		See IntersectionObserver documentation.

	rootMargin (optional; default is "0px")
		See IntersectionObserver documentation.

	checkPositionImmediately (optional)
		Default is true. If false, skips the “short-circuit” check for whether
		the target is already visible within the scroll container. Disabling
		this option may improve performance.
 */
function lazyLoadObserver(f, target, options) {
	options = Object.assign({
		checkPositionImmediately: true
	}, options);

    if (target == null)
        return;

	//	We declare this here, so that we can return it.
	let observer = new IntersectionObserver((entries) => {
		if (entries.first.isIntersecting == false)
			return;

		f(entries);
		observer.disconnect();
	}, options);

	requestAnimationFrame(() => {
		if (   options.checkPositionImmediately == true
			&& (options.threshold ?? 0) == 0
			&& (options.rootMargin ?? "0px").includes("-") == false
			&& isWithinRectOf(target, options.root)) {
			f();
			return;
		}

		observer.observe(target);
	});

	return observer;
}

/***********************************************************************/
/*  Call the given function when the given element is resized.

	The `entries` parameter of the ResizeObserver callback is passed
	to the called function.

	If `false` is returned from the function call, disconnects observer.
	Otherwise, continues observation.
 */
function resizeObserver(f, target) {
	if (target == null)
		return;

	requestAnimationFrame(() => {
		let observer = new ResizeObserver((entries) => {
			if (f(entries) == false)
				observer.disconnect();
		});

		observer.observe(target);
	});
}

/*******************************************************************************/
/*  Returns true if the node’s parent has just one child (i.e., the given node),
    or if all siblings are empty nodes. (Note that the given node *itself* being
    empty does not prevent this function from returning true!)
 */
function isOnlyChild(node) {
	if (node == null)
		return undefined;

    if (node.parentElement == null)
        return undefined;

    if (node.parentElement.childNodes.length == 1)
        return true;

    let nonemptySiblingsExist = false;
    node.parentElement.childNodes.forEach(child => {
        if (   child != node
            && isNodeEmpty(child) == false)
            nonemptySiblingsExist = true;
    });
    return (nonemptySiblingsExist == false);
}

/******************************************************************************/
/*  Returns true if the node contains only whitespace and/or other empty nodes.

	Available option fields:

	excludePredicate (Node => boolean)
		If *and only if* the predicate returns true when called with the node
		as argument, always consider it to be non-empty (and thus always
		return false, no matter what the node may contain). (NOTE: If this
		option is set, all other options are ignored.)

	alsoExcludePredicate (Node => boolean)
		If the predicate returns true when called with the node as argument,
		always consider it to be non-empty (and thus always return false,
		no matter what the node may contain). (NOTE: If this option is set,
		the options below will still take effect.)

	excludeSelector (string)
		If the node is an element node, then if *and only if* it matches the
		given selector, always consider it to be non-empty (and thus always
		return false, no matter what the node may contain). (Note the difference
		between this option and `alsoExcludeSelector`, below.)

	alsoExcludeSelector (string)
		If the node is an element node, then if the node matches the given
		selector OR is one of several always-considered-nonempty tag types
		(IMG, SVG, VIDEO, AUDIO, IFRAME, OBJECT), always consider the node to be
		non-empty (and thus always return false, no matter what the node may
		contain). (Note the difference between this option and
		`excludeSelector`, above.)

	excludeIdentifiedElements (boolean)
		If the node is an element node, and has a non-empty value for the `id`
		attribute, then always consider the node to be non-empty (and thus
		always return false, no matter what the node may contain).
 */
function isNodeEmpty(node, options) {
	options = Object.assign({
		excludePredicate: null,
		alsoExcludePredicate: null,
		excludeSelector: null,
		alsoExcludeSelector: null,
		excludeIdentifiedElements: false
	}, options);

	if (node == null)
		return undefined;

    if (node.nodeType == Node.TEXT_NODE)
        return (/^[\s\u2060]*$/.test(node.textContent));

	if (options.excludePredicate != null) {
		if (options.excludePredicate(node))
			return false;
	} else if (options.alsoExcludePredicate?.(node)) {
		return false;
	} else if (node.nodeType == Node.ELEMENT_NODE) {
		if (   options.excludeIdentifiedElements
			&& node.id > "") {
			return false;
		} else if (   options.excludeSelector != null
				   && node.matches(options.excludeSelector)) {
			return false;
		} else if (   [ "IMG", "SVG", "VIDEO", "AUDIO", "IFRAME", "OBJECT" ].includes(node.tagName.toUpperCase())
				   || (   options.alsoExcludeSelector != null
				       && node.matches(options.alsoExcludeSelector))) {
			return false;
		}
	}

    for (let childNode of node.childNodes)
        if (isNodeEmpty(childNode, options) == false)
            return false;

    return true;
}


/************************************************************************/
/*	Wrap text nodes and inline elements in the given element in <p> tags.

	Available option fields:

	includeSelector (string)
		Selector for elements which should be considered as content to be
		wrapped in <p> tags. (By default, this selects the most common inline
		elements, such as <a>, <span>, etc.)

	excludeSelector (string)
		Selector for elements which should *not* be considered as content to be
		wrapped in <p> tags. Note that this option takes priority over the
		previous one (`includeSelector`).

	nodeOmissionOptions (object)
		Options to pass to the isNodeEmpty() call that determines whether a
		node should be dropped when aggregating nodes into paragraphs.

	trimWhitespaceFromEachParagraph (boolean)
		If true is passed (the default), trims whitespace nodes from each 
		paragraph, not just the element as a whole.
 */
function paragraphizeTextNodesOfElement(element, options) {
	let inlineElementSelector = [
		"a",
		"em",
		"strong",
		"i",
		"b",
		"code",
		"sup",
		"sub",
		"span"
	].join(", ");

	options = Object.assign({
		includeSelector: inlineElementSelector,
		excludeSelector: null,
		nodeOmissionOptions: {
			alsoExcludeSelector: "a, br",
			excludeIdentifiedElements: true
		},
		trimWhitespaceFromEachParagraph: true
	}, options);

	let nodes = Array.from(element.childNodes);
	let nodeSequence = [ ];
	let shouldOmitNode = (node) => (   isNodeEmpty(node, options.nodeOmissionOptions)
									&& node.nodeType == Node.ELEMENT_NODE);
	let node;
	do {
		node = nodes.shift();
		let omitNode = shouldOmitNode(node);
		if (   node?.nodeType == Node.TEXT_NODE
			|| (   node?.nodeType == Node.ELEMENT_NODE
				&& node.matches(options.includeSelector) == true
				&& node.matches(options.excludeSelector) == false
				&& omitNode == false)
			|| node?.nodeType == Node.COMMENT_NODE) {
			nodeSequence.push(node);
		} else if (omitNode) {
			node?.remove();
		} else {
			if (nodeSequence.length > 0) {
				//	Construct paragraph (<p>) to wrap node sequence.
				//	(This removes the nodes from the element.)
				let graf = newElement("P");
				graf.append(...nodeSequence);

				//	Sometimes a whole paragraph ends up being just whitespace.
				//	In that case, drop it on the floor.
				if (shouldOmitNode(graf) == false) {
					//	Trim whitespace, if need be.
					if (options.trimWhitespaceFromEachParagraph) {
						graf.trimWhitespace({
							trimWithinNodes: true,
							nodeOmissionOptions: options.nodeOmissionOptions
						});
					}

					//	Insert paragraph (with the previously removed nodes).
					element.insertBefore(graf, node);
				}

				//	Reset node sequence.
				nodeSequence = [ ];
			}

			//	Remove <br> elements.
			if (   node?.nodeType == Node.ELEMENT_NODE
				&& node.tagName == "BR")
				node.remove();
		}
	} while (node);

	//	Trim whitespace.
	element.trimWhitespace({ nodeOmissionOptions: options.nodeOmissionOptions });
}

/***************************************************/
/*  Causes an element’s contents to become selected.
 */
function selectElementContents(element) {
    let range = document.createRange();
    range.selectNodeContents(element);
    let selection = window.getSelection();
    selection.removeAllRanges();
    selection.addRange(range);
}

/***************************************************************/
/*  Returns a DocumentFragment containing the current selection.
 */
function getSelectionAsDocument(doc = document) {
	let selection = doc.getSelection();
    let docFrag = newDocument();

    for (let i = 0; i < selection.rangeCount; i++)
	    docFrag.append(selection.getRangeAt(i).cloneContents());

	//	Trim whitespace (remove empty nodes at start and end).
	docFrag.trimWhitespace({ trimWithinNodes: true });

    return docFrag;
}

Element.Terminus = {
	START: "start",
	END: "end"
};

/************************************************************************/
/*	Removes empty nodes at start and end.

	See Element.prototype.trimWhitespaceFromStart() for info on available
	option fields.
 */
Element.prototype.trimWhitespace = function (options) {
	this.trimWhitespaceFromTerminus(Element.Terminus.START, options);
	this.trimWhitespaceFromTerminus(Element.Terminus.END,   options);
};

/************************************************************************/
/*	Removes empty nodes at start or end (as specified by the ‘terminus’
	argument, which is an Element.Terminus and can be START or END).

	Available option fields:

	descend (boolean)
		If `true` is passed (the default), also removes terminal whitespace
		nodes of first children, recursively.

	nodeOmissionOptions (object)
		Options to pass to the isNodeEmpty() call that determines whether a
		node should be dropped when trimming.

	trimWithinNodes (boolean)
		If true is passed, trims whitespace within nodes as well.
		(Default is false.)
 */
Element.prototype.trimWhitespaceFromTerminus = function (terminus, options) {
	options = Object.assign({
		descend: true,
		nodeOmissionOptions: null,
		trimWithinNodes: false
	}, options);

	//	Always exclude certain elements.
	if ([ "IMG", "SVG", "VIDEO", "AUDIO", "IFRAME", "OBJECT" ].includes(this.tagName.toUpperCase()))
		return;

	let nodesToRemove = [ ];
	for (let i = 0; i < this.childNodes.length; i++) {
		let index = terminus == Element.Terminus.START
					? i
					: this.childNodes.length - (1 + i);
		let node = this.childNodes[index];
		if (isNodeEmpty(node, options.nodeOmissionOptions)) {
			nodesToRemove.push(node);
		} else {
			break;
		}
	}
	nodesToRemove.forEach(node => {
		this.removeChild(node);
	});

	let terminalChild = terminus == Element.Terminus.START
						? this.firstChild
						: this.lastChild;
	if (   options.descend == true
		&& terminalChild?.nodeType == Node.ELEMENT_NODE)
		terminalChild.trimWhitespaceFromStart(options);

	if (options.trimWithinNodes == true) {
		let terminalTextNode = terminus == Element.Terminus.START
							   ? this.firstTextNode
							   : this.lastTextNode;
		if (terminalTextNode) {
			terminalTextNode.textContent = terminus == Element.Terminus.START
										   ? terminalTextNode.textContent.trimStart()
										   : terminalTextNode.textContent.trimEnd();
			if (isNodeEmpty(terminalTextNode, options.nodeOmissionOptions))
				terminalTextNode.parentNode.removeChild(terminalTextNode);
		}
	}
};

/************************************************************************/
/*	Removes empty nodes at start.

	See Element.prototype.trimWhitespaceFromTerminus() for info on available
	option fields.
 */
Element.prototype.trimWhitespaceFromStart = function (options) {
	this.trimWhitespaceFromTerminus(Element.Terminus.START, options);
};

/************************************************************************/
/*	Removes empty nodes at end.

	See Element.prototype.trimWhitespaceFromTerminus() for info on available
	option fields.
 */
Element.prototype.trimWhitespaceFromEnd = function (options) {
	this.trimWhitespaceFromTerminus(Element.Terminus.END, options);
};

/************************************************************************/
/*	As the same method of Element.

	See Element.prototype.trimWhitespaceFromTerminus() for info on available
	option fields.
 */
DocumentFragment.prototype.trimWhitespace = function (options) {
	options = Object.assign({
		nodeOmissionOptions: null,
		trimWithinNodes: false
	}, options);

	this.firstElementChild?.trimWhitespaceFromStart(options);
	this.lastElementChild?.trimWhitespaceFromEnd(options);

	if (options.trimWithinNodes == true) {
		if (this.firstChild?.nodeType == Node.TEXT_NODE) {
			this.firstChild.textContent = this.firstChild.textContent.trimStart();
			if (isNodeEmpty(this.firstChild, options.nodeOmissionOptions))
				this.removeChild(this.firstChild);
		}
		if (this.lastChild?.nodeType == Node.TEXT_NODE) {
			this.lastChild.textContent = this.lastChild.textContent.trimEnd();
			if (isNodeEmpty(this.lastChild, options.nodeOmissionOptions))
				this.removeChild(this.lastChild);
		}
	}
};

/*****************************************************************************/
/*	Given a node and a length limit in characters, returns a copy of the node,
	with its text content truncated to that length.

	Available option fields:

	byWords (boolean)
		If true, truncates by words (whitespace-separated runs of characters).
		Default is false (i.e., strict truncation).

	appendEllipsis (boolean)
		If true, appends ellipsis (‘…’) at end of truncated text.
		(If byWords is true, ellipsis is preceded by a space if 
		 spaceSeparatedEllipsisWhenTrimmingByWords is also true.)
		Default is false.

	spaceSeparatedEllipsisWhenTrimmingByWords (boolean)
		If appendEllipsis and byWords are both true, and this is true, then
		the ellipsis is separated from the previous node by a space. Otherwise,
		not. (If either appendEllipsis or byWords is false, then this option
		has no effect.)
		Default is true.

	trimTrailingWhitespace (boolean)
		If true (the default), trailing whitespace that remains after truncating
		is trimmed. (This option has no effect if appendEllipsis is true, for
		obvious reasons.)
 */
function truncatedNode(node, lengthLimit, options) {
	options = Object.assign({
		byWords: false,
		appendEllipsis: false,
		spaceSeparatedEllipsisWhenTrimmingByWords: true,
		trimTrailingWhitespace: true
	}, options)

	let newNode = node.cloneNode(true);
	if (node.textContent.length <= lengthLimit)
		return newNode;

	//	Adjust length limit to account for ellipsis, if need be.
	let ellipsisLength = options.appendEllipsis
						 ? (options.byWords && options.spaceSeparatedEllipsisWhenTrimmingByWords
						 	? 2
						 	: 1)
						 : 0;
	lengthLimit = (lengthLimit - ellipsisLength);

	if (newNode.nodeType == Node.TEXT_NODE) {
		if (options.byWords == true) {
			let words = newNode.textContent.split(/\s+/);
			let word;
			let newTextContent = [ ];
			while (   (word = words.shift())
				   && (  (  word.length 
				   		  + newTextContent.reduce((totalLength, word) => (totalLength + word.length + 1), 0)) 
					   < lengthLimit)) {
				newTextContent.push(word);
			}

			newNode.textContent = newTextContent.join(" ");
		} else {
			newNode.textContent = newNode.textContent.slice(0, lengthLimit);
		}

		//	Trim whitespace, if need be.
		if (   options.appendEllipsis
			|| options.trimTrailingWhitespace)
			newNode.textContent = newNode.textContent.trimEnd();

		if (options.appendEllipsis == true) {
			//	Append ellipsis, if need be.
			if (   options.byWords
				&& options.spaceSeparatedEllipsisWhenTrimmingByWords)
				newNode.textContent += " ";
			newNode.textContent += "…";
		}
	} else if (newNode.nodeType == Node.ELEMENT_NODE) {
		let totalNodeLength = (nodes) => { return nodes.reduce((totalLength, node) => (totalLength + node.textContent.length), 0); };
		let childNodes = Array.from(newNode.childNodes);
		let newChildNodes = [ ];
		let childNode;
		while (   (childNode = childNodes.shift())
			   && (  (  childNode.textContent.length
			   		  + totalNodeLength(newChildNodes))
			   	   < lengthLimit)) {
			newChildNodes.push(childNode);
		}
		let lengthSoFar = totalNodeLength(newChildNodes);
		if (   lengthSoFar < lengthLimit
			&& childNode != null) {
			newChildNodes.push(truncatedNode(childNode, lengthLimit - lengthSoFar, { byWords: options.byWords }));
		}

		//	Append ellipsis, if need be.
		if (options.appendEllipsis == true) {
			if (   options.byWords 
				&& options.spaceSeparatedEllipsisWhenTrimmingByWords) {
				newChildNodes.push(newTextNode(" …"));
			} else {
				newChildNodes.push(newTextNode("…"));
			}
		}

		newNode.replaceChildren(...newChildNodes);

		//	Trim whitespace, if need be.
		if (   options.appendEllipsis == false
			&& options.trimTrailingWhitespace == true)
			newNode.trimWhitespaceFromEnd({ trimWithinNodes: true });
	}

	return newNode;
}

/******************************************************************************/
/*	Takes a DocumentFragment or an HTML string, and a character length limit to
	which to truncate. Returns a new DocumentFragment, the contents of which
	are the provided html, truncated up to the provided length limit.

	For available option fields, see truncatedNode().
 */
function truncatedHTMLToLengthInCharacters(html, lengthLimit, options) {
	if (typeof html == "string")
		html = newDocument(html);

	let container = newElement("DIV");
	container.append(html);

	return newDocument(truncatedNode(container, lengthLimit, options));
}

/*********************************************************************/
/*	Workaround for Firefox weirdness, based on more Firefox weirdness.
 */
DocumentFragment.prototype.getSelection = function () {
	return document.getSelection();
};

/***********************************************************************/
/*  Returns true if the point is within the given rect, false otherwise.
 */
function pointWithinRect(point, rect) {
    return (   point.x >= rect.left
            && point.x <= rect.right
            && point.y >= rect.top
            && point.y <= rect.bottom);
}

/**************************************************************/
/*  Returns true if the given rects intersect, false otherwise.
	(If `margin` is nonzero, then the two rects are considered to be
	 intersecting if the distance between them is less than the margin.
	 Must be given in pixel values only, either as number or as string.)
 */
function doRectsIntersect(rectA, rectB, margin = 0) {
	if (typeof margin == "string")
		margin = parseInt(margin);

    return (   rectA.top    - margin < rectB.bottom
            && rectA.bottom + margin > rectB.top
            && rectA.left   - margin < rectB.right
            && rectA.right  + margin > rectB.left);
}

/******************************************************************************/
/*  Returns true if the given element intersects the given rect,
    false otherwise. (See doRectsIntersect() for meaning of `margin` argument.)
 */
function isWithinRect(element, rect, margin) {
    return doRectsIntersect(element.getBoundingClientRect(), rect, margin);
}

/*******************************************************************************/
/*  Returns true if the first element intersects the bounding rect of the second
	element (or the viewport, if second element is null), false otherwise.
	(See doRectsIntersect() for meaning of `margin` argument.)
 */
function isWithinRectOf(firstElement, secondElement, margin) {
	let secondElementRect = secondElement
							? secondElement.getBoundingClientRect()
							: new DOMRect(0, 0, window.innerWidth, window.innerHeight);
	return isWithinRect(firstElement, secondElementRect, margin);
}

/******************************************************************************/
/*  Returns true if the given element intersects the viewport, false otherwise.
	(See doRectsIntersect() for meaning of `margin` argument.)
 */
function isOnScreen(element, margin) {
    return isWithinRectOf(element, null, margin);
}

/**************************************/
/*	Returns union of two or more rects.
 */
function rectUnion (aRect, ...args) {
	let union = aRect;
	for (let rect of args) {
		union = new DOMRect(
						Math.min(union.x, rect.x),
						Math.min(union.y, rect.y),
						Math.max(union.right, rect.right) - Math.min(union.x, rect.x),
						Math.max(union.bottom, rect.bottom) - Math.min(union.y, rect.y)
				);
	}
	return union;
}

/*******************************************************************************/
/*  Transforming a URL hash into a CSS selector in a form that’s safe to pass to
    querySelector and similar functions. (All characters that need to be escaped
    according to the CSS spec are escaped.)
 */
function selectorFromHash(hash) {
    if (hash.length <= 1)
        return null;

    //  Chrome’s fancy new “scroll to text fragment”.
    if (hash.startsWith("#:~:"))
        return null;

    return "#" + CSS.escape(decodeURIComponent(hash.slice(1)));
}

/*************************************************************************/
/*  Because encodeURIComponent does not conform to RFC 3986; see MDN docs.
 */
function fixedEncodeURIComponent(str) {
    return encodeURIComponent(str).replace(/[!'()*]/g, function(c) {
        return '%' + c.charCodeAt(0).toString(16);
    });
}

/********************************************/
/*	Returns HTML-unescaped version of string.
 */
function unescapeHTML(str) {
	let parser = new DOMParser();

	return parser.parseFromString(str, "text/html").documentElement.textContent;
}

/***************************************************/
/*	Return the value of a GET (i.e., URL) parameter.
	*/
function getQueryVariable(variable) {
	let query = window.location.search.substring(1);
	let vars = query.split("&");
	for (let i = 0; i < vars.length; i++) {
		let pair = vars[i].split("=");
		if (pair[0] == variable)
			return decodeURIComponent(pair[1]);
	}

	return null;
}

/***********************************************************************/
/*  Helper function for AJAX, by kronusaturn
    https://github.com/kronusaturn/lw2-viewer/blob/master/www/script.js
 */
function urlEncodeQuery(params) {
    return (Object.keys(params)).map(x => (`${x}=${ fixedEncodeURIComponent(params[x]) }`)).join("&");
}

/***********************************************************************/
/*  Helper function for AJAX, by kronusaturn
    https://github.com/kronusaturn/lw2-viewer/blob/master/www/script.js
 */
function doAjax(options) {
	options = Object.assign({
		location: document.location,
		method: "GET",
		params: null,
		serialization: "URL",
		responseType: null,
		headers: null,
		onLoadStart: null,
		onProgress: null,
		onSuccess: null,
		onFailure: null,
		checkFor404Redirect: true,
		checkFor404RedirectURL: "/404"
	}, options);

    let req = new XMLHttpRequest();

    req.addEventListener("loadstart", (event) => {
		options.onLoadStart?.(event);
    });
    req.addEventListener("progress", (event) => {
		options.onProgress?.(event);
    });
    req.addEventListener("load", (event) => {
        if (event.target.status < 400) {
        	if (options.checkFor404Redirect) {
	        	/*	This feature shouldn’t be necessary, but on some poorly
	        		configured servers that abuse HTTP status codes in ways
	        		contrary to the spec (and, indeed, to right thinking and
	        		moral propriety), it is. Alas, we live in a fallen world.
	        			—SA 2025-04-25
	        	 */
        		let the404URLString = URLFromString(options.checkFor404RedirectURL).href;
        		if (   the404URLString != options.location.href
        			&& the404URLString == URLFromString(event.target.responseURL).href) {
					options.onFailure?.(event);
        		} else {
					options.onSuccess?.(event);
        		}
        	} else {
				options.onSuccess?.(event);
        	}
        } else {
			options.onFailure?.(event);
        }
    });
    req.addEventListener("error", (event) => {
		options.onFailure?.(event);
    });

    let url = options.location
    		  + ((   options.params != null
    		  	  && options.method == "GET")
    		  	 ? "?" + urlEncodeQuery(options.params)
    		  	 : "");
    req.open(options.method, url);

    if (options.responseType)
	    req.responseType = options.responseType;

	if (options.headers)
		for (let [ headerName, headerValue ] of Object.entries(options.headers))
			req.setRequestHeader(headerName, headerValue);

    if (options.method == "POST") {
    	let payload;
    	switch (options.serialization) {
    	case "JSON":
    		payload = JSON.stringify(options.params);
			req.setRequestHeader("Content-Type", "application/json");
    		break;
		case "URL":
		default:
			payload = urlEncodeQuery(options.params);
			req.setRequestHeader("Content-Type", "application/x-www-form-urlencoded");
			break;
    	}

        req.send(payload);
    } else {
        req.send();
    }
}

/***********************************************************************/
/*  Changes the page location to the given URL string (or path or hash).
 */
function relocate(s) {
    history.replaceState(null, null, s);
}

/********************************************************/
/*  Return the element targeted by the URL hash, or null.
 */
function getHashTargetedElement() {
	return (location.hash.length > 1
		    ? document.querySelector(selectorFromHash(location.hash))
		    : null);
}

/*************************************************************************/
/*  Simple mutex mechanism.

	Available option fields:

	releaseImmediately (boolean)
		If `true`, release the pass immediately after calling the provided
		function; otherwise, release at the next animation frame.
 */
function doIfAllowed(f, passHolder, passName, options) {
	options = Object.assign({
		releaseImmediately: false
	}, options);

    if (passHolder[passName] == false)
        return;

    passHolder[passName] = false;

    f();

    if (options.releaseImmediately) {
        passHolder[passName] = true;
    } else {
        requestAnimationFrame(() => {
            passHolder[passName] = true;
        });
    }
}

/*******************************************************************************/
/*  When the given event is triggered on the given target, start a timer with
	a duration equal to the given delay (in ms); when the timer fires, it calls
	the given handler function.

    Return value of this function is an anonymous function which removes the
    listeners that this function adds.

	Available option fields:

	cancelOnEvents (Array)
		If any of the events whose names are listed in this array occur after
		the triggering event occurs but prior to the delay elapsing, the timer
		will be canceled and the handler function will not be called.

		NOTE: If `delay` is 0 or less, then `cancelOnEvents` is ignored, and
		`func` is added as an event handler for `triggerEventName` directly.
 */
function onEventAfterDelayDo(target, triggerEventName, delay, func, options) {
	options = Object.assign({
		cancelOnEvents: [ ]
	}, options);

    if (delay <= 0) {
        target.addEventListener(triggerEventName, func);
        return (() => {
            target.removeEventListener(triggerEventName, func);
        });
    } else {
        let timer = null;
        let triggerEvent = (event) => { timer = setTimeout(func, delay, event); };
        let cancelEvent = (event) => { clearTimeout(timer); };
        target.addEventListener(triggerEventName, triggerEvent);
		options.cancelOnEvents.forEach(cancelEventName => {
			target.addEventListener(cancelEventName, cancelEvent);
		});
        return (() => {
            target.removeEventListener(triggerEventName, triggerEvent);
			options.cancelOnEvents.forEach(cancelEventName => {
				target.removeEventListener(cancelEventName, cancelEvent);
			});
        });
    }
}

/************************************************/
/*	Polyfill for requestIdleCallback() in Safari.
 */
if (window.requestIdleCallback === undefined) {
	window.requestIdleCallback = function (fn) {
		setTimeout(fn, 0)
	};
}

/***********************************/
/*	Polyfill for Set.intersection().
 */
if (Set.prototype.intersection === undefined) {
	Set.prototype.intersection = function (other) {
		let result = new Set();
		let big   = this.size > other.size ? this : other;
		let small = this.size > other.size ? other : this;
		for (let x of small)
			if (big.has(x))
				result.add(x);
		return result;
	};
}

/****************************/
/*	Polyfill for Set.union().
 */
if (Set.prototype.union === undefined) {
	Set.prototype.union = function (other) {
		let result = new Set(this);
		for (let x of other)
			result.add(x);
		return result;
	};
}

/*******************************************/
/*	Return array of words found in a string.
 */
function tokenize(str) {
	return str
		.toLowerCase()
		.replace(/[^\w\s’]/g, "")  // punctuation removal
		.split(/\s+/)
		.nonnull();
}

/***************************************************************************/
/*	Compute Jaccard similarity (intersection over union) of unique tokens of
	two strings.
	<https://en.wikipedia.org/wiki/Jaccard_index>
 */
function jaccardSimilarity(a, b) {
	let tokensA = new Set(tokenize(a));
	let tokensB = new Set(tokenize(b));
	return tokensA.intersection(tokensB).size / tokensA.union(tokensB).size;
}

/****************************************************************/
/*	Calculate a bounded Levenshtein distance between two strings.
	<https://en.wikipedia.org/wiki/Levenshtein_distance>
 */
function boundedLevenshteinDistance(a, b, maxDistance) {
    if (Math.abs(a.length - b.length) > maxDistance)
    	return maxDistance + 1;

    const matrix = [];
    for (let i = 0; i <= b.length; i++) {
        matrix[i] = [i];
    }
    for (let j = 1; j <= a.length; j++) {
        matrix[0][j] = j;
    }

    for (let i = 1; i <= b.length; i++) {
        let minDistance = maxDistance + 1;
        for (let j = 1; j <= a.length; j++) {
            if (b.charAt(i - 1) === a.charAt(j - 1)) {
                matrix[i][j] = matrix[i - 1][j - 1];
            } else {
                matrix[i][j] = Math.min(
                    matrix[i - 1][j - 1] + 1,
                    matrix[i][j - 1] + 1,
                    matrix[i - 1][j] + 1
                );
            }
            minDistance = Math.min(minDistance, matrix[i][j]);
        }
        if (minDistance > maxDistance) {
            return maxDistance + 1;
        }
    }

    return matrix[b.length][a.length];
}
