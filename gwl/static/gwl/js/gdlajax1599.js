/*
 * Copyright © 2026 Genworks International
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as
 * published by the Free Software Foundation, either version 3 of the
 * License, or (at your option) any later version.  Distributed WITHOUT
 * ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
 */

var doublequote = '\"';

function createRequest() {
  var request

  try {
    request = new XMLHttpRequest();
  } catch (trymicrosoft) {
    try {
      request = new ActiveXObject('Msxml2.XMLHTTP');
    } catch (othermicrosoft) {
      try {
        request = new ActiveXObject('Microsoft.XMLHTTP');
      } catch (failed) {
        request = false;
      }
    }
  }

  if (!request)
    alert('failed to create XMLHttpRequest');

  return request
}


/**
* returns the absolute left location of an element.
* param: e: element
* return: an integer representing the offset from left.
*/
function getElementLeftPosition(e){
var x=0;
while(e){
x+=e.offsetLeft;
e=e.offsetParent;
}
return x;
}

/**
* returns the absolute top location of an element.
* param: e: element
* return: an integer representing the offset from top.
*/
function getElementTopPosition(e){
var y=0;
while(e){
y+=e.offsetTop;
e=e.offsetParent;
}
return y;
}


function gdlAjax1 (params, asynch, quiet=false)
{
    gdlAjax(null, params, async, quiet);
}

function gdlAjax (evt, params, asynch, quiet=false)
{

 if (evt)
 {
  var target;

  if (evt.target) target = evt.target;
  if (evt.srcElement) target = evt.srcElement;

  while ((target.tagName != 'DIV') && (target.tagName != 'BODY')){target = target.parentNode;}

  var x = evt.clientX-getElementLeftPosition(target);
  var y = evt.clientY-getElementTopPosition(target);
 }

  var request = createRequest();
  var url = "/gdlAjax";
  try {
    var ajaxQuery = [];
    if (typeof gdliid !== 'undefined' && gdliid) {
      ajaxQuery.push('iid=' + encodeURIComponent(gdliid));
    }
    // Cyclops backend chain, emitted by the page when it was served
    // through a proxy that annotated the request.  Carrying it here is
    // what lets a shared instance establish affinity: the first gdlAjax
    // call arrives with the hint, Cyclops resolves it and stores the
    // record, and later calls hit that record like any session call.
    if (typeof gdlBackend !== 'undefined' && gdlBackend) {
      ajaxQuery.push('backend=' + encodeURIComponent(gdlBackend));
    }
    if (ajaxQuery.length) {
      url = url + '?' + ajaxQuery.join('&');
    }
  } catch (err) {}

  params = params + '&x=' + x + '&y=' + y;

  request.quiet = quiet;
  
  request.onreadystatechange = function () {gdlUpdate(request)};

  request.open('POST', url, asynch);
  request.setRequestHeader('content-type', 'application/x-www-form-urlencoded');
  if (typeof gdliid !== 'undefined' && gdliid) {
    request.setRequestHeader('X-Gdl-Iid', gdliid);
  }

  request.send(params);

  }


function gdlUpdate (request) {
  
  if (request.readyState == 1)
    if (document.getElementById('gdlStatus'))
      document.getElementById('gdlStatus').innerHTML = 'Working...';
  
  if (request.readyState == 2)
    if (document.getElementById('gdlStatus'))
      document.getElementById('gdlStatus').innerHTML = 'Got Error!';
  
  if (request.readyState == 3)
    if (document.getElementById('gdlStatus'))
      document.getElementById('gdlStatus').innerHTML = 'Almost There...';

  if ((request.readyState == 4) && (request.status == 200))
    {
	if (!request.quiet)
	{
	    var root = request.responseXML.documentElement;
	    var children = root.childNodes;
	    var child = null;
	    var myid = null;
	    var myelem = null;
	    var newHTML = null;
	    var jsToEval = null;
	    var codes = null;


	    for (i=0; i< children.length; i++)
	    {
		child=children[i];
		myid = null;
		myelem = null;  // reset per iteration; also allows sections absent from this page's DOM to skip harmlessly [gornskew 2026-07-20]
		newHTML = null; // reset too: a section can arrive with empty newHTML (jsToEval-only), and a stale value from the previous section must not be written into this one's div [gornskew 2026-09-02]
		jsToEval = null;
		codes = null;
		
		if (child.getElementsByTagName('replaceId')[0].firstChild != null)
		{
		    myid = child.getElementsByTagName('replaceId')[0].firstChild.data
		    myelem = document.getElementById(myid);
		}

		
		if (child.getElementsByTagName('newHTML')[0].firstChild != null)
		    newHTML = child.getElementsByTagName('newHTML')[0].firstChild.nodeValue

		if (child.getElementsByTagName('jsToEval')[0].firstChild != null)
		{
		    jsToEval = child.getElementsByTagName('jsToEval')[0].firstChild.nodeValue
		    if (myelem) codes = myelem.getElementsByTagName("script");
		}
		

		if (myid && myelem && (newHTML != null))
		{
		    if (window.gdlCleanupFunction && window.gdlCleanupFunction[myid])
		    {

			try
			{
			    window.gdlCleanupFunction[myid]();
			    delete window.gdlCleanupFunction[myid];

			} catch (e) {
			    console.warn("Error during cleanup for " + myid + ": " , e);

			}
		    }

		    myelem.innerHTML = newHTML;


		    var codes = myelem.getElementsByTagName("script");
		    

		    if (jsToEval && (jsToEval == 'parseme'))
		    {
			
			for (var j=0;j<codes.length;j++)
			{
			    var text = codes[j].text;
			    if (text) eval(text);
			}
		    }
		    
		}


		if (jsToEval && (jsToEval != 'parseme') && (jsToEval != '') && myelem) // a section absent from this page's DOM has nothing to eval against [gornskew 2026-09-05]
		{
		    var codes = myelem.getElementsByTagName("script");

		    var evalCodes = function () {

			
			for (var j=0; j<codes.length; j++)
			{
			    var text = codes[j].text;

			    if (text) eval(text);
			}
		    };
			
		    eval(jsToEval);
		}

	    }

	    
	    if (document.getElementById('gdlStatus'))
	    {
		document.getElementById('gdlStatus').innerHTML = 'Done.';
	    }
	}
	else  console.log("Quiet gdlAjax call returned.");
    }
}


function b64EncodeUnicode(str) {
      // first we use encodeURIComponent to get percent-encoded UTF-8,
      // then we convert the percent encodings into raw bytes which
      // can be fed into btoa.
      return btoa(encodeURIComponent(str).replace(/%([0-9A-F]{2})/g,
          function toSolidBytes(match, p1) {
              return String.fromCharCode('0x' + p1);
      }));
  }

function encode64(input) {
    return b64EncodeUnicode(input).replace(/\=/g, '');
}



//
// debouncing technique from https://css-tricks.com/snippets/jquery/done-resizing-event/.
//
// More general debouncing function here: https://davidwalsh.name/javascript-debounce-function
//
var resizeTimer;

function gdlResize(rp = 'nil')
{

    // if  (document.getElementById('x3dom-1'))
    // {}
    //else
    //{

    console.log('Starting gdlResize');
    
    clearTimeout(resizeTimer);
    resizeTimer = setTimeout(function () {
    
	gdlAjax(null, 'args=' + encode64('(:|iid| '+ doublequote + gdliid + doublequote + ' :|bashee| (:%rp% '+ rp + ') :|function| :set-slot! :|arguments| (:viewport-dimensions (:width ' + (document.getElementById('viewport').getBoundingClientRect().width) +  ' :length ' + (document.getElementById('viewport').getBoundingClientRect().height) + ')))'), true );}, 250);

// }

}



function collectMenuSelections(select)
{
    var items = "";
    for (var i = 0; i < select.options.length; i++)
        if (select.options[i].selected)
            items = items + ':|' + select.name + '| ' + doublequote + encode64(select.options[i].value) + doublequote + ' ';

    if (items)
	return(items);
    else
	return(':|' + select.name | '|' + doublequote + encode64('nil') + doublequote + ' ');
}


function loadScript(url){

    var script = document.createElement("script");
    script.type = "text/javascript";
    script.src = url;
    document.getElementsByTagName("head")[0].appendChild(script);
}



