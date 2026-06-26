// The single place that touches the browser. Every messy DOM/canvas/clipboard detail is
// confined here behind small typed functions, so App.res stays plain logic. Implementations
// use %raw to keep the interop honest and compact; the signatures are the real contract.

// Wire up image input from clipboard paste (⌘/Ctrl+V anywhere on the page), drag-and-drop
// onto the dropzone, and the file picker. The callback receives a data: URL.
let onImageInput: (string => unit) => unit = %raw(`
function(cb){
  function handleFile(file){
    if(!file) return;
    var fr = new FileReader();
    fr.onload = function(){ cb(fr.result); };
    fr.readAsDataURL(file);
  }
  // Paste anywhere on the page.
  document.addEventListener('paste', function(e){
    var items = (e.clipboardData || {}).items || [];
    for (var i=0;i<items.length;i++){
      if (items[i].type && items[i].type.indexOf('image') === 0){
        handleFile(items[i].getAsFile()); e.preventDefault(); return;
      }
    }
  });
  var input = document.getElementById('file');
  if (input){ input.addEventListener('change', function(){ handleFile(input.files[0]); }); }

  var drop = document.getElementById('drop');
  if (drop){
    drop.addEventListener('click', function(){ if (input) input.click(); });
    ['dragenter','dragover'].forEach(function(ev){
      drop.addEventListener(ev, function(e){ e.preventDefault(); drop.classList.add('over'); });
    });
    ['dragleave','dragend'].forEach(function(ev){
      drop.addEventListener(ev, function(e){ e.preventDefault(); drop.classList.remove('over'); });
    });
    drop.addEventListener('drop', function(e){
      e.preventDefault(); drop.classList.remove('over');
      var f = e.dataTransfer && e.dataTransfer.files[0];
      handleFile(f);
    });
  }
}
`)

// Show or hide an element by id (toggles the [hidden] attribute).
let setHidden: (string, bool) => unit = %raw(`
function(id, hide){ var e = document.getElementById(id); if (e) e.hidden = hide; }
`)

// Decode a data URL to raw RGBA bytes (as a plain JS array of ints). Async (image load).
let decodeImage: (string, (int, int, array<int>) => unit) => unit = %raw(`
function(url, cb){
  var img = new Image();
  img.onload = function(){
    var c = document.createElement('canvas');
    c.width = img.naturalWidth; c.height = img.naturalHeight;
    var ctx = c.getContext('2d');
    ctx.drawImage(img, 0, 0);
    var d = ctx.getImageData(0, 0, c.width, c.height);
    cb(c.width, c.height, Array.prototype.slice.call(d.data));
  };
  img.src = url;
}
`)

// Render a digit in the platform font and return its pixels — used to build match templates.
let renderDigit: int => (int, int, array<int>) = %raw(`
function(d){
  var c = document.createElement('canvas'); c.width = 40; c.height = 56;
  var ctx = c.getContext('2d');
  ctx.fillStyle = '#fff'; ctx.fillRect(0,0,40,56);
  ctx.fillStyle = '#000'; ctx.font = '44px sans-serif'; ctx.textBaseline = 'top';
  ctx.fillText('' + d, 9, 4);
  var im = ctx.getImageData(0,0,40,56);
  return [40, 56, Array.prototype.slice.call(im.data)];
}
`)

// Draw the screenshot into #scene scaled to fit, then paint translucent highlight rects.
// Each rect is (x, y, w, h, cssColor) in ORIGINAL image-pixel coordinates.
// Draw the screenshot at its natural resolution (CSS scales the canvas to fit), then paint
// translucent highlight rects in image-pixel coordinates. Rects are drawn in array order, so
// the caller puts "reason" rects before "answer" rects.
let drawScene: (string, array<(int, int, int, int, string)>) => unit = %raw(`
function(url, rects){
  var canvas = document.getElementById('scene');
  if (!canvas) return;
  var wrap = document.getElementById('puzzle');
  if (wrap) wrap.hidden = false;
  var img = new Image();
  img.onload = function(){
    canvas.width = img.naturalWidth;
    canvas.height = img.naturalHeight;
    var ctx = canvas.getContext('2d');
    ctx.drawImage(img, 0, 0);
    for (var i=0;i<rects.length;i++){
      var r = rects[i];
      ctx.fillStyle = r[4];
      ctx.fillRect(r[0], r[1], r[2], r[3]);
    }
  };
  img.src = url;
}
`)

// Render the PARSED puzzle as our own clean grid (not the screenshot): cell states, thick
// aquarium borders, thin cell separators, plus highlight cells. This makes any parse mistake
// (wrong region, wrong cell) immediately visible. states: 0=water,1=empty,2=unknown.
// highlights: array of [row, col, cssColor], painted over the cells.
let renderField: (int, int, int, array<int>, array<int>, array<(int, int, string)>) => unit = %raw(`
function(cell0, rows, cols, regionOf, states, hi){
  var canvas = document.getElementById('scene');
  if (!canvas) return;
  var wrap = document.getElementById('puzzle');
  if (wrap) wrap.hidden = false;
  // Render at the on-screen size times the device pixel ratio so it stays crisp (no upscaling).
  var dpr = window.devicePixelRatio || 1;
  var cssW = (canvas.parentNode && canvas.parentNode.clientWidth) || (cols * cell0);
  var cell = Math.max(24, Math.floor(cssW * dpr / cols));
  canvas.width = cell * cols;
  canvas.height = cell * rows;
  canvas.style.width = (canvas.width / dpr) + 'px';
  canvas.style.height = (canvas.height / dpr) + 'px';
  var ctx = canvas.getContext('2d');
  function reg(r,c){ return (r<0||c<0||r>=rows||c>=cols) ? -1 : regionOf[r*cols+c]; }
  // cell backgrounds — styled like the puzzle: white cells, light-blue water, red X for empty
  for (var r=0;r<rows;r++) for (var c=0;c<cols;c++){
    var s = states[r*cols+c];
    ctx.fillStyle = s===0 ? '#a7d2f7' : '#ffffff';
    ctx.fillRect(c*cell, r*cell, cell, cell);
    if (s===1){ // empty cell: red X
      ctx.strokeStyle = '#d23b3b'; ctx.lineWidth = Math.max(2, cell/11); ctx.lineCap = 'round';
      ctx.beginPath();
      ctx.moveTo(c*cell+cell*0.34, r*cell+cell*0.34); ctx.lineTo(c*cell+cell*0.66, r*cell+cell*0.66);
      ctx.moveTo(c*cell+cell*0.66, r*cell+cell*0.34); ctx.lineTo(c*cell+cell*0.34, r*cell+cell*0.66);
      ctx.stroke();
    }
  }
  // highlights
  for (var i=0;i<hi.length;i++){ var h=hi[i]; ctx.fillStyle=h[2]; ctx.fillRect(h[1]*cell, h[0]*cell, cell, cell); }
  // borders: thick black between different aquariums (and the outer edge), thin within one
  var thin = Math.max(1, Math.round(cell/24)), thick = Math.max(3, Math.round(cell/8));
  ctx.strokeStyle = '#111111';
  function seg(x0,y0,x1,y1,w){ ctx.lineWidth=w; ctx.beginPath(); ctx.moveTo(x0,y0); ctx.lineTo(x1,y1); ctx.stroke(); }
  for (var r=0;r<rows;r++) for (var c=0;c<cols;c++){
    var R = reg(r,c);
    seg((c+1)*cell, r*cell, (c+1)*cell, (r+1)*cell, reg(r,c+1)!==R ? thick : thin);
    seg(c*cell, (r+1)*cell, (c+1)*cell, (r+1)*cell, reg(r+1,c)!==R ? thick : thin);
    if (c===0) seg(0, r*cell, 0, (r+1)*cell, thick);
    if (r===0) seg(c*cell, 0, (c+1)*cell, 0, thick);
  }
}
`)

// Mark a clue number as the violated one (colclues/rowclues strip, by index).
let highlightClue: (bool, int) => unit = %raw(`
function(isRow, idx){
  if (idx < 0) return;
  var strip = document.getElementById(isRow ? 'rowclues' : 'colclues');
  if (!strip || !strip.children[idx]) return;
  strip.children[idx].classList.add('clue-viol');
}
`)

let setImgSrc: (string, string) => unit = %raw(`
function(id, url){ var e = document.getElementById(id); if (e) e.src = url; }
`)

let toggleHidden: string => unit = %raw(`
function(id){ var e = document.getElementById(id); if (e) e.hidden = !e.hidden; }
`)

let setHtml: (string, string) => unit = %raw(`
function(id, html){ var e = document.getElementById(id); if (e) e.innerHTML = html; }
`)

let onClick: (string, unit => unit) => unit = %raw(`
function(id, cb){ var e = document.getElementById(id); if (e) e.addEventListener('click', cb); }
`)

let getValue: string => string = %raw(`
function(id){ var e = document.getElementById(id); return e ? e.value : ''; }
`)

let saveItem: (string, string) => unit = %raw(`
function(k, v){ try { localStorage.setItem(k, v); } catch(e) {} }
`)

let loadItem: string => Js.Nullable.t<string> = %raw(`
function(k){ try { return localStorage.getItem(k); } catch(e) { return null; } }
`)
