/* =====================================================================
   STUDY SETTINGS: the only part of this file you need to edit.
   - saveUrl: where responses are sent (your Google Sheet's /exec link).
   - Each image needs a short, stable id (used in the sheet's column names).
   - The drawings are in the images folder; PICTURES, further down, points to them.
   - Labels are shown exactly as written.
   ===================================================================== */
var STUDY = {
  // >>> PASTE YOUR GOOGLE APPS SCRIPT WEB APP URL (ends in /exec) BETWEEN THE QUOTES <<<
  // While this is empty, the page runs in preview mode and saves nothing.
  saveUrl: "https://script.google.com/macros/s/AKfycbxeVm3H49Rf1vmxS-aMVrd7IGGTNOz1UQsEoIWgQZk_L4TkEkQXqi_dsz_TjdbmuDIM/exec",
  version: "line_drawings_v1",
  images: [
    { id: "gloosh", src: "gloosh" },
    { id: "kiki",   src: "kiki"   },
    { id: "bouba",  src: "bouba"  },
    { id: "vrit",   src: "vrit"   }
  ],
  labels: ["kiki", "bouba", "gloosh", "vrit"]
};

/* The four drawings, loaded from the images folder. */
var PICTURES = {
  gloosh: "images/gloosh.png",
  kiki: "images/kiki.png",
  bouba: "images/bouba.png",
  vrit: "images/vrit.png"
};

/* ---------- built-in shapes (fixed geometry; only the order is random) ---------- */
function polar(cx,cy,r,a){return [cx+r*Math.cos(a), cy+r*Math.sin(a)];}
function polyPath(pts){return "M"+pts.map(function(p){return p[0].toFixed(1)+" "+p[1].toFixed(1);}).join(" L")+" Z";}
function smoothPath(pts){ // closed Catmull-Rom spline as cubic Béziers
  var n=pts.length, d="M"+pts[0][0].toFixed(1)+" "+pts[0][1].toFixed(1);
  for(var i=0;i<n;i++){
    var p0=pts[(i-1+n)%n],p1=pts[i],p2=pts[(i+1)%n],p3=pts[(i+2)%n];
    var c1=[p1[0]+(p2[0]-p0[0])/6,p1[1]+(p2[1]-p0[1])/6], c2=[p2[0]-(p3[0]-p1[0])/6,p2[1]-(p3[1]-p1[1])/6];
    d+=" C"+c1[0].toFixed(1)+" "+c1[1].toFixed(1)+" "+c2[0].toFixed(1)+" "+c2[1].toFixed(1)+" "+p2[0].toFixed(1)+" "+p2[1].toFixed(1);
  }
  return d+" Z";
}
var SHAPES = {
  star: function(){ var p=[], n=9, off=[0,.06,-.04,.05,-.06,.03,-.02,.07,-.05];
    for(var i=0;i<n*2;i++){ var a=-Math.PI/2+i*Math.PI/n+(i%2?0:off[i/2]); p.push(polar(100,100,i%2?34:90-(i%3)*6,a)); } return polyPath(p); },
  blob: function(){ var r=[78,70,82,66,80,72], p=[]; for(var i=0;i<6;i++) p.push(polar(100,100,r[i],i*Math.PI/3+.3)); return smoothPath(p); },
  angular: function(){ var r=[86,58,80,50,88,62,76,54], p=[]; for(var i=0;i<8;i++) p.push(polar(100,100,r[i],i*Math.PI/4+.2)); return polyPath(p); },
  cloud: function(){ var p=[], n=7; for(var i=0;i<n*2;i++) p.push(polar(100,100,i%2?60:84,i*Math.PI/n)); return smoothPath(p); }
};
// Pictures are drawn as masks in the text color, so the lines stay visible in light and dark mode.
// `src` is either a name from PICTURES or the address of an image file.
(function(){
  var css="";
  STUDY.images.forEach(function(img){
    if(!img.src) return;
    var url = PICTURES[img.src] || img.src;
    css += '.pic-'+img.id+'{-webkit-mask-image:url("'+url+'");mask-image:url("'+url+'")}\n';
  });
  var st=document.createElement("style"); st.textContent=css; document.head.appendChild(st);
})();
function artFor(img){
  if(img.src) return '<span class="pic pic-'+img.id+'" role="img" aria-label="shape"></span>';
  return '<svg viewBox="0 0 200 200" aria-hidden="true"><path d="'+SHAPES[img.shape]()+'" fill="currentColor"/></svg>';
}

/* ---------- helpers ---------- */
function shuffle(a){a=a.slice();for(var i=a.length-1;i>0;i--){var j=Math.floor(Math.random()*(i+1));var t=a[i];a[i]=a[j];a[j]=t;}return a;}
function uid(){var s="";for(var i=0;i<10;i++)s+="abcdefghjkmnpqrstuvwxyz23456789"[Math.floor(Math.random()*31)];return s;}
function $(id){return document.getElementById(id);}
function esc(s){return String(s).replace(/[&<>"]/g,function(c){return{"&":"&amp;","<":"&lt;",">":"&gt;",'"':"&quot;"}[c];});}
var CAN_SAVE = /^https:\/\/script\.google\.com\/.+\/exec$/.test(STUDY.saveUrl);

/* ---------- state ---------- */
var S;
function newSession(){
  S = {
    pid: uid(),
    imageOrder: shuffle(STUDY.images),
    labelOrder: shuffle(STUDY.labels),
    match: {},            // imageId -> label
    assignedAt: {},       // imageId -> ms of the final assignment
    selectedLabel: null,
    armedImage: null,
    events: [],           // every assign / unassign, in order
    t0: 0,
    matchTime: 0,         // ms spent on the matching page
    params: {}
  };
}
function now(){return Math.round(performance.now()-S.t0);}
function labelOwner(label){for(var k in S.match) if(S.match[k]===label) return k; return null;}

/* ---------- render ---------- */
function render(){
  var free = S.labelOrder.filter(function(l){return !labelOwner(l);});
  $("chips").innerHTML = free.length ? free.map(function(l){
    return '<button type="button" class="chip" data-label="'+esc(l)+'" aria-pressed="'+(S.selectedLabel===l)+'">'+esc(l)+'</button>';
  }).join("") : '<span class="empty">All words placed. Drag a word to another shape to change it.</span>';
  $("grid").innerHTML = S.imageOrder.map(function(img,idx){
    var lab = S.match[img.id];
    return '<div class="card'+(S.armedImage===img.id?' armed':'')+'" role="button" tabindex="0" data-image="'+esc(img.id)+'" aria-label="Shape '+(idx+1)+(lab?', matched with '+esc(lab):', no word yet')+'">'+
      '<div class="art">'+artFor(img)+'</div>'+
      '<div class="slot">'+(lab?'<span class="placed" data-remove="'+esc(img.id)+'">'+esc(lab)+'</span>':'<span class="placeholder">drop a word here</span>')+'</div></div>';
  }).join("");
  var n = Object.keys(S.match).length;
  $("status").className="status";
  $("status").textContent = n+" of "+STUDY.images.length+" matched";
  $("nextBtn").disabled = n!==STUDY.images.length;
}

/* ---------- actions ---------- */
function assign(imageId,label,method){
  method=method||"tap";
  var prevOwner = labelOwner(label);
  if(prevOwner===imageId){ S.selectedLabel=null; S.armedImage=null; render(); return; }
  if(prevOwner){ delete S.match[prevOwner]; delete S.assignedAt[prevOwner];
    S.events.push({t:now(),action:"unassign",label:label,image:prevOwner,method:method}); }
  var displaced = S.match[imageId];
  if(displaced) S.events.push({t:now(),action:"unassign",label:displaced,image:imageId,method:method});
  S.match[imageId]=label; S.assignedAt[imageId]=now();
  S.events.push({t:now(),action:"assign",label:label,image:imageId,method:method});
  S.selectedLabel=null; S.armedImage=null; render();
}
function unassign(imageId,method){
  var label=S.match[imageId]; if(!label) return;
  delete S.match[imageId]; delete S.assignedAt[imageId];
  S.events.push({t:now(),action:"unassign",label:label,image:imageId,method:method||"tap"});
  S.selectedLabel = method==="drag" ? null : label; S.armedImage=null; render();
}

/* ---------- drag and drop (mouse, touch and pen via Pointer Events) ---------- */
var drag=null, suppressClick=false;
document.addEventListener("pointerdown",function(e){
  if(e.button>0 || $("task").hidden) return;
  suppressClick=false;
  var chip=e.target.closest(".chip"), placed=e.target.closest(".slot .placed");
  if(!chip && !placed) return;
  var el=chip||placed, from=placed?placed.getAttribute("data-remove"):null;
  var r=el.getBoundingClientRect();
  drag={id:e.pointerId,el:el,from:from,label:chip?chip.getAttribute("data-label"):S.match[from],
        x0:e.clientX,y0:e.clientY,dx:e.clientX-r.left,dy:e.clientY-r.top,active:false,ghost:null,over:null};
});
document.addEventListener("pointermove",function(e){
  if(!drag || e.pointerId!==drag.id) return;
  if(!drag.active){
    if(Math.abs(e.clientX-drag.x0)+Math.abs(e.clientY-drag.y0)<8) return;
    drag.active=true;
    var g=document.createElement("div"); g.className="chip ghost"; g.textContent=drag.label;
    document.body.appendChild(g); drag.ghost=g;
    drag.el.classList.add("dragging-src"); document.body.classList.add("is-dragging");
  }
  e.preventDefault();
  drag.ghost.style.transform="translate("+(e.clientX-drag.dx)+"px,"+(e.clientY-drag.dy)+"px)";
  var hit=document.elementFromPoint(e.clientX,e.clientY), card=hit&&hit.closest(".card");
  if(card!==drag.over){ if(drag.over) drag.over.classList.remove("over"); if(card) card.classList.add("over"); drag.over=card; }
  if(e.clientY>window.innerHeight-60) window.scrollBy(0,14); else if(e.clientY<60) window.scrollBy(0,-14);
},{passive:false});
function endDrag(e,cancelled){
  if(!drag || e.pointerId!==drag.id) return;
  var d=drag; drag=null;
  if(!d.active) return;              // it was a tap: let the click handlers deal with it
  suppressClick=true;
  if(d.ghost) d.ghost.remove();
  document.body.classList.remove("is-dragging");
  var target=d.over && d.over.getAttribute("data-image");
  if(!cancelled && target) assign(target,d.label,"drag");
  else if(!cancelled && d.from) unassign(d.from,"drag");   // dragged off a shape: word goes back to the tray
  else render();
}
document.addEventListener("pointerup",function(e){endDrag(e,false);});
document.addEventListener("pointercancel",function(e){endDrag(e,true);});

/* ---------- tap fallback (tap a word, then a shape) ---------- */
$("chips").addEventListener("click",function(e){
  if(suppressClick){suppressClick=false;return;}
  var b=e.target.closest(".chip"); if(!b) return;
  var l=b.getAttribute("data-label");
  if(S.armedImage){ assign(S.armedImage,l,"tap"); return; }
  S.selectedLabel = S.selectedLabel===l?null:l; render();
});
function onCard(el,target){
  var id=el.getAttribute("data-image");
  if(target && target.closest("[data-remove]")){ unassign(id,"tap"); return; }
  if(S.selectedLabel){ assign(id,S.selectedLabel,"tap"); return; }
  S.armedImage = S.armedImage===id?null:id; render();
}
$("grid").addEventListener("click",function(e){
  if(suppressClick){suppressClick=false;return;}
  var c=e.target.closest(".card"); if(c) onCard(c,e.target);
});
$("grid").addEventListener("keydown",function(e){ if((e.key==="Enter"||e.key===" ")){var c=e.target.closest(".card"); if(c){e.preventDefault(); onCard(c,null);} }});

/* ---------- record ---------- */
// Times are measured in milliseconds and sent in seconds.
function toSeconds(ms){return Math.round(ms/10)/100;}
function eventsForSheet(){
  return S.events.map(function(e){return {time_s:toSeconds(e.t),action:e.action,label:e.label,image:e.image,method:e.method};});
}
function buildRow(){
  var finalOrder = Object.keys(S.assignedAt).sort(function(a,b){return S.assignedAt[a]-S.assignedAt[b];});
  var firstAssign = S.events.filter(function(e){return e.action==="assign";});
  var prior=false; try{prior=!!localStorage.getItem("ks_done_"+STUDY.version);}catch(_){}
  var row = {
    submitted_at: new Date().toISOString(),
    participant_id: S.pid,
    study_version: STUDY.version,
    image_display_order: S.imageOrder.map(function(i){return i.id;}).join(","),
    label_display_order: S.labelOrder.join(",")
  };
  STUDY.images.forEach(function(i){ row["label_for_"+i.id]=S.match[i.id]; });
  STUDY.images.forEach(function(i){ row["rank_"+i.id] = finalOrder.indexOf(i.id)+1; });
  // Every placement in order, written as word=shape, e.g. "kiki=bouba,vrit=gloosh"
  row.first_click_order = firstAssign.map(function(e){return e.label+"="+e.image;}).join(",");
  row.n_changes = S.events.filter(function(e){return e.action==="unassign";}).length;
  row.n_drag_placements = firstAssign.filter(function(e){return e.method==="drag";}).length;
  row.n_tap_placements = firstAssign.filter(function(e){return e.method==="tap";}).length;
  row.total_time_s = toSeconds(S.matchTime);   // time on the matching page only
  row.device = /Mobi|Android|iPhone|iPad/i.test(navigator.userAgent)?"mobile":"desktop";
  row.completed_before_on_device = prior?"yes":"no";
  row.events_json = JSON.stringify(eventsForSheet());
  row.kiki_bouba_familiarity = chosenFamiliarity();   // familiar, heard_of or not_familiar
  return row;
}
/* ---------- pages ---------- */
function showPage(id){
  ["intro","task","question","done"].forEach(function(p){ $(p).hidden = p!==id; });
  window.scrollTo(0,0);
}
function chosenFamiliarity(){
  var c=document.querySelector('input[name="familiarity"]:checked');
  return c ? c.value : "";
}
// There is no way back from the question, because it names the effect and could change people's matches.
$("nextBtn").addEventListener("click",function(){
  S.matchTime=now();
  showPage("question"); $("questionTitle").focus();
});
$("options").addEventListener("change",function(){ $("submitBtn").disabled=!chosenFamiliarity(); });
function setSaving(saving){
  $("submitBtn").disabled=saving;
  document.querySelectorAll('input[name="familiarity"]').forEach(function(r){ r.disabled=saving; });
}
function showDone(row,demo){
  showPage("done");
  if(demo){
    $("doneBadge").textContent="Preview mode";
    $("doneTitle").textContent="This is the row that would be saved";
    $("doneText").textContent="Once your save link is added, each submission adds this row to the Responses tab of your Google Sheet, plus one row per action to the Events tab.";
    $("record").innerHTML='<table>'+Object.keys(row).map(function(k){return '<tr><td>'+esc(k)+'</td><td>'+esc(row[k])+'</td></tr>';}).join("")+'</table>';
    $("record").hidden=false; $("doneActions").hidden=false;
  }
}
$("submitBtn").addEventListener("click",function(){
  var row=buildRow(), btn=this;
  if(!CAN_SAVE){ showDone(row,true); return; }
  setSaving(true); $("saveStatus").className="status"; $("saveStatus").textContent="Saving…";
  // Sent as text/plain so the browser makes a simple request that Apps Script accepts from any website.
  fetch(STUDY.saveUrl, {
    method: "POST",
    headers: { "Content-Type": "text/plain;charset=utf-8" },
    body: JSON.stringify({ summary: row, events: eventsForSheet() })
  }).then(function(res){
    if(!res.ok) throw new Error("HTTP "+res.status);
    return res.json();
  }).then(function(out){
    if(!out || !out.ok) throw new Error((out && out.error) || "Not saved");
    try{localStorage.setItem("ks_done_"+STUDY.version,"1");}catch(_){}
    showDone(row,false);
  }).catch(function(){
    setSaving(false); btn.textContent="Try again";
    $("saveStatus").className="status err"; $("saveStatus").textContent="Couldn't save your answers. Check your connection and tap Try again.";
  });
});

/* ---------- start ---------- */
function start(){
  $("record").hidden=true; $("doneActions").hidden=true;
  document.querySelectorAll('input[name="familiarity"]').forEach(function(r){ r.checked=false; });
  $("submitBtn").disabled=true;
  render(); showPage("task"); S.t0=performance.now();
}
$("startBtn").addEventListener("click",start);
$("againBtn").addEventListener("click",function(){ var p=S.params; newSession(); S.params=p; start(); });

// Load the pictures while people read page 1, so they're ready on page 2.
STUDY.images.forEach(function(i){ if(i.src){ var p=new Image(); p.crossOrigin="anonymous"; p.src=PICTURES[i.src]||i.src; } });

newSession();
try{ new URLSearchParams(location.search).forEach(function(v,k){ S.params[k]=v.slice(0,60); }); }catch(_){}
