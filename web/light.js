// The two fragment shaders are emitted by the same SBCL process that paints
// the native proofs. Row zero is the top row in all textures. Flip only once,
// when drawing the screen triangle.
function cellarGL(canvas, atlas) {
  const gl = canvas.getContext('webgl2', {alpha:false, antialias:false, depth:false});
  if (!gl) return null;
  gl.disable(gl.DITHER);
  gl.pixelStorei(gl.UNPACK_COLORSPACE_CONVERSION_WEBGL,gl.NONE);
  function texture(width,height,image,filter) {
    const id=gl.createTexture();
    gl.bindTexture(gl.TEXTURE_2D,id);
    for(const axis of [gl.TEXTURE_WRAP_S,gl.TEXTURE_WRAP_T])
      gl.texParameteri(gl.TEXTURE_2D,axis,gl.CLAMP_TO_EDGE);
    for(const key of [gl.TEXTURE_MIN_FILTER,gl.TEXTURE_MAG_FILTER])
      gl.texParameteri(gl.TEXTURE_2D,key,filter);
    if(image)gl.texImage2D(gl.TEXTURE_2D,0,gl.RGBA8,gl.RGBA,gl.UNSIGNED_BYTE,image);
    else gl.texImage2D(gl.TEXTURE_2D,0,gl.RGBA8,width,height,0,gl.RGBA,gl.UNSIGNED_BYTE,null);
    return id;
  }
  const textures={room:texture(15,27,null,gl.NEAREST),
                  glyphs:texture(atlas.width,atlas.height,atlas,gl.NEAREST),
                  lamps:texture(240,144,null,gl.LINEAR)};
  const lamps=gl.createFramebuffer();
  gl.bindFramebuffer(gl.FRAMEBUFFER,lamps);
  gl.framebufferTexture2D(gl.FRAMEBUFFER,gl.COLOR_ATTACHMENT0,gl.TEXTURE_2D,textures.lamps,0);
  if(gl.checkFramebufferStatus(gl.FRAMEBUFFER)!==gl.FRAMEBUFFER_COMPLETE)
    throw Error("Could not allocate the light field");
  function pass(fragment,frame,width,height,inputs,values) {
    const program=gl.createProgram();
    function stage(type,source) {
      const s=gl.createShader(type);
      gl.shaderSource(s,source);gl.compileShader(s);
      if(!gl.getShaderParameter(s,gl.COMPILE_STATUS))throw Error(gl.getShaderInfoLog(s));
      gl.attachShader(program,s);gl.deleteShader(s);
    }
    stage(gl.VERTEX_SHADER,`#version 300 es
      precision highp float;
      out vec2 v_uv;
      void main(){
        vec2 p=vec2(float((gl_VertexID<<1)&2),float(gl_VertexID&2));
        v_uv=${frame?'p':'vec2(p.x,1.-p.y)'};
        gl_Position=vec4(p*2.-1.,0.,1.);
      }`);
    stage(gl.FRAGMENT_SHADER,fragment);
    gl.linkProgram(program);
    if(!gl.getProgramParameter(program,gl.LINK_STATUS))throw Error(gl.getProgramInfoLog(program));
    gl.useProgram(program);
    const loc=name=>gl.getUniformLocation(program,'u_'+name);
    gl.uniform2f(loc('resolution'),width,height);
    gl.uniform1f(loc('scale'),1);
    const uniforms=values.map(loc);
    inputs.forEach((key,i)=>gl.uniform1i(loc(key),i));
    return params=>{
      gl.bindFramebuffer(gl.FRAMEBUFFER,frame);
      gl.viewport(0,0,width,height);
      gl.useProgram(program);
      for(let i=0;i<inputs.length;i++) {
        gl.activeTexture(gl.TEXTURE0+i);
        gl.bindTexture(gl.TEXTURE_2D,textures[inputs[i]]);
      }
      for(let i=0;i<values.length;i++)gl.uniform1f(uniforms[i],params[values[i]]);
      gl.drawArrays(gl.TRIANGLES,0,3);
    };
  }
  const shade=pass(CellarStudy.lamps,lamps,240,144,['room'],['time','mage','witch','rune']);
  const ink=pass(CellarStudy.letters,null,canvas.width,canvas.height,['room','glyphs','lamps'],
                 ['time','phase','hover','power','strength','lead']);
  let packet;
  return frame=>{
    if(packet!==frame.data) {
      packet=frame.data;
      gl.activeTexture(gl.TEXTURE0);
      gl.bindTexture(gl.TEXTURE_2D,textures.room);
      gl.texSubImage2D(gl.TEXTURE_2D,0,0,0,15,27,gl.RGBA,gl.UNSIGNED_BYTE,packet);
    }
    if(frame.strength) shade(frame);
    ink(frame);
  };
}
