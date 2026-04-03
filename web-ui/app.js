// ============================================================
//  VladCRM — app.js
//  Vladisystems 2026
//  API Bridge: http://localhost:5000
// ============================================================

const API = 'http://localhost:5000';

// ============================================================
//  ESTADO GLOBAL
// ============================================================
const state = {
  clientes:         [],
  interacciones:    [],
  clienteSeleccionado: null,
  filtroCategoria:  '',
  filtroEstado:     '',
  filtroTexto:      '',
  paginaActual:     1,
  porPagina:        10,
  modoEdicion:      false,
};

// ============================================================
//  INIT
// ============================================================
document.addEventListener('DOMContentLoaded', () => {
  verificarAPI();
  navegarA('dashboard');
  initNavegacion();
  initModales();
  initFiltros();
  initVCF();
  initMenuMovil();
});

// ============================================================
//  NAVEGACIÓN
// ============================================================
function initNavegacion() {
  document.querySelectorAll('.nav-item').forEach(item => {
    item.addEventListener('click', () => {
      const seccion = item.dataset.section;
      if (seccion) navegarA(seccion);
    });
  });
}

function navegarA(seccion) {
  document.querySelectorAll('.nav-item').forEach(n => n.classList.remove('active'));
  document.querySelectorAll('.section').forEach(s => s.classList.remove('active'));

  const navItem = document.querySelector(`.nav-item[data-section="${seccion}"]`);
  const sectionEl = document.getElementById(`sec-${seccion}`);

  if (navItem)    navItem.classList.add('active');
  if (sectionEl)  sectionEl.classList.add('active');

  // Actualizar topbar title
  const titles = {
    dashboard:  '📊 Dashboard',
    contactos:  '👥 Contactos',
    historial:  '📋 Historial',
    vcf:        '📱 Ciclo VCF',
  };
  const titleEl = document.getElementById('topbar-title');
  if (titleEl) titleEl.textContent = titles[seccion] || 'VladCRM';

  // Cerrar sidebar en móvil
  document.querySelector('.sidebar')?.classList.remove('open');

  // Cargar datos según la sección
  if (seccion === 'dashboard')  cargarDashboard();
  if (seccion === 'contactos')  cargarContactos();
  if (seccion === 'historial')  cargarHistorial();
}

// ============================================================
//  VERIFICAR API
// ============================================================
async function verificarAPI() {
  const dot   = document.querySelector('.status-dot');
  const label = document.querySelector('.status-value');
  try {
    const res = await fetch(`${API}/clientes`, { method: 'GET', signal: AbortSignal.timeout(3000) });
    if (res.ok) {
      dot?.classList.remove('offline');
      if (label) { label.textContent = 'online'; label.classList.remove('offline'); }
    } else throw new Error();
  } catch {
    dot?.classList.add('offline');
    if (label) { label.textContent = 'offline'; label.classList.add('offline'); }
  }
}

// ============================================================
//  DASHBOARD
// ============================================================
async function cargarDashboard() {
  try {
    const res = await fetch(`${API}/clientes`);
    const data = await res.json();
    state.clientes = data;

    const total      = data.length;
    const activos    = data.filter(c => c.estado === 'activo').length;
    const inactivos  = data.filter(c => c.estado === 'inactivo').length;
    const clientes   = data.filter(c => c.categoria === 'cliente').length;
    const prospectos = data.filter(c => c.categoria === 'prospecto').length;
    const priorit    = data.filter(c => c.categoria === 'prioritario').length;

    animarNumero('stat-total',     total);
    animarNumero('stat-activos',   activos);
    animarNumero('stat-inactivos', inactivos);
    animarNumero('stat-clientes',  clientes);
    animarNumero('stat-prospectos',prospectos);
    animarNumero('stat-priorit',   priorit);

    renderTablaRecientes(data.slice(0, 5));
  } catch (e) {
    mostrarMockDashboard();
  }
}

function animarNumero(id, valor) {
  const el = document.getElementById(id);
  if (!el) return;
  let start = 0;
  const step = () => {
    start += Math.ceil(valor / 20);
    if (start >= valor) { el.textContent = valor; return; }
    el.textContent = start;
    requestAnimationFrame(step);
  };
  requestAnimationFrame(step);
}

function renderTablaRecientes(clientes) {
  const tbody = document.getElementById('tbody-recientes');
  if (!tbody) return;
  tbody.innerHTML = clientes.map(c => `
    <tr onclick="abrirDetalle(${c.id_cliente})">
      <td class="td-name">${c.nombre}</td>
      <td class="td-phone">${c.telefono}</td>
      <td><span class="badge badge-${c.categoria}">${c.categoria}</span></td>
      <td><span class="badge badge-${c.estado === 'activo' ? 'activo' : 'inact'}">${c.estado}</span></td>
      <td><span class="badge badge-${c.fuente === 'VCF' ? 'vcf' : 'manual'}">${c.fuente}</span></td>
    </tr>
  `).join('');
}

function mostrarMockDashboard() {
  // Datos demo cuando la API no está disponible
  const mock = [
    { id_cliente: 1, nombre: 'Vladimir Alba',   telefono: '3114831846', categoria: 'prospecto',   estado: 'activo',   fuente: 'manual' },
    { id_cliente: 2, nombre: 'Carlos Gomez',    telefono: '3201234567', categoria: 'prospecto',   estado: 'activo',   fuente: 'VCF' },
    { id_cliente: 3, nombre: 'Maria Lopez',     telefono: '3109876543', categoria: 'prospecto',   estado: 'activo',   fuente: 'VCF' },
    { id_cliente: 4, nombre: 'Pedro Castillo',  telefono: '3154445566', categoria: 'prioritario', estado: 'activo',   fuente: 'manual' },
    { id_cliente: 5, nombre: 'Patricia Mora',   telefono: '3056667788', categoria: 'inactivo',    estado: 'inactivo', fuente: 'manual' },
  ];
  state.clientes = mock;
  animarNumero('stat-total',     20);
  animarNumero('stat-activos',   18);
  animarNumero('stat-inactivos', 2);
  animarNumero('stat-clientes',  7);
  animarNumero('stat-prospectos',8);
  animarNumero('stat-priorit',   3);
  renderTablaRecientes(mock);
}

// ============================================================
//  CONTACTOS
// ============================================================
async function cargarContactos() {
  const tbody = document.getElementById('tbody-contactos');
  if (tbody) tbody.innerHTML = `<tr><td colspan="7" style="text-align:center;padding:30px"><div class="spinner"></div></td></tr>`;

  try {
    const res = await fetch(`${API}/clientes`);
    const data = await res.json();
    state.clientes = data;
  } catch {
    if (!state.clientes.length) mostrarMockDashboard();
  }
  state.paginaActual = 1;
  renderTablaContactos();
}

function renderTablaContactos() {
  let lista = [...state.clientes];

  if (state.filtroTexto) {
    const q = state.filtroTexto.toLowerCase();
    lista = lista.filter(c =>
      c.nombre.toLowerCase().includes(q) ||
      c.telefono.includes(q) ||
      (c.correo || '').toLowerCase().includes(q)
    );
  }

  if (state.filtroCategoria) lista = lista.filter(c => c.categoria === state.filtroCategoria);
  if (state.filtroEstado)    lista = lista.filter(c => c.estado === state.filtroEstado);

  const total  = lista.length;
  const inicio = (state.paginaActual - 1) * state.porPagina;
  const pagina = lista.slice(inicio, inicio + state.porPagina);

  const tbody = document.getElementById('tbody-contactos');
  if (!tbody) return;

  if (!pagina.length) {
    tbody.innerHTML = `<tr><td colspan="7"><div class="empty-state"><span class="empty-icon">🔍</span><p>No se encontraron contactos con ese filtro.</p></div></td></tr>`;
  } else {
    tbody.innerHTML = pagina.map(c => `
      <tr onclick="abrirDetalle(${c.id_cliente})">
        <td class="td-name">${escHtml(c.nombre)}</td>
        <td class="td-phone">${c.telefono}</td>
        <td class="td-email">${escHtml(c.correo || '—')}</td>
        <td><span class="badge badge-${c.categoria}">${c.categoria}</span></td>
        <td><span class="badge badge-${c.estado === 'activo' ? 'activo' : 'inact'}">${c.estado}</span></td>
        <td><span class="badge badge-${c.fuente === 'VCF' ? 'vcf' : 'manual'}">${c.fuente}</span></td>
        <td>
          <div class="td-actions">
            <button class="btn btn-sm btn-secondary" onclick="event.stopPropagation(); abrirEdicion(${c.id_cliente})">✏️</button>
            <button class="btn btn-sm btn-danger"    onclick="event.stopPropagation(); confirmarEliminar(${c.id_cliente})">🗑️</button>
          </div>
        </td>
      </tr>
    `).join('');
  }

  // Paginación
  renderPaginacion(total);
}

function renderPaginacion(total) {
  const totalPag = Math.ceil(total / state.porPagina);
  const info = document.getElementById('pag-info');
  const ctrl = document.getElementById('pag-controles');

  if (info) {
    const desde = total === 0 ? 0 : (state.paginaActual - 1) * state.porPagina + 1;
    const hasta = Math.min(state.paginaActual * state.porPagina, total);
    info.textContent = `Mostrando ${desde}–${hasta} de ${total} contactos`;
  }

  if (!ctrl) return;
  ctrl.innerHTML = '';

  const addBtn = (label, pag, disabled = false, active = false) => {
    const b = document.createElement('button');
    b.className = `page-btn${active ? ' active' : ''}`;
    b.textContent = label;
    b.disabled = disabled;
    b.addEventListener('click', () => { state.paginaActual = pag; renderTablaContactos(); });
    ctrl.appendChild(b);
  };

  addBtn('‹', state.paginaActual - 1, state.paginaActual === 1);
  for (let i = 1; i <= totalPag; i++) {
    if (totalPag <= 7 || Math.abs(i - state.paginaActual) <= 2 || i === 1 || i === totalPag) {
      addBtn(i, i, false, i === state.paginaActual);
    }
  }
  addBtn('›', state.paginaActual + 1, state.paginaActual === totalPag || totalPag === 0);
}

// ============================================================
//  FILTROS
// ============================================================
function initFiltros() {
  const searchInput = document.getElementById('filtro-texto');
  const catSelect   = document.getElementById('filtro-categoria');
  const estSelect   = document.getElementById('filtro-estado');

  searchInput?.addEventListener('input', e => {
    state.filtroTexto = e.target.value;
    state.paginaActual = 1;
    renderTablaContactos();
  });

  catSelect?.addEventListener('change', e => {
    state.filtroCategoria = e.target.value;
    state.paginaActual = 1;
    renderTablaContactos();
  });

  estSelect?.addEventListener('change', e => {
    state.filtroEstado = e.target.value;
    state.paginaActual = 1;
    renderTablaContactos();
  });

  document.getElementById('btn-limpiar-filtros')?.addEventListener('click', () => {
    state.filtroTexto = '';
    state.filtroCategoria = '';
    state.filtroEstado = '';
    state.paginaActual = 1;
    if (searchInput) searchInput.value = '';
    if (catSelect)   catSelect.value = '';
    if (estSelect)   estSelect.value = '';
    renderTablaContactos();
  });
}

// ============================================================
//  MODALES
// ============================================================
function initModales() {
  // Abrir modal nuevo cliente
  document.getElementById('btn-nuevo-cliente')?.addEventListener('click', () => abrirFormulario());
  document.getElementById('btn-nuevo-cliente-2')?.addEventListener('click', () => {
    navegarA('contactos');
    setTimeout(() => abrirFormulario(), 100);
  });

  // Cerrar modales con X o clic en overlay
  document.querySelectorAll('.modal-overlay').forEach(overlay => {
    overlay.addEventListener('click', e => {
      if (e.target === overlay) cerrarModal(overlay.id);
    });
  });

  document.querySelectorAll('.modal-close').forEach(btn => {
    btn.addEventListener('click', () => {
      const overlay = btn.closest('.modal-overlay');
      if (overlay) cerrarModal(overlay.id);
    });
  });

  // Submit formulario cliente
  document.getElementById('form-cliente')?.addEventListener('submit', guardarCliente);
}

function abrirModal(id) {
  document.getElementById(id)?.classList.add('open');
}

function cerrarModal(id) {
  document.getElementById(id)?.classList.remove('open');
}

function abrirFormulario(cliente = null) {
  const titulo  = document.getElementById('modal-cliente-title');
  const form    = document.getElementById('form-cliente');
  state.modoEdicion = !!cliente;

  if (titulo) titulo.textContent = cliente ? 'Editar Contacto' : 'Nuevo Contacto';
  if (form) form.reset();

  if (cliente) {
    document.getElementById('f-nombre').value   = cliente.nombre   || '';
    document.getElementById('f-telefono').value = cliente.telefono || '';
    document.getElementById('f-correo').value   = cliente.correo   || '';
    document.getElementById('f-categoria').value= cliente.categoria|| '';
    document.getElementById('f-estado').value   = cliente.estado   || '';
    document.getElementById('f-fuente').value   = cliente.fuente   || '';
    document.getElementById('f-id').value       = cliente.id_cliente;
    const fechaInput = document.getElementById('f-fecha');
    if (fechaInput && cliente.fecha_ingreso) fechaInput.value = cliente.fecha_ingreso.split('T')[0];
  } else {
    const fechaHoy = new Date().toISOString().split('T')[0];
    const fechaInput = document.getElementById('f-fecha');
    if (fechaInput) fechaInput.value = fechaHoy;
    document.getElementById('f-id').value = '';
  }

  limpiarErrores();
  abrirModal('modal-cliente');
}

function abrirEdicion(id) {
  const cliente = state.clientes.find(c => c.id_cliente === id);
  if (cliente) abrirFormulario(cliente);
}

async function guardarCliente(e) {
  e.preventDefault();
  if (!validarFormulario()) return;

  const id       = document.getElementById('f-id').value;
  const payload  = {
    nombre:        document.getElementById('f-nombre').value.trim(),
    telefono:      document.getElementById('f-telefono').value.trim(),
    correo:        document.getElementById('f-correo').value.trim(),
    categoria:     document.getElementById('f-categoria').value,
    estado:        document.getElementById('f-estado').value,
    fuente:        document.getElementById('f-fuente').value,
    fecha_ingreso: document.getElementById('f-fecha').value,
  };

  const btnGuardar = document.getElementById('btn-guardar-cliente');
  if (btnGuardar) {
    btnGuardar.disabled = true;
    btnGuardar.innerHTML = '<div class="spinner"></div> Guardando...';
  }

  try {
    const url    = id ? `${API}/clientes/${id}` : `${API}/clientes`;
    const method = id ? 'PUT' : 'POST';
    const res    = await fetch(url, {
      method,
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(payload),
    });

    if (res.ok) {
      cerrarModal('modal-cliente');
      mostrarToast(id ? '✅ Contacto actualizado' : '✅ Contacto registrado', 'success');
      mostrarBannerCobol('success', id ? 'ACTUALIZAR-CLIENTE ejecutado — registro actualizado en MySQL' : 'REGISTRAR-CLIENTE ejecutado — registro guardado en MySQL');
      cargarContactos();
      cargarDashboard();
    } else {
      const err = await res.json();
      mostrarToast(`❌ Error: ${err.message || 'Error al guardar'}`, 'error');
      mostrarBannerCobol('error', `Error COBOL: ${err.message || 'verificar log'}`);
    }
  } catch {
    // Modo demo: simular guardado
    cerrarModal('modal-cliente');
    mostrarToast('⚠️ API no disponible — modo demo', 'warning');
    mostrarBannerCobol('error', 'API Bridge no disponible — verificar puerto 5000');
  } finally {
    if (btnGuardar) {
      btnGuardar.disabled = false;
      btnGuardar.innerHTML = 'Guardar';
    }
  }
}

function validarFormulario() {
  limpiarErrores();
  let ok = true;

  const nombre   = document.getElementById('f-nombre');
  const telefono = document.getElementById('f-telefono');
  const correo   = document.getElementById('f-correo');

  if (!nombre?.value.trim()) {
    mostrarError('f-nombre', 'El nombre es obligatorio');
    ok = false;
  }

  if (!telefono?.value.trim()) {
    mostrarError('f-telefono', 'El teléfono es obligatorio');
    ok = false;
  } else if (!/^\d{7,15}$/.test(telefono.value.trim())) {
    mostrarError('f-telefono', 'Solo dígitos, entre 7 y 15 caracteres');
    ok = false;
  }

  if (correo?.value.trim() && !/^[^\s@]+@[^\s@]+\.[^\s@]+$/.test(correo.value.trim())) {
    mostrarError('f-correo', 'Correo con formato inválido');
    ok = false;
  }

  return ok;
}

function mostrarError(fieldId, mensaje) {
  const field = document.getElementById(fieldId);
  if (field) {
    field.classList.add('error');
    const err = document.createElement('div');
    err.className = 'field-error';
    err.textContent = mensaje;
    field.parentNode.appendChild(err);
  }
}

function limpiarErrores() {
  document.querySelectorAll('.field-error').forEach(e => e.remove());
  document.querySelectorAll('input.error').forEach(e => e.classList.remove('error'));
}

function confirmarEliminar(id) {
  const cliente = state.clientes.find(c => c.id_cliente === id);
  if (!cliente) return;
  const nombre = document.getElementById('confirm-nombre');
  if (nombre) nombre.textContent = cliente.nombre;
  document.getElementById('btn-confirmar-eliminar').dataset.id = id;
  abrirModal('modal-confirmar');
}

document.addEventListener('click', async e => {
  if (e.target.id === 'btn-confirmar-eliminar') {
    const id  = e.target.dataset.id;
    const btn = e.target;
    btn.disabled = true;
    btn.textContent = 'Eliminando...';
    try {
      const res = await fetch(`${API}/clientes/${id}`, { method: 'DELETE' });
      if (res.ok) {
        cerrarModal('modal-confirmar');
        mostrarToast('🗑️ Contacto eliminado', 'info');
        cargarContactos();
        cargarDashboard();
      } else throw new Error();
    } catch {
      cerrarModal('modal-confirmar');
      mostrarToast('⚠️ No se pudo eliminar — modo demo', 'warning');
    } finally {
      btn.disabled = false;
      btn.textContent = 'Eliminar';
    }
  }
});

// ============================================================
//  DETALLE CLIENTE
// ============================================================
async function abrirDetalle(id) {
  const cliente = state.clientes.find(c => c.id_cliente === id);
  if (!cliente) return;
  state.clienteSeleccionado = cliente;

  // Llenar datos
  document.getElementById('det-nombre').textContent    = cliente.nombre;
  document.getElementById('det-telefono').textContent  = cliente.telefono;
  document.getElementById('det-correo').textContent    = cliente.correo || '—';
  document.getElementById('det-fecha').textContent     = cliente.fecha_ingreso?.split('T')[0] || '—';
  document.getElementById('det-fuente').textContent    = cliente.fuente;

  const catEl = document.getElementById('det-categoria');
  if (catEl) catEl.innerHTML = `<span class="badge badge-${cliente.categoria}">${cliente.categoria}</span>`;

  const estEl = document.getElementById('det-estado');
  if (estEl) estEl.innerHTML = `<span class="badge badge-${cliente.estado === 'activo' ? 'activo' : 'inact'}">${cliente.estado}</span>`;

  // Historial
  const timeline = document.getElementById('det-timeline');
  if (timeline) {
    timeline.innerHTML = `<div style="text-align:center;padding:20px"><div class="spinner"></div></div>`;
  }

  try {
    const res = await fetch(`${API}/clientes/${id}/interacciones`);
    const interacciones = await res.json();
    renderTimeline(timeline, interacciones);
  } catch {
    // Datos mock
    const mock = [
      { tipo: 'llamada',  nota: 'Primera llamada de contacto', fecha: '2026-03-21', canal: 'telefono' },
      { tipo: 'whatsapp', nota: 'Envío de información del producto', fecha: '2026-03-22', canal: 'whatsapp' },
    ];
    renderTimeline(timeline, mock);
  }

  abrirModal('modal-detalle');
}

function renderTimeline(container, interacciones) {
  if (!container) return;
  if (!interacciones.length) {
    container.innerHTML = `<div class="empty-state"><span class="empty-icon">📭</span><p>Sin interacciones registradas.</p></div>`;
    return;
  }

  const iconos = { llamada: '📞', whatsapp: '💬', email: '✉️' };

  container.innerHTML = interacciones.map(i => `
    <div class="timeline-item">
      <div class="timeline-dot dot-${i.tipo}">${iconos[i.tipo] || '📌'}</div>
      <div class="timeline-content">
        <div class="timeline-meta">
          <span class="timeline-type">${i.tipo}</span>
          <span class="timeline-date">${i.fecha?.split('T')[0] || ''}</span>
        </div>
        <div class="timeline-nota">${escHtml(i.nota || '')}</div>
        <div class="timeline-canal">📡 canal: ${i.canal || '—'}</div>
      </div>
    </div>
  `).join('');
}

// ============================================================
//  HISTORIAL GENERAL
// ============================================================
async function cargarHistorial() {
  const container = document.getElementById('historial-timeline');
  if (container) container.innerHTML = `<div style="text-align:center;padding:30px"><div class="spinner"></div></div>`;

  try {
    const res = await fetch(`${API}/interacciones`);
    const data = await res.json();
    state.interacciones = data;
    renderHistorialCompleto(data);
  } catch {
    const mock = [
      { tipo: 'llamada',  nota: 'Interesado en el sistema VladCRM', fecha: '2026-03-21', canal: 'telefono',  nombre_cliente: 'Vladimir Alba' },
      { tipo: 'whatsapp', nota: 'Envié información del producto',    fecha: '2026-03-21', canal: 'whatsapp', nombre_cliente: 'Vladimir Alba' },
      { tipo: 'email',    nota: 'Confirmó interés en compra',        fecha: '2026-03-22', canal: 'email',    nombre_cliente: 'Vladimir Alba' },
      { tipo: 'llamada',  nota: 'Primer contacto vía importación VCF', fecha: '2026-03-22', canal: 'telefono', nombre_cliente: 'Carlos Gomez' },
      { tipo: 'whatsapp', nota: 'Se presentó por referido',          fecha: '2026-03-22', canal: 'whatsapp', nombre_cliente: 'Maria Lopez' },
    ];
    state.interacciones = mock;
    renderHistorialCompleto(mock);
  }
}

function renderHistorialCompleto(data) {
  const container = document.getElementById('historial-timeline');
  if (!container) return;

  const tipo = document.getElementById('filtro-tipo-hist')?.value || '';
  const lista = tipo ? data.filter(i => i.tipo === tipo) : data;

  const iconos = { llamada: '📞', whatsapp: '💬', email: '✉️' };

  if (!lista.length) {
    container.innerHTML = `<div class="empty-state"><span class="empty-icon">📭</span><p>Sin interacciones.</p></div>`;
    return;
  }

  container.innerHTML = lista.map(i => `
    <div class="timeline-item">
      <div class="timeline-dot dot-${i.tipo}">${iconos[i.tipo] || '📌'}</div>
      <div class="timeline-content">
        <div class="timeline-meta">
          <span class="timeline-type">${i.tipo}</span>
          ${i.nombre_cliente ? `<span class="badge badge-prospecto" style="font-size:10px">${escHtml(i.nombre_cliente)}</span>` : ''}
          <span class="timeline-date">${i.fecha?.split('T')[0] || ''}</span>
        </div>
        <div class="timeline-nota">${escHtml(i.nota || '')}</div>
        <div class="timeline-canal">📡 ${i.canal || '—'}</div>
      </div>
    </div>
  `).join('');
}

document.addEventListener('change', e => {
  if (e.target.id === 'filtro-tipo-hist') renderHistorialCompleto(state.interacciones);
});

// ============================================================
//  VCF — IMPORTAR / EXPORTAR
// ============================================================
function initVCF() {
  // IMPORTAR
  const dropzone = document.getElementById('vcf-dropzone');
  const fileInput = document.getElementById('vcf-file-input');
  const btnImportar = document.getElementById('btn-importar-vcf');

  dropzone?.addEventListener('click', () => fileInput?.click());

  dropzone?.addEventListener('dragover', e => {
    e.preventDefault();
    dropzone.style.borderColor = 'var(--accent)';
    dropzone.style.background  = 'var(--accent-dim)';
  });

  dropzone?.addEventListener('dragleave', () => {
    dropzone.style.borderColor = '';
    dropzone.style.background  = '';
  });

  dropzone?.addEventListener('drop', e => {
    e.preventDefault();
    dropzone.style.borderColor = '';
    dropzone.style.background  = '';
    const file = e.dataTransfer.files[0];
    if (file) seleccionarArchivoVCF(file);
  });

  fileInput?.addEventListener('change', e => {
    const file = e.target.files[0];
    if (file) seleccionarArchivoVCF(file);
  });

  btnImportar?.addEventListener('click', ejecutarImportacion);

  // EXPORTAR
  document.getElementById('btn-exportar-vcf')?.addEventListener('click', ejecutarExportacion);
}

let archivoVCFSeleccionado = null;

function seleccionarArchivoVCF(file) {
  if (!file.name.toLowerCase().endsWith('.vcf')) {
    mostrarToast('❌ Solo se aceptan archivos .vcf', 'error');
    return;
  }
  archivoVCFSeleccionado = file;
  const dropzone = document.getElementById('vcf-dropzone');
  if (dropzone) {
    dropzone.innerHTML = `
      <div style="font-size:28px;margin-bottom:8px">📄</div>
      <div style="font-weight:700;color:var(--accent)">${escHtml(file.name)}</div>
      <div style="font-size:11px;color:var(--text-muted);margin-top:4px">${(file.size / 1024).toFixed(1)} KB — listo para importar</div>
    `;
  }
  const btnImportar = document.getElementById('btn-importar-vcf');
  if (btnImportar) btnImportar.disabled = false;
}

async function ejecutarImportacion() {
  if (!archivoVCFSeleccionado) return;

  const btn = document.getElementById('btn-importar-vcf');
  const logBox = document.getElementById('log-importar');

  if (btn) { btn.disabled = true; btn.innerHTML = '<div class="spinner"></div> Importando...'; }
  if (logBox) { logBox.classList.add('visible'); logBox.innerHTML = '<span class="log-line-info">▶ Invocando COBOL IMPORTAR-VCF...</span>'; }

  try {
    const formData = new FormData();
    formData.append('vcf', archivoVCFSeleccionado);

    const res  = await fetch(`${API}/importar-vcf`, { method: 'POST', body: formData });
    const data = await res.json();

    if (logBox) {
      logBox.innerHTML = `
        <div class="log-line-ok">✔ Procesados: ${data.procesados ?? '—'}</div>
        <div class="log-line-warn">⚠ Omitidos (duplicados): ${data.omitidos ?? '—'}</div>
        <div class="log-line-err">✖ Errores: ${data.errores ?? '—'}</div>
        <div class="log-line-info">▶ COBOL IMPORTAR-VCF finalizado</div>
      `;
    }
    mostrarToast(`✅ VCF importado — ${data.procesados} contactos`, 'success');
    mostrarBannerCobol('success', `IMPORTAR-VCF: ${data.procesados} procesados, ${data.omitidos} omitidos`);
    cargarContactos();

  } catch {
    if (logBox) {
      logBox.innerHTML = `
        <div class="log-line-info">▶ Modo demo — API no disponible</div>
        <div class="log-line-ok">✔ Procesados: 3 (simulado)</div>
        <div class="log-line-warn">⚠ Omitidos: 1 (simulado)</div>
        <div class="log-line-err">✖ Errores: 0</div>
        <div class="log-line-info">▶ Para resultados reales activa la API en :5000</div>
      `;
    }
    mostrarToast('⚠️ API no disponible — resultado simulado', 'warning');
  } finally {
    if (btn) { btn.disabled = false; btn.innerHTML = '📥 Importar VCF'; }
  }
}

async function ejecutarExportacion() {
  const btn    = document.getElementById('btn-exportar-vcf');
  const logBox = document.getElementById('log-exportar');

  if (btn) { btn.disabled = true; btn.innerHTML = '<div class="spinner"></div> Generando VCF...'; }
  if (logBox) { logBox.classList.add('visible'); logBox.innerHTML = '<span class="log-line-info">▶ Invocando COBOL EXPORTAR-VCF...</span>'; }

  try {
    const res = await fetch(`${API}/exportar-vcf`);
    if (!res.ok) throw new Error();

    const blob     = await res.blob();
    const fecha    = new Date().toISOString().split('T')[0].replace(/-/g, '');
    const filename = `contactos_${fecha}.vcf`;
    const url      = URL.createObjectURL(blob);
    const a        = document.createElement('a');
    a.href = url; a.download = filename; a.click();
    URL.revokeObjectURL(url);

    if (logBox) {
      logBox.innerHTML = `
        <div class="log-line-ok">✔ VCF generado: ${filename}</div>
        <div class="log-line-info">▶ COBOL EXPORTAR-VCF finalizado</div>
        <div class="log-line-ok">▼ Descarga iniciada</div>
      `;
    }
    mostrarToast(`📥 Descargando ${filename}`, 'success');
    mostrarBannerCobol('success', `EXPORTAR-VCF ejecutado — archivo ${filename} listo`);

  } catch {
    if (logBox) {
      logBox.innerHTML = `
        <div class="log-line-info">▶ Modo demo — API no disponible</div>
        <div class="log-line-warn">⚠ Para exportar activa la API en :5000</div>
      `;
    }
    mostrarToast('⚠️ API no disponible — activa el API Bridge', 'warning');
    mostrarBannerCobol('error', 'API Bridge offline — EXPORTAR-VCF no ejecutado');
  } finally {
    if (btn) { btn.disabled = false; btn.innerHTML = '📤 Exportar VCF'; }
  }
}

// ============================================================
//  BANNER COBOL
// ============================================================
function mostrarBannerCobol(tipo, mensaje) {
  const banner = document.getElementById('cobol-banner');
  if (!banner) return;
  banner.className = `cobol-banner visible ${tipo}`;
  banner.innerHTML = `
    <span>${tipo === 'success' ? '⚡' : '❌'}</span>
    <span style="font-family:var(--font-mono);font-size:12px">${escHtml(mensaje)}</span>
    <button onclick="this.parentElement.classList.remove('visible')" style="margin-left:auto;background:none;border:none;cursor:pointer;color:inherit;font-size:16px">×</button>
  `;
  setTimeout(() => banner.classList.remove('visible'), 6000);
}

// ============================================================
//  TOASTS
// ============================================================
function mostrarToast(mensaje, tipo = 'info') {
  const container = document.getElementById('toast-container');
  if (!container) return;

  const toast = document.createElement('div');
  toast.className = `toast ${tipo}`;
  toast.textContent = mensaje;
  container.appendChild(toast);

  setTimeout(() => {
    toast.classList.add('removing');
    setTimeout(() => toast.remove(), 300);
  }, 3500);
}

// ============================================================
//  MENÚ MÓVIL
// ============================================================
function initMenuMovil() {
  document.getElementById('hamburger')?.addEventListener('click', () => {
    document.querySelector('.sidebar')?.classList.toggle('open');
  });
}

// ============================================================
//  UTILS
// ============================================================
function escHtml(str) {
  return String(str)
    .replace(/&/g,'&amp;')
    .replace(/</g,'&lt;')
    .replace(/>/g,'&gt;')
    .replace(/"/g,'&quot;');
}
