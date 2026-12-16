--!strict
--[[
	SistemaBusqueda.luau

	Biblioteca de almacenamiento y búsqueda de registros en memoria.
	Escrita en Luau puro, sin dependencias de la API de Roblox.

	Funcionalidades:
	  * Validación de registros contra un esquema
	  * Índice invertido para búsqueda de texto completo
	  * Índices ordenados con búsqueda binaria para rangos
	  * Búsqueda difusa (distancia de Damerau-Levenshtein)
	  * Filtros combinables, ordenación y paginación
	  * Agregaciones y agrupaciones
	  * Caché LRU de consultas
	  * Batería de pruebas integrada
]]

----------------------------------------------------------------------
-- 1. Tipos
----------------------------------------------------------------------

export type Valor = string | number | boolean

export type Registro = {
	id: number,
	campos: { [string]: Valor },
}

export type TipoCampo = "string" | "number" | "boolean"

export type DefinicionCampo = {
	tipo: TipoCampo,
	obligatorio: boolean?,
	textual: boolean?, -- se incluye en el índice invertido
	ordenado: boolean?, -- se mantiene un índice ordenado
}

export type Esquema = { [string]: DefinicionCampo }

export type Operador =
	"igual"
	| "distinto"
	| "mayor"
	| "mayorIgual"
	| "menor"
	| "menorIgual"
	| "contiene"
	| "empiezaPor"
	| "en"

export type Filtro = {
	campo: string,
	operador: Operador,
	valor: any,
}

export type Orden = {
	campo: string,
	descendente: boolean?,
}

export type Consulta = {
	texto: string?,
	difusa: boolean?,
	filtros: { Filtro }?,
	orden: { Orden }?,
	pagina: number?,
	porPagina: number?,
}

export type Resultado = {
	registro: Registro,
	puntuacion: number,
}

export type Pagina = {
	resultados: { Resultado },
	total: number,
	pagina: number,
	totalPaginas: number,
	desdeCache: boolean,
}

export type Estadisticas = {
	registros: number,
	terminos: number,
	consultas: number,
	aciertosCache: number,
}

----------------------------------------------------------------------
-- 2. Utilidades de texto y comparación
----------------------------------------------------------------------

local Texto = {}

local SUSTITUCIONES: { [string]: string } = {
	["á"] = "a", ["é"] = "e", ["í"] = "i", ["ó"] = "o", ["ú"] = "u",
	["Á"] = "a", ["É"] = "e", ["Í"] = "i", ["Ó"] = "o", ["Ú"] = "u",
	["ü"] = "u", ["Ü"] = "u", ["ñ"] = "n", ["Ñ"] = "n",
}

local PALABRAS_VACIAS: { [string]: boolean } = {
	["a"] = true, ["al"] = true, ["con"] = true, ["de"] = true,
	["del"] = true, ["el"] = true, ["en"] = true, ["la"] = true,
	["las"] = true, ["los"] = true, ["para"] = true, ["por"] = true,
	["un"] = true, ["una"] = true, ["y"] = true,
}

-- Convierte a minúsculas y elimina tildes.
function Texto.normalizar(cadena: string): string
	local resultado = cadena
	for original, sustituto in SUSTITUCIONES do
		resultado = string.gsub(resultado, original, sustituto)
	end
	return string.lower(resultado)
end

-- Divide una cadena en términos significativos.
function Texto.tokenizar(cadena: string): { string }
	local terminos: { string } = {}
	for palabra in string.gmatch(Texto.normalizar(cadena), "%w+") do
		if not PALABRAS_VACIAS[palabra] then
			table.insert(terminos, palabra)
		end
	end
	return terminos
end

-- Distancia de edición con transposiciones adyacentes.
function Texto.distancia(a: string, b: string): number
	if a == b then
		return 0
	end

	local largoA, largoB = #a, #b
	if largoA == 0 then
		return largoB
	end
	if largoB == 0 then
		return largoA
	end

	local matriz: { { number } } = {}
	for i = 0, largoA do
		matriz[i] = { [0] = i }
	end
	for j = 0, largoB do
		matriz[0][j] = j
	end

	for i = 1, largoA do
		local letraA = string.sub(a, i, i)
		for j = 1, largoB do
			local letraB = string.sub(b, j, j)
			local coste = if letraA == letraB then 0 else 1

			local mejor = math.min(
				matriz[i - 1][j] + 1,
				matriz[i][j - 1] + 1,
				matriz[i - 1][j - 1] + coste
			)

			local transpuesta = i > 1
				and j > 1
				and letraA == string.sub(b, j - 1, j - 1)
				and letraB == string.sub(a, i - 1, i - 1)

			if transpuesta then
				mejor = math.min(mejor, matriz[i - 2][j - 2] + 1)
			end

			matriz[i][j] = mejor
		end
	end

	return matriz[largoA][largoB]
end

-- Tolerancia de errores según la longitud del término.
function Texto.tolerancia(termino: string): number
	if #termino <= 3 then
		return 0
	elseif #termino <= 6 then
		return 1
	end
	return 2
end

local function comparar(a: any, b: any): number
	if a == b then
		return 0
	end
	-- Los valores ausentes se colocan al final.
	if a == nil then
		return 1
	end
	if b == nil then
		return -1
	end
	if type(a) == "boolean" then
		a = if a then 1 else 0
		b = if b then 1 else 0
	elseif type(a) == "string" then
		a = Texto.normalizar(a)
		b = Texto.normalizar(b)
		if a == b then
			return 0
		end
	end
	return if a < b then -1 else 1
end

----------------------------------------------------------------------
-- 3. Caché LRU
----------------------------------------------------------------------

local CacheLRU = {}
CacheLRU.__index = CacheLRU

export type CacheLRU = typeof(setmetatable(
	{} :: {
		capacidad: number,
		datos: { [string]: any },
		orden: { string },
	},
	CacheLRU
))

function CacheLRU.nueva(capacidad: number): CacheLRU
	assert(capacidad > 0, "La capacidad debe ser positiva")
	return setmetatable({
		capacidad = capacidad,
		datos = {},
		orden = {},
	}, CacheLRU)
end

function CacheLRU.obtener(self: CacheLRU, clave: string): any
	local valor = self.datos[clave]
	if valor == nil then
		return nil
	end

	local posicion = table.find(self.orden, clave)
	if posicion then
		table.remove(self.orden, posicion)
		table.insert(self.orden, clave)
	end
	return valor
end

function CacheLRU.guardar(self: CacheLRU, clave: string, valor: any)
	if self.datos[clave] == nil then
		if #self.orden >= self.capacidad then
			local antigua = table.remove(self.orden, 1)
			if antigua then
				self.datos[antigua] = nil
			end
		end
		table.insert(self.orden, clave)
	end
	self.datos[clave] = valor
end

function CacheLRU.vaciar(self: CacheLRU)
	table.clear(self.datos)
	table.clear(self.orden)
end

----------------------------------------------------------------------
-- 4. Índice invertido
----------------------------------------------------------------------

local IndiceInvertido = {}
IndiceInvertido.__index = IndiceInvertido

export type IndiceInvertido = typeof(setmetatable(
	{} :: {
		terminos: { [string]: { [number]: number } },
	},
	IndiceInvertido
))

function IndiceInvertido.nuevo(): IndiceInvertido
	return setmetatable({ terminos = {} }, IndiceInvertido)
end

function IndiceInvertido.agregar(self: IndiceInvertido, id: number, contenido: string)
	for _, termino in Texto.tokenizar(contenido) do
		local entradas = self.terminos[termino]
		if not entradas then
			entradas = {}
			self.terminos[termino] = entradas
		end
		entradas[id] = (entradas[id] or 0) + 1
	end
end

function IndiceInvertido.quitar(self: IndiceInvertido, id: number, contenido: string)
	for _, termino in Texto.tokenizar(contenido) do
		local entradas = self.terminos[termino]
		if entradas then
			entradas[id] = nil
			if next(entradas) == nil then
				self.terminos[termino] = nil
			end
		end
	end
end

-- Devuelve los términos indexados compatibles con el buscado y su peso.
function IndiceInvertido.expandir(
	self: IndiceInvertido,
	buscado: string,
	difusa: boolean
): { [string]: number }
	local coincidencias: { [string]: number } = {}

	if self.terminos[buscado] then
		coincidencias[buscado] = 1
	end

	if not difusa then
		return coincidencias
	end

	local tolerancia = Texto.tolerancia(buscado)
	for termino in self.terminos do
		if termino == buscado then
			continue
		end
		if string.sub(termino, 1, #buscado) == buscado then
			coincidencias[termino] = 0.75
		elseif math.abs(#termino - #buscado) <= tolerancia then
			local distancia = Texto.distancia(buscado, termino)
			if distancia <= tolerancia then
				coincidencias[termino] = 1 / (1 + distancia)
			end
		end
	end

	return coincidencias
end

-- Puntúa los registros. Todos los términos deben aparecer (operador Y).
function IndiceInvertido.buscar(
	self: IndiceInvertido,
	consulta: string,
	totalRegistros: number,
	difusa: boolean
): { [number]: number }
	local acumulado: { [number]: number }? = nil

	for _, buscado in Texto.tokenizar(consulta) do
		local parcial: { [number]: number } = {}

		for termino, peso in self:expandir(buscado, difusa) do
			local entradas = self.terminos[termino]
			local frecuenciaDocumentos = 0
			for _ in entradas do
				frecuenciaDocumentos += 1
			end

			-- Los términos poco frecuentes aportan más relevancia.
			local rareza = math.log(1 + totalRegistros / frecuenciaDocumentos)
			for id, apariciones in entradas do
				local puntos = peso * rareza * (1 + math.log(apariciones))
				parcial[id] = math.max(parcial[id] or 0, puntos)
			end
		end

		if acumulado == nil then
			acumulado = parcial
		else
			local interseccion: { [number]: number } = {}
			for id, puntos in acumulado do
				if parcial[id] then
					interseccion[id] = puntos + parcial[id]
				end
			end
			acumulado = interseccion
		end
	end

	return acumulado or {}
end

----------------------------------------------------------------------
-- 5. Índice ordenado
----------------------------------------------------------------------

local IndiceOrdenado = {}
IndiceOrdenado.__index = IndiceOrdenado

export type Entrada = { valor: any, id: number }

export type IndiceOrdenado = typeof(setmetatable(
	{} :: {
		entradas: { Entrada },
	},
	IndiceOrdenado
))

function IndiceOrdenado.nuevo(): IndiceOrdenado
	return setmetatable({ entradas = {} }, IndiceOrdenado)
end

-- Primera posición cuyo valor es >= (o > si es estricto) al indicado.
function IndiceOrdenado.limite(self: IndiceOrdenado, valor: any, estricto: boolean): number
	local bajo, alto = 1, #self.entradas + 1
	while bajo < alto do
		local medio = (bajo + alto) // 2
		local resultado = comparar(self.entradas[medio].valor, valor)
		if resultado < 0 or (estricto and resultado == 0) then
			bajo = medio + 1
		else
			alto = medio
		end
	end
	return bajo
end

function IndiceOrdenado.agregar(self: IndiceOrdenado, valor: any, id: number)
	local posicion = self:limite(valor, true)
	table.insert(self.entradas, posicion, { valor = valor, id = id })
end

function IndiceOrdenado.quitar(self: IndiceOrdenado, valor: any, id: number)
	local posicion = self:limite(valor, false)
	while posicion <= #self.entradas do
		local entrada = self.entradas[posicion]
		if comparar(entrada.valor, valor) ~= 0 then
			break
		end
		if entrada.id == id then
			table.remove(self.entradas, posicion)
			return
		end
		posicion += 1
	end
end

-- Devuelve el conjunto de identificadores que satisface un operador de rango.
function IndiceOrdenado.rango(
	self: IndiceOrdenado,
	operador: Operador,
	valor: any
): { [number]: boolean }
	local desde, hasta = 1, #self.entradas

	if operador == "igual" then
		desde = self:limite(valor, false)
		hasta = self:limite(valor, true) - 1
	elseif operador == "mayor" then
		desde = self:limite(valor, true)
	elseif operador == "mayorIgual" then
		desde = self:limite(valor, false)
	elseif operador == "menor" then
		hasta = self:limite(valor, false) - 1
	elseif operador == "menorIgual" then
		hasta = self:limite(valor, true) - 1
	else
		error(`El operador {operador} no admite rangos`)
	end

	local conjunto: { [number]: boolean } = {}
	for i = desde, hasta do
		conjunto[self.entradas[i].id] = true
	end
	return conjunto
end

----------------------------------------------------------------------
-- 6. Evaluación de filtros
----------------------------------------------------------------------

local Evaluadores: { [string]: (actual: any, esperado: any) -> boolean } = {
	igual = function(actual, esperado)
		return comparar(actual, esperado) == 0
	end,
	distinto = function(actual, esperado)
		return comparar(actual, esperado) ~= 0
	end,
	mayor = function(actual, esperado)
		return actual ~= nil and comparar(actual, esperado) > 0
	end,
	mayorIgual = function(actual, esperado)
		return actual ~= nil and comparar(actual, esperado) >= 0
	end,
	menor = function(actual, esperado)
		return actual ~= nil and comparar(actual, esperado) < 0
	end,
	menorIgual = function(actual, esperado)
		return actual ~= nil and comparar(actual, esperado) <= 0
	end,
	contiene = function(actual, esperado)
		if type(actual) ~= "string" then
			return false
		end
		local aguja = Texto.normalizar(esperado)
		return string.find(Texto.normalizar(actual), aguja, 1, true) ~= nil
	end,
	empiezaPor = function(actual, esperado)
		if type(actual) ~= "string" then
			return false
		end
		local prefijo = Texto.normalizar(esperado)
		return string.sub(Texto.normalizar(actual), 1, #prefijo) == prefijo
	end,
	en = function(actual, esperado)
		for _, candidato in esperado do
			if comparar(actual, candidato) == 0 then
				return true
			end
		end
		return false
	end,
}

local OPERADORES_DE_RANGO: { [string]: boolean } = {
	igual = true,
	mayor = true,
	mayorIgual = true,
	menor = true,
	menorIgual = true,
}

----------------------------------------------------------------------
-- 7. Almacén principal
----------------------------------------------------------------------

local Almacen = {}
Almacen.__index = Almacen

export type Almacen = typeof(setmetatable(
	{} :: {
		esquema: Esquema,
		registros: { [number]: Registro },
		cantidad: number,
		siguienteId: number,
		invertido: IndiceInvertido,
		ordenados: { [string]: IndiceOrdenado },
		cache: CacheLRU,
		consultas: number,
		aciertosCache: number,
	},
	Almacen
))

function Almacen.nuevo(esquema: Esquema, capacidadCache: number?): Almacen
	local ordenados: { [string]: IndiceOrdenado } = {}
	for nombre, definicion in esquema do
		if definicion.ordenado then
			ordenados[nombre] = IndiceOrdenado.nuevo()
		end
	end

	return setmetatable({
		esquema = table.clone(esquema),
		registros = {},
		cantidad = 0,
		siguienteId = 1,
		invertido = IndiceInvertido.nuevo(),
		ordenados = ordenados,
		cache = CacheLRU.nueva(capacidadCache or 50),
		consultas = 0,
		aciertosCache = 0,
	}, Almacen)
end

function Almacen.validar(self: Almacen, campos: { [string]: any }): (boolean, string?)
	for nombre, valor in campos do
		local definicion = self.esquema[nombre]
		if not definicion then
			return false, `Campo desconocido: {nombre}`
		end
		if type(valor) ~= definicion.tipo then
			return false, `El campo {nombre} debe ser de tipo {definicion.tipo}`
		end
		-- NaN rompería el orden de los índices.
		if valor ~= valor then
			return false, `El campo {nombre} no puede ser NaN`
		end
	end

	for nombre, definicion in self.esquema do
		if definicion.obligatorio and campos[nombre] == nil then
			return false, `Falta el campo obligatorio: {nombre}`
		end
	end

	return true, nil
end

function Almacen.indexar(self: Almacen, registro: Registro)
	for nombre, valor in registro.campos do
		local definicion = self.esquema[nombre]
		if definicion.textual then
			self.invertido:agregar(registro.id, tostring(valor))
		end
		if definicion.ordenado then
			self.ordenados[nombre]:agregar(valor, registro.id)
		end
	end
end

function Almacen.desindexar(self: Almacen, registro: Registro)
	for nombre, valor in registro.campos do
		local definicion = self.esquema[nombre]
		if definicion.textual then
			self.invertido:quitar(registro.id, tostring(valor))
		end
		if definicion.ordenado then
			self.ordenados[nombre]:quitar(valor, registro.id)
		end
	end
end

function Almacen.insertar(self: Almacen, campos: { [string]: any }): number
	local valido, mensaje = self:validar(campos)
	if not valido then
		error(mensaje, 2)
	end

	local registro: Registro = {
		id = self.siguienteId,
		campos = table.clone(campos),
	}

	self.registros[registro.id] = registro
	self.siguienteId += 1
	self.cantidad += 1
	self:indexar(registro)
	self.cache:vaciar()

	return registro.id
end

function Almacen.insertarVarios(self: Almacen, lista: { { [string]: any } }): { number }
	-- Se valida todo antes de insertar para evitar cargas parciales.
	for posicion, campos in lista do
		local valido, mensaje = self:validar(campos)
		if not valido then
			error(`Elemento {posicion}: {mensaje}`, 2)
		end
	end

	local identificadores: { number } = {}
	for _, campos in lista do
		table.insert(identificadores, self:insertar(campos))
	end
	return identificadores
end

local function copiarRegistro(registro: Registro): Registro
	return { id = registro.id, campos = table.clone(registro.campos) }
end

function Almacen.obtener(self: Almacen, id: number): Registro?
	local registro = self.registros[id]
	return if registro then copiarRegistro(registro) else nil
end

function Almacen.actualizar(self: Almacen, id: number, cambios: { [string]: any }): boolean
	local registro = self.registros[id]
	if not registro then
		return false
	end

	local nuevos = table.clone(registro.campos)
	for nombre, valor in cambios do
		nuevos[nombre] = valor
	end

	local valido, mensaje = self:validar(nuevos)
	if not valido then
		error(mensaje, 2)
	end

	self:desindexar(registro)
	registro.campos = nuevos
	self:indexar(registro)
	self.cache:vaciar()
	return true
end

function Almacen.eliminar(self: Almacen, id: number): boolean
	local registro = self.registros[id]
	if not registro then
		return false
	end

	self:desindexar(registro)
	self.registros[id] = nil
	self.cantidad -= 1
	self.cache:vaciar()
	return true
end

----------------------------------------------------------------------
-- 8. Motor de consultas
----------------------------------------------------------------------

-- Representación estable de un valor para usarla como clave de caché.
local function serializar(valor: any): string
	if type(valor) == "string" then
		return string.format("%q", valor)
	end
	if type(valor) == "number" then
		return string.format("%.17g", valor)
	end
	if type(valor) ~= "table" then
		return tostring(valor)
	end

	local claves: { any } = {}
	for clave in valor do
		table.insert(claves, clave)
	end
	table.sort(claves, function(a, b)
		return tostring(a) < tostring(b)
	end)

	local partes: { string } = {}
	for _, clave in claves do
		table.insert(partes, `{serializar(clave)}={serializar(valor[clave])}`)
	end
	return "(" .. table.concat(partes, ",") .. ")"
end

function Almacen.validarConsulta(self: Almacen, consulta: Consulta)
	for _, filtro in consulta.filtros or {} do
		assert(self.esquema[filtro.campo], `Campo desconocido: {filtro.campo}`)
		assert(Evaluadores[filtro.operador], `Operador desconocido: {filtro.operador}`)
	end
	for _, orden in consulta.orden or {} do
		assert(self.esquema[orden.campo], `Campo desconocido: {orden.campo}`)
	end
end

-- Selecciona los candidatos usando los índices disponibles.
function Almacen.candidatos(self: Almacen, consulta: Consulta): { [number]: number }
	local candidatos: { [number]: number } = {}

	if consulta.texto and #Texto.tokenizar(consulta.texto) > 0 then
		candidatos = self.invertido:buscar(
			consulta.texto,
			self.cantidad,
			consulta.difusa == true
		)
	else
		for id in self.registros do
			candidatos[id] = 0
		end
	end

	for _, filtro in consulta.filtros or {} do
		local indice = self.ordenados[filtro.campo]
		if indice and OPERADORES_DE_RANGO[filtro.operador] then
			local permitidos = indice:rango(filtro.operador, filtro.valor)
			for id in candidatos do
				if not permitidos[id] then
					candidatos[id] = nil
				end
			end
		else
			local evaluar = Evaluadores[filtro.operador]
			for id in candidatos do
				local actual = self.registros[id].campos[filtro.campo]
				if not evaluar(actual, filtro.valor) then
					candidatos[id] = nil
				end
			end
		end
	end

	return candidatos
end

local function ordenar(resultados: { Resultado }, criterios: { Orden })
	table.sort(resultados, function(a: Resultado, b: Resultado): boolean
		for _, criterio in criterios do
			local valorA = a.registro.campos[criterio.campo]
			local valorB = b.registro.campos[criterio.campo]
			local resultado = comparar(valorA, valorB)
			if resultado ~= 0 then
				if valorA == nil or valorB == nil then
					return resultado < 0
				end
				if criterio.descendente then
					return resultado > 0
				end
				return resultado < 0
			end
		end

		if a.puntuacion ~= b.puntuacion then
			return a.puntuacion > b.puntuacion
		end
		-- Desempate determinista.
		return a.registro.id < b.registro.id
	end)
end

function Almacen.buscar(self: Almacen, consulta: Consulta): Pagina
	self:validarConsulta(consulta)
	self.consultas += 1

	local pagina = math.max(1, math.floor(consulta.pagina or 1))
	local porPagina = math.clamp(math.floor(consulta.porPagina or 10), 1, 100)

	-- La paginación no forma parte de la clave: todas las páginas comparten caché.
	local base = table.clone(consulta)
	base.pagina = nil
	base.porPagina = nil
	local clave = serializar(base)
	local todos: { Resultado }? = self.cache:obtener(clave)
	local desdeCache = todos ~= nil

	if desdeCache then
		self.aciertosCache += 1
	else
		local nuevos: { Resultado } = {}
		for id, puntuacion in self:candidatos(consulta) do
			table.insert(nuevos, {
				registro = self.registros[id],
				puntuacion = puntuacion,
			})
		end
		ordenar(nuevos, consulta.orden or {})
		self.cache:guardar(clave, nuevos)
		todos = nuevos
	end

	local lista = todos :: { Resultado }
	local inicio = (pagina - 1) * porPagina + 1
	local fin = math.min(inicio + porPagina - 1, #lista)

	local visibles: { Resultado } = {}
	for i = inicio, fin do
		table.insert(visibles, {
			registro = copiarRegistro(lista[i].registro),
			puntuacion = lista[i].puntuacion,
		})
	end

	return {
		resultados = visibles,
		total = #lista,
		pagina = pagina,
		totalPaginas = math.ceil(#lista / porPagina),
		desdeCache = desdeCache,
	}
end

----------------------------------------------------------------------
-- 9. Agregaciones y estadísticas
----------------------------------------------------------------------

export type Resumen = {
	cantidad: number,
	suma: number,
	media: number,
	minimo: number?,
	maximo: number?,
}

function Almacen.resumir(self: Almacen, campo: string, filtros: { Filtro }?): Resumen
	local definicion = self.esquema[campo]
	assert(definicion and definicion.tipo == "number", "Se requiere un campo numérico")
	local consulta: Consulta = { filtros = filtros }
	self:validarConsulta(consulta)

	local resumen: Resumen = { cantidad = 0, suma = 0, media = 0 }
	for id in self:candidatos(consulta) do
		local valor = self.registros[id].campos[campo] :: number?
		if valor ~= nil then
			resumen.cantidad += 1
			resumen.suma += valor
			resumen.minimo = math.min(resumen.minimo or valor, valor)
			resumen.maximo = math.max(resumen.maximo or valor, valor)
		end
	end

	if resumen.cantidad > 0 then
		resumen.media = resumen.suma / resumen.cantidad
	end
	return resumen
end

function Almacen.agrupar(self: Almacen, campo: string): { [any]: number }
	assert(self.esquema[campo], `Campo desconocido: {campo}`)
	local grupos: { [any]: number } = {}
	for _, registro in self.registros do
		local valor = registro.campos[campo]
		if valor ~= nil then
			grupos[valor] = (grupos[valor] or 0) + 1
		end
	end
	return grupos
end

function Almacen.estadisticas(self: Almacen): Estadisticas
	local terminos = 0
	for _ in self.invertido.terminos do
		terminos += 1
	end

	return {
		registros = self.cantidad,
		terminos = terminos,
		consultas = self.consultas,
		aciertosCache = self.aciertosCache,
	}
end

----------------------------------------------------------------------
-- 10. Datos de ejemplo y pruebas
----------------------------------------------------------------------

local ESQUEMA_DEMO: Esquema = {
	nombre = { tipo = "string", obligatorio = true, textual = true, ordenado = true },
	categoria = { tipo = "string", obligatorio = true, textual = true },
	precio = { tipo = "number", obligatorio = true, ordenado = true },
	disponible = { tipo = "boolean" },
}

local function crearDemo(): Almacen
	local almacen = Almacen.nuevo(ESQUEMA_DEMO)
	almacen:insertarVarios({
		{ nombre = "Teclado mecánico", categoria = "Periféricos", precio = 79, disponible = true },
		{ nombre = "Ratón inalámbrico", categoria = "Periféricos", precio = 35, disponible = true },
		{ nombre = "Monitor curvo", categoria = "Pantallas", precio = 249, disponible = false },
		{ nombre = "Monitor portátil", categoria = "Pantallas", precio = 159, disponible = true },
		{ nombre = "Auriculares con micrófono", categoria = "Audio", precio = 59, disponible = true },
		{ nombre = "Altavoz portátil", categoria = "Audio", precio = 45, disponible = false },
		{ nombre = "Cámara web", categoria = "Vídeo", precio = 52, disponible = true },
	})
	return almacen
end

local function ejecutarPruebas(): (number, number)
	local superadas, fallidas = 0, 0

	local function probar(nombre: string, caso: () -> ())
		local correcto, fallo = pcall(caso)
		if correcto then
			superadas += 1
			print(`[OK]    {nombre}`)
		else
			fallidas += 1
			print(`[ERROR] {nombre}: {fallo}`)
		end
	end

	probar("búsqueda sin tildes", function()
		local pagina = crearDemo():buscar({ texto = "raton inalambrico" })
		assert(pagina.total == 1, "se esperaba un resultado")
	end)

	probar("búsqueda difusa", function()
		local pagina = crearDemo():buscar({ texto = "monitro", difusa = true })
		assert(pagina.total == 2, "se esperaban dos monitores")
	end)

	probar("filtro de rango y orden", function()
		local pagina = crearDemo():buscar({
			filtros = { { campo = "precio", operador = "menor", valor = 55 } },
			orden = { { campo = "precio" } },
		})
		assert(pagina.total == 3, "se esperaban tres resultados")
		assert(pagina.resultados[1].registro.campos.precio == 35, "orden incorrecto")
	end)

	probar("paginación", function()
		local pagina = crearDemo():buscar({ pagina = 3, porPagina = 3 })
		assert(pagina.totalPaginas == 3, "total de páginas incorrecto")
		assert(#pagina.resultados == 1, "última página incorrecta")
	end)

	probar("caché e invalidación", function()
		local almacen = crearDemo()
		local consulta: Consulta = { texto = "monitor" }
		assert(not almacen:buscar(consulta).desdeCache)
		assert(almacen:buscar(consulta).desdeCache)
		almacen:eliminar(3)
		local pagina = almacen:buscar(consulta)
		assert(not pagina.desdeCache and pagina.total == 1)
	end)

	probar("actualización de índices", function()
		local almacen = crearDemo()
		almacen:actualizar(1, { nombre = "Teclado compacto", precio = 20 })
		assert(almacen:buscar({ texto = "mecanico" }).total == 0)
		local baratos = almacen:buscar({
			filtros = { { campo = "precio", operador = "menorIgual", valor = 20 } },
		})
		assert(baratos.total == 1)
	end)

	probar("rechazo de datos no válidos", function()
		local almacen = crearDemo()
		local correcto = pcall(function()
			almacen:insertar({ nombre = "Cable", categoria = "Varios", precio = "diez" })
		end)
		assert(not correcto, "se aceptó un tipo incorrecto")
		assert(almacen:estadisticas().registros == 7)
	end)

	probar("resumen numérico", function()
		local resumen = crearDemo():resumir("precio")
		assert(resumen.cantidad == 7 and resumen.suma == 678)
		assert(resumen.minimo == 35 and resumen.maximo == 249)
	end)

	print(`Pruebas superadas: {superadas}. Fallidas: {fallidas}.`)
	return superadas, fallidas
end

return table.freeze({
	Almacen = Almacen,
	Texto = Texto,
	CacheLRU = CacheLRU,
	crearDemo = crearDemo,
	ejecutarPruebas = ejecutarPruebas,
})
