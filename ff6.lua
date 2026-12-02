local ffi = require 'ffi'
local table = require 'ext.table'
local class = require 'ext.class'
local string = require 'ext.string'
local number = require 'ext.number'
local assert = require 'ext.assert'
local timer = require 'ext.timer'
local struct = require 'struct'
local createVec = require 'vec-ffi.create_vec'
local vec3ub = require 'vec-ffi.vec3ub'
local vector = require 'stl.vector-lua'
local ff6struct = require 'ff6.ff6struct'
local reftype = require 'ff6.reftype'


local int8_t = ffi.typeof'int8_t'
local int16_t = ffi.typeof'int16_t'
local uint8_t = ffi.typeof'uint8_t'
local uint16_t = ffi.typeof'uint16_t'
local uint32_t = ffi.typeof'uint32_t'


local Game

-- default output to hex
local fieldsToHex = {
	uint8_t = function(value)
		return ('0x%02x'):format(value)
	end,
	uint16_t = function(value)
		return ('0x%04x'):format(value)
	end,
	uint32_t = function(value)
		return ('0x%08x'):format(value)
	end,
}
for _,size in ipairs{8, 16, 32} do
	for i=1,size do
		fieldsToHex['uint'..size..'_t:'..i] = function(value)
			return ('0x%0'..math.ceil(i/4)..'x'):format(value)
		end
	end
end

-- define types here that you don't want defined more than once ...

local ff6_util = require 'ff6.util'
local countof = ff6_util.countof
local arrayType = ff6_util.arrayType
local uint24_t = ff6_util.uint24_t
local EquipFlags = ff6_util.EquipFlags
local Element = ff6_util.Element
local Targeting = ff6_util.Targeting
local Effect1 = ff6_util.Effect1
local Effect2 = ff6_util.Effect2
local Effect3 = ff6_util.Effect3
local Effect4 = ff6_util.Effect4
local gamestr = ff6_util.gamestr
local makefixedstr = ff6_util.makefixedstr
local CharacterName = ff6_util.CharacterName
local SwordTechName = ff6_util.SwordTechName
local MogDanceName = ff6_util.MogDanceName


local romsize = 0x300000

-- you must pass this a string
-- and it saves the strong
-- all so GC doesn't free pointers while this is using them.
return function(romstr)
assert.type(romstr, 'string')
if #romstr == 0x300200 then
	romstr = romstr:sub(0x201)
end
assert.len(romstr, romsize)

-- checksum
timer('checksum', function()
	local sha2 = require 'sha2'
	--print('crc32', sha2.md5(romstr))
	-- "crc32": "0xA27F1C7A",
	local function check(name, a, b)
--DEBUG:print(name, a)
		if a ~= b then
			print('!!! WARNING !!! expected '..a..' == '..b)
		end
	end
	timer('sha2.md5', function()
		check('md5', sha2.md5(romstr), '544311e104805e926083acf29ec664da')
	end)
	timer('sha2.sha1', function()
		check('sha1', sha2.sha1(romstr), '057ada1c641e3e0b3ca34e6e4f4eb1b05a87143a')
	end)
	timer('sha2.sha256', function()
		check('sha256', sha2.sha256(romstr), '10eccc5d2fab81346dd759f6be478dcb682eef981e8d3d662da176e1f9a996bc')
	end)
end)

-- hmm to not deal with string internal data issues ... copy this into a vector first, and don't save the string
local romvec = vector(uint8_t, romsize)
assert.len(romvec, romsize)
ffi.copy(romvec.v, romstr, romsize)
local rom = romvec.v + 0

-- compstr uses game
local gameC	-- C object / ffi metatype
local game	-- Lua wrapper to provide extra Lua closure tables etc


-- same as gameToAscii ... one uses single-chars the other uses []'s
local convertCompressedChar = {
"A","B","C","D","E","F","G","H","I","J","K","L","M","N","O","P",
"Q","R","S","T","U","V","W","X","Y","Z","a","b","c","d","e","f",
"g","h","i","j","k","l","m","n","o","p","q","r","s","t","u","v",
"w","x","y","z","0","1","2","3","4","5","6","7","8","9","!","?",
"/",":",'”',"'","-",".",',',"…",";","#","+","(",")","%","~","*",
"@","♬","=",'“',"[116]","[117]","[HOLY]","×", "[LIGHTNING]", "[WIND]","[EARTH]","[ICE]","[FIRE]","[WATER]","[POISON]","[127]",
}

local convertCompressedDoubleChar = {
'e ',' t',': ','th','t ','he','s ','er',
' a','re','in','ou','d ',' w',' s','an',
'o ',' h',' o','r ','n ','at','to',' i',
', ','ve','ng','ha',' m','Th','st','on',
'yo',' b','me','y ','en','it','ar','ll',
'ea','I ','ed',' f',' y','hi','is','es',
'or','l ',' c','ne',"'s",'nd','le','se',
' I','a ','te',' l','pe','as','ur','u ',
'al',' p','g ','om',' d','f ',' g','ow',
'rs','be','ro','us','ri','wa','we','Wh',
'et',' r','nt','m ','ma',"I'",'li','ho',
'of','Yo','h ',' n','ee','de','so','gh',
'ca','ra',"n'",'ta','ut','el','! ','fo',
'ti','We','lo','e!','ld','no','ac','ce',
'k ',' u','oo','ke','ay','w ','!!','ag',
'il','ly','co','. ','ch','go','ge','e.',
}

local compstr_displayChars = true

local function compstr(p, size)
	assert(size)
	local c = table()
	local b = 0
	for a=0,size-1 do
		if p[0] >= 0x80 then
			c:insert(convertCompressedDoubleChar[p[0] - 0x80 + 1])
		elseif p[0] == 0x7f then
			c:insert' '
		elseif p[0] >= 32 then
			-- only 96 are accessible ...
			-- and I get the feeling the last row does not match...
			c:insert(convertCompressedChar[p[0]-32+1])
		elseif p[0] == 0 then			 -- end of message
			c:insert'[END]'
		elseif p[0] == 1 then	-- line feed mid-message
			c:insert'\n'
		elseif p[0] < 16 then	-- 2-15 = char name
			c:insert'['
--			c:insert(('%02d-'):format(p[0]))
			c:insert(tostring(gameC.characterNames[p[0]-2]))
			c:insert']'
		elseif p[0] == 16 then
			c:insert'[PAUSE]'	-- how long / until what?
		elseif p[0] == 17 then
			p=p+1
			c:insert('[SLEEP '..p[0]..']')	-- what units?
		elseif p[0] == 18 then
			c:insert'[KEYPRESS]'
		elseif p[0] == 19 then	-- clear and new message
			c:insert'[CLEAR]'
		elseif p[0] == 20 then
			-- read 1 more char ... horizontal tab?
			p=p+1
			c:insert('[TAB '..p[0]..']')
		elseif p[0] == 21 then
			c:insert'[PROMPT]'
		elseif p[0] == 22 then
			p=p+1
			c:insert('[KEYPRESS '..p[0]..']')
		elseif p[0] == 25 then
			c:insert'[GP]'	-- register goes somewhere I bet ...
		elseif p[0] == 26 then
			c:insert'[ITEM]'
		elseif p[0] == 27 then
			c:insert'[SPELL]'
		else
			if compstr_displayChars then
				c:insert(('[%d]'):format(p[0]))
			else
				c:insert'\n'
			end
		end
		p = p + 1
	end
	return c:concat()
end

local function ptrType(baseType)
	return ffi.typeof('$*', baseType)
end

local function findu8(ptr, ch)
	while true do
		if ptr[0] == ch then return ptr end
		ptr = ptr + 1
	end
end

local function compzstr(ptr)
	local pend = findu8(ptr, 0)
	return compstr(ptr, pend - ptr)
end

-- only used for BlitzData ... hmm ...
local function rawtype(args)
	local size = assert(args.size)
	local ctype = ffi.typeof([[struct { uint8_t ptr[]]..size..[[]; }]])
	assert.eq(ffi.sizeof(ctype), size)
	ffi.metatype(ctype, {
		__tostring = function(self)
			local s = table()
			for i=0,size-1 do
				s:insert(('%02x'):format(self.ptr[i]))
			end
			return s:concat' '
		end,
		__concat = string.concat,
	})
	return ctype
end

local Str7 = makefixedstr(7)
local Str8 = makefixedstr(8)
local Str9 = makefixedstr(9)
local Str10 = makefixedstr(10)
local Str13 = makefixedstr(13)

-- only used for BlitzData ... hmm ...
local madefixedraw = {}
local function makefixedraw(n)
	local cache = madefixedraw[n]
	if cache then return cache end
	local mt = rawtype{size = n}
	madefixedraw[n] = mt
	return mt
end

-- only used for BlitzData ... hmm ...
local Raw12 = makefixedraw(12)	-- Raw12 for uint8_t[12] for the blitzes

---------------- COMPRESSED/UNCOMPRESSED STRINGS ----------------

local function gamezstr(ptr)
	local pend = findu8(ptr, 0)
	return gamestr(ptr, pend - ptr)
end


local StringList = class()

--[[
args:
	name = section name
	data = uint8_t[?] buffer in memory for string data
	addrBase = (optional) base of offsets, data by default
	offsets = uint16_t[?] buffer in memory for offsets
	compressed = boolean
	extra = handle dialog's extra extended address stuff
--]]
function StringList:init(args)
	self.name = assert(args.name)

	self.data = assert(args.data)
	assert.type(self.data, 'cdata')

	self.offsets = assert(args.offsets)
	assert.type(self.offsets, 'cdata')

	self.numOffsets = countof(self.offsets)

	self.addrBase = args.addrBase
	self.compressed = args.compressed

	local addrBase = self.addrBase and self.addrBase or self.data
	local strf = self.compressed and compzstr or gamezstr

	for i=0,self.numOffsets-1 do
		local offset = self.offsets[i]
		if offset ~= 0xffff then
			-- handle extra bank dialog stuff if necessary:
			if args.extra then
				offset = args.extra(i, offset) or offset
			end
			self[i] = strf(addrBase + offset)
		end
	end
end

function StringList:__len()
	return self.numOffsets
end

function StringList:__tostring()
	local result = table()

	local addrBase = (self.addrBase and self.addrBase or self.data) - rom
	local strf = self.compressed and compzstr or gamezstr

	for i=0,self.numOffsets-1 do
		if self[i] ~= nil then
			result:insert(
				self.name..'[0x'..number.hex(i)..'] = '
				..('0x%04x'):format(self.offsets[i])
				..' "'..self[i]..'"\n')
		end
	end

	-- track memory used
	local numPtr = countof(self.data)
	assert(numPtr)
	local addrMin = self.data - rom
	local addrMax = addrMin + numPtr
	local used = {}
	for i=0,self.numOffsets-1 do
		local offset = self.offsets[i]
		if offset ~= 0xffff then
			if not (addrBase + offset >= addrMin and addrBase + offset < addrMax) then
				error("offset "..i.." was out of bound")
			end
			local ptr = rom + addrBase + offset
			local pend = findu8(ptr, 0)
			local addrEnd = pend - rom
			for j=addrBase+offset, addrEnd do
				assert.le(addrMin, j)
				assert.lt(j, addrMax)
				used[j] = true
			end
		end
	end
	local count = 0
	local show = false	-- true
	local addrSize = addrMax - addrMin
	local showWidth = math.ceil(math.sqrt(addrSize))	--64
	for j=addrMin,addrMax-1 do
		if used[j] then count = count + 1 end
		if show then
			io.write(used[j] and '#' or '.')
			if (j-addrMin) % showWidth == (showWidth-1) then
				result:insert'\n'
			end
		end
	end
	if show then
		if (addrMax-addrMin) % showWidth ~= 0 then print() end
	end
	result:insert(self.name..' % used: '..count..'/'..addrSize..' = '..('%.3f%%'):format(100*count/addrSize)..'\n')
	return result:concat()
end

function StringList.__concat(a,b)
	return tostring(a) .. tostring(b)
end


local XY8sb = ff6struct{
	ctypeOnly = true,
	fields = {
		{x = int8_t},
		{y = int8_t},
	},
}
assert.eq(ffi.sizeof(XY8sb), 2)

local XY8b = ff6struct{
	ctypeOnly = true,
	fields = {
		{x = uint8_t},
		{y = uint8_t},
	},
}
assert.eq(ffi.sizeof(XY8b), 2)

---------------- GRAPHICS ----------------

local RGBA5551 = struct{
	ctypeOnly = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,

	fields = {
		{name='r', type='uint16_t:5'},
		{name='g', type='uint16_t:5'},
		{name='b', type='uint16_t:5'},
		{name='a', type='uint16_t:1'},
	},

	metatable = function(mt)
		mt.rgba = function(self)
			return
				(self.r << 3) | (self.r >> 2),
				(self.g << 3) | (self.g >> 2),
				(self.b << 3) | (self.b >> 2),
				self.a == 0 and 0xff or 0
		end
	end,
}
assert.eq(ffi.sizeof(RGBA5551), 2)

local Palette4 = createVec{
	ctypeOnly = true,
	ctype = RGBA5551,
	dim = 4,
}
assert.eq(ffi.sizeof(Palette4), 2*4)

local Palette7 = createVec{
	ctypeOnly = true,
	ctype = RGBA5551,
	dim = 7,
}
assert.eq(ffi.sizeof(Palette7), 2*7)

local Palette7_8 = createVec{
	ctypeOnly = true,
	ctype = Palette7,
	dim = 8,
}
assert.eq(ffi.sizeof(Palette7_8), 2*7*8)

local Palette8 = createVec{
	ctypeOnly = true,
	ctype = RGBA5551,
	dim = 8,
}
assert.eq(ffi.sizeof(Palette8), 2*8)

local Palette16 = createVec{
	ctypeOnly = true,
	ctype = RGBA5551,
	dim = 16,
}
assert.eq(ffi.sizeof(Palette16), 2*16)

local Palette16_8 = createVec{
	ctypeOnly = true,
	ctype = Palette16,
	dim = 8,
}
assert.eq(ffi.sizeof(Palette16_8), 2*16*8)

local numMenuChars = 19

---------------- AUDIO ----------------

local numInstrumentBRRs = 63
local numSongs = 85
local numSPCBlocks = 6
local numSFXBRRs = 8

---------------- SPELLS ----------------

local numMenuSpells = 54
local numEspers = 27

local function getSpellName(i)
	i = i & 0xff
	-- black, grey, white
	if i >= 0 and i < numMenuSpells then
		return string.trim(tostring(gameC.spellNames_0to53[i]))
	end
	-- esper
	if i >= numMenuSpells and i < numMenuSpells + numEspers then
		i = i - numMenuSpells
		return string.trim(tostring(game.esperAttackNames[i]))
	end
	-- swdtechs
	if i >= 85 and i < 93 then
		return string.trim(tostring(game.swordTechNames[i - 85]))
	end
	-- rest:
	return string.trim(tostring(gameC.spellNames_81to255[i - 81]))
end

local function getSpellDesc(i)
	i = i & 0xff
	if i >= 0 and i < numMenuSpells then
		return game.gamezstr(game.spellDescBase + game.spellDescOffsets[i])
	end
	if i >= numMenuSpells and i < numMenuSpells + numEspers then
		i = i - numMenuSpells
		return game.gamezstr(game.esperDescBase + game.esperDescOffsets[i])
	end
	if i >= 85 and i < 93 then
		return string.trim(tostring(game.gamezstr(game.swordTechDescBase + game.swordTechDescOffsets[i - 85])))
	end
	if i >= 93 and i < 101 then
		return string.trim(tostring(game.gamezstr(game.blitzDescBase + game.blitzDescOffsets[i - 93])))
	end
	if i >= 139 and i < 163 then
		return string.trim(tostring(game.gamezstr(game.loreDescBase + game.loreDescOffsets[i - 139])))
	end
end

-- needs 'game' to correctly call 'getSpellName' with a parameter
local SpellRef = reftype{
	ctypeOnly = true,
	getter = function(i)
		if i == 0xff then return nil end
		return getSpellName(i)
	end,
	getterSkipNone = true,
}

local Spell = ff6struct{
	ctypeOnly = true,
	fields = {
		-- 00:
		{targeting = Targeting},
		-- 01:
		{elements = Element},
		-- 02:
		{physical = 'uint8_t:1'},
		{mortalAttack = 'uint8_t:1'},	-- miss if protected from death
		{targetDead = 'uint8_t:1'},
		{oppositeToUndead = 'uint8_t:1'},
		{randomizeTarget = 'uint8_t:1'},
		{undefendable = 'uint8_t:1'},
		{noPenaltyForMultiple = 'uint8_t:1'},
		{onlyTargetEnemies = 'uint8_t:1'},
		-- 03:
		{useInMenu = 'uint8_t:1'},	-- rpglegion says this is use-in-battle
		{cannotReflect = 'uint8_t:1'},
		{lore = 'uint8_t:1'},
		{runic = 'uint8_t:1'},
		{usedByWarpAndQuick = 'uint8_t:1'},	-- warp, quick
		{retargetDead = 'uint8_t:1'},	-- ???
		{killsCaster = 'uint8_t:1'},
		{affectsMP = 'uint8_t:1'},
		-- 04:
		{cures = 'uint8_t:1'},
		{drains = 'uint8_t:1'},
		{removeEffects = 'uint8_t:1'},
		{toggleEffects = 'uint8_t:1'},	-- imp, vanish, imp song ... rpglegion says gives status conditions
		{evadeByStamina = 'uint8_t:1'},
		{alwaysHit = 'uint8_t:1'},
		{hitsIfLevelDivides = 'uint8_t:1'},	-- ... by spell hit chance
		{oneSixteenthOfMax = 'uint8_t:1'},
		-- 05:
		{cost = uint8_t},	-- mp cost
		-- 06:
		{power = uint8_t},
		-- 07:
		{missIfImmuneToStatus = 'uint8_t:1'},
		{showMessage = 'uint8_t:1'},
		{unused_7_2 = 'uint8_t:6'},
		-- 08:
		{hitChance = uint8_t},
		-- 09:
		{specialAbility = uint8_t},
		-- 0x0a:
		{effect1 = Effect1},
		-- 0x0b:
		{effect2 = Effect2},
		-- 0x0c:
		{effect3 = Effect3},
		-- 0x0d:
		{effect4 = Effect4},
	},
	metatable = function(mt)
		local oldFieldToString = mt.fieldToString
		mt.fieldToString = function(self, name, ctype)
			if name == 'specialEffect' then
				if self[name] == 0xff then
					return nil
				end
			elseif name == 'unused_7_2' then
				if self[name] == 0 then
					return nil
				end
			end
			return oldFieldToString(self, name, ctype)
		end
	end,
}
assert.eq(ffi.sizeof(Spell), 0x0e)

local SpellAndLevel = struct{
	ctypeOnly = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,
	packed = true,
	fields = {
		{name='spell', type=SpellRef},
		{name='level', type=uint8_t},
	},
}
assert.eq(ffi.sizeof(SpellAndLevel), 2)

local EsperBonusDesc = Str9
local numEsperBonuses = 17

-- another one that needs 'game'
local EsperBonus = reftype{
	ctypeOnly = true,
	getter = function(i)
		if i < 0 or i >= countof(gameC.esperBonusDescs) then return end
		return gameC.esperBonusDescs[i]
	end,
}

local function getEsperName(i)
	return string.trim(tostring(gameC.esperNames[i]))
end

local SpellLearn = ff6struct{
	ctypeOnly = true,
	fields = {
		{rate = uint8_t},
		{spell = SpellRef},
	},
}
assert.eq(ffi.sizeof(SpellLearn), 2)

local SpellLearn5 = createVec{
	ctypeOnly = true,
	ctype = SpellLearn,
	dim = 5,
}
assert.eq(ffi.sizeof(SpellLearn5), 10)

local Esper = ff6struct{
	ctypeOnly = true,
	fields = {
		{spellLearn = SpellLearn5},
		{bonus = EsperBonus},
	},
}
assert.eq(ffi.sizeof(Esper), 11)

local EsperRef = reftype{
	ctypeOnly = true,
	getter = function(i)
		if i < 0 or i >= numEspers then return nil end
		return getEsperName(i)
	end,
	getterSkipNone = true,
}

local WeaponAnim = struct{
	ctypeOnly = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,
	packed = true,

	fields = {
		{name='rightScript', type=uint8_t},	-- index into battleAnimEffects[] & battleAnimScriptOffsets[]
		{name='leftScript', type=uint8_t},	-- index into battleAnimEffects[] & battleAnimScriptOffsets[]
		{name='weaponPal', type=uint8_t},
		{name='hitScript', type=uint8_t},	-- index into battleAnimEffects[] & battleAnimScriptOffsets[]
		{name='hitPal', type=uint8_t},
		{name='initFn', type=uint8_t},
		{name='sound', type='uint8_t:7'},
		{name='hitIsSprite', type='uint8_t:1'},
		{name='zero', type=uint8_t},
	},
}
assert.eq(ffi.sizeof(WeaponAnim), 8)


local BattleAnimEffectIndex = struct{
	ctypeOnly = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,
	union = true,

	fields = {
		{name='u16', type=uint16_t, no_iter=true},
		{type=struct{
			anonymous = true,
			tostringFields = true,
			tostringOmitFalse = true,
			tostringOmitNil = true,
			tostringOmitEmpty = true,
			fields = {
				{name='index', type='uint16_t:15'},
				{name='dontRunScript', type='uint16_t:1'},
			},
		}},
	},
}
assert.eq(ffi.sizeof(BattleAnimEffectIndex), 2)

local BattleAnimEffectIndex3 = createVec{
	ctypeOnly = true,
	ctype = BattleAnimEffectIndex,
	dim = 3,
}
assert.eq(ffi.sizeof(BattleAnimEffectIndex3), 6)

--[[
this has animation info one per spell
collections of up to 3 animation-effects to play
also has a bunch of the other skills and items


TODO find this in the rom:
everything8215 src/data/weapon_anim_prop.asm also has
	... has 0-127
	WeaponAnim $ec/e400 (starts at entry #0)
		entry #0 is for unarmed attack
		entry #1 <-> item #0 <-> Dirk
			...
		entry #90 <-> item #89 <-> Tiger Fangs
			(item #90 is the end of the weapons)
		entry #91 = "atma weapon 2"
		entry #92 = "atma weapon 3"
	MonsterAttackAnimProp $ec/e6e8 (entry #93)
		(in spells somewhere?)

BattleAnim battleAnims[] @0x107fb2
same as everything8215/src/data/attack_anim_prop.asm

everything8215 ff6/notes/battle-lists.txt:952 Battle Animation Commands

looks like this drives the spells and the scripts
0x107fb2 battleAnims[406] (everything8215's ff6/src/data/attack_anim_prop.asm)
	... 0-53 <-> spells 0-53
	... 54-80 <-> spells 54-80 (esper attacks)
	... 81-83 <-> spells 81-83 (edges)
	... 84 <-> spell 84 ("storm") ?
	... 85-92 <-> spells 85-92 (swdtechs)
	... 93-100 <-> spells 93-100 (blitzes)
	... 101-124 <-> spells 101-124 (dances)
EXCEPTION?	... 125 = super ball, (spells 125 = "bio blast" tools?))
EXCEPTION?	... 126 = "flash slot" (spells 126 = "flash" tools?)
	... 127-129 <-> spells 127-129 (slots)
EXCEPTION?	... 130 = shock, spells 130 = "megahit"
	... 131-138 <-> spells 131-138 (magitek)
	... 139-163 <-> spells 139-163 (lore)
	... 164-237 <-> spells 164-237 = monster spells / rages / sketches
	... 238 <-> spells 238 "battle"
	... 239 <-> spells 239 "special"
	... 240-251 <-> spells 240-251 desperation attacks
	... 252 <-> spells 252 "takedown"
	... 253 <-> spells 253 "wild fang"
	... 254 <-> spells 254 "lagomorph"
	... 255 "none" <-> spells 255 "????????????"

	... 256 magitek

	.. after that is lots of esper stuff

	throw:
	... 312-327 = various throws by type or item

	use-in-battle items:
	... (items 53-58 fire rod - gravity rod just casts the spell)
	... (items 96-98 fire shield - thunder shield just casts the spell)
	... 337-359 <-> items 232-254 "tonic" - "dried meat"

	... 402 <-> items 231 "rename card"

	has .uint16_t effect[3]
		- effect points into 0x14d000 battleAnimEffects[650]
			has animation frames
		- effect points into 0x11ead8 battleAnimScriptOffsets[660]
			- offsets into 0x100000 battleAnimScriptData[]
				- has the script of what to play for this effect

--]]
local BattleAnim = struct{
	ctypeOnly = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,
	packed = true,

	fields = {
		--[[ TODO get struct to serialize member arrays
		{effect = arrayType(uint16_t, 3)},	-- 0xffff = none, otherwise values are from 0-0x3fff, bit15 means something, idk.
		{palette = arrayType(uint8_t, 3)},
		--]]
		-- [[

		-- index into 'battleAnimEffects' table
		-- 0xffff = none
		-- bit 15 means something else I think
		{name='effects', type=BattleAnimEffectIndex3},	-- sprite, bg1, bg3

		-- index into 'battleAnimPalettes' table
		{name='pals',  type=vec3ub},	-- sprite, bg1, bg3
		--]]
		{name='sound', type=uint8_t},
		{name='initScript', type=uint8_t},	-- "init_fn" in everything8215
		{name='extraScriptOfs', type=uint16_t},	-- 0xffff= empty.  first one is 54 i.e. first esper, but continue throughout spells ... what is this relative to?
		{name='wait', type=uint8_t},
	},
}
assert.eq(ffi.sizeof(BattleAnim), 0xe)

--[[
animations made up of frames
pointed into for spells, weapons, monsters animations
BattleAnimEffect battleAnimEffects[] @0x14d000
same as everything8215/ff6/src/data/attack_gfx_prop.asm
--]]
local BattleAnimEffect = ff6struct{
	ctypeOnly = true,
	fields = {
		{numFrames = 'uint8_t:6'},
		{graphicSetHighBit = 'uint8_t:1'},	-- is this a separate bit?
		{_2bpp = 'uint8_t:1'},	-- use 3bpp(false) vs 2bpp(true)?

		-- for effect1&2, 0x120000 + graphicSet * 0x40, len = 0xA0
		-- for effect3, 0x12C000 + graphicSet * 0x40, len = 0x80
		{graphicSet = uint8_t}, -- aka "chipset" aka "mold" (where does this point?)

		{frameIndexBase = uint16_t}, -- the index into battleAnimFrame16x16TileOffsets

		-- size in 16x16 tiles:
		{width = uint8_t},
		{height = uint8_t},
	},
}
assert.eq(ffi.sizeof(BattleAnimEffect), 6)

local BattleAnim16x16Tile = ff6struct{
	ctypeOnly = true,
	fields = {
		-- x y destination to place the tile in the frame
		{y = 'uint8_t:4'},
		{x = 'uint8_t:4'},
		-- tile = which tile index in the graphicSet
		{tile = 'uint8_t:6'},
		-- whether to hflip/vflip the 16x16 tile
		{hflip16 = 'uint8_t:1'},
		{vflip16 = 'uint8_t:1'},
	},
}
assert.eq(ffi.sizeof(BattleAnim16x16Tile), 2)

-- graphicSet is a collection of 0x40 (0x10 x 4) 8x8 tiles
-- Each 8x8 tile holds info of the tile address, hflip, and vflip
-- This is pointed to by BattleAnimEffect.graphicSet
local BattleAnim8x8Tile = ff6struct{
	ctypeOnly = true,
	fields = {
		-- * tileLen (8 * bpp) + tileAddrBase (0x187000 for 2bpp, 0x130000 for 3bpp) gives the 8x8 tile data
		-- for 3bpp, points into 0x130000 - 0x14c998, which only holds 4881
		{tile = 'uint16_t:14'},
		-- whether to hflip/vflip the 8x8 tile
		{hflip = 'uint16_t:1'},
		{vflip = 'uint16_t:1'},
	},
}
assert.eq(ffi.sizeof(BattleAnim8x8Tile), 2)

---------------- MONSTERS HEADER ----------------

local numMonsters = 0x180

local MonsterName = Str10

-- This is a uint8_t even though there are 384 monsters.
-- If I find a uint16_t then I'll make reftype more flexible and make a second monsterRef16_t type.
local MonsterRef = reftype{
	ctypeOnly = true,
	getter = function(i)
		if i < 0 or i >= countof(gameC.monsterNames) then return end
		return gameC.monsterNames[i]
	end,
}

local numFormations = 0x240

local XY4b = ff6struct{
	ctypeOnly = true,
	fields = {
		{x = 'uint8_t:4'},
		{y = 'uint8_t:4'},
	},
}
--[[
local XY4b_6 = createVec{
	ctypeOnly = true,
	ctype = XY4b,
	dim = 6,
}
--]]

local numFormationSizeOffsets = 13

local FormationSize = ff6struct{
	ctypeOnly = true,
	fields = {
		{unused_0_0 = 'uint8_t:1'},		-- 0.0
		{unused_0_1 = 'uint8_t:1'},		-- 0.1
		{unused_0_2 = 'uint8_t:1'},		-- 0.2
		{unused_0_3 = 'uint8_t:1'},		-- 0.3
		{unused_0_4 = 'uint8_t:1'},		-- 0.4
		{unused_0_5 = 'uint8_t:1'},		-- 0.5
		{unused_0_6 = 'uint8_t:1'},		-- 0.6
		{unknown_0_7 = 'uint8_t:1'},	-- 0.7
		{unknown_1_0 = 'uint8_t:1'},	-- 1.0
		{unused_1_1 = 'uint8_t:1'},		-- 1.1
		{unused_1_2 = 'uint8_t:1'},		-- 1.2
		{unknown_1_3 = 'uint8_t:1'},	-- 1.3
		{unknown_1_4 = 'uint8_t:1'},	-- 1.4
		{unused_1_5 = 'uint8_t:1'},		-- 1.5
		{unused_1_6 = 'uint8_t:1'},		-- 1.6
		{unused_1_7 = 'uint8_t:1'},		-- 1.7
		{width = uint8_t},
		{height = uint8_t},
	},
}
assert.eq(ffi.sizeof(FormationSize), 4)

local Formation = ff6struct{
	ctypeOnly = true,
	fields = {
		-- 0x00
		{unused_0_0 = 'uint8_t:1'},
		{unused_0_1 = 'uint8_t:1'},
		{unused_0_2 = 'uint8_t:1'},
		{unused_0_3 = 'uint8_t:1'},
		{formationSize = 'uint8_t:4'},	-- points to index in formationSizeOffsets
		-- 0x01
		{active1 = 'uint8_t:1'},
		{active2 = 'uint8_t:1'},
		{active3 = 'uint8_t:1'},
		{active4 = 'uint8_t:1'},
		{active5 = 'uint8_t:1'},
		{active6 = 'uint8_t:1'},
		{unused_1_6 = 'uint8_t:1'},
		{unused_1_7 = 'uint8_t:1'},

		-- 0x02
		{monster1 = uint8_t},
		-- 0x03
		{monster2 = uint8_t},
		-- 0x04
		{monster3 = uint8_t},
		-- 0x05
		{monster4 = uint8_t},
		-- 0x06
		{monster5 = uint8_t},
		-- 0x07
		{monster6 = uint8_t},

		-- 0x08 - 0x0d
		--{positions = XY4b_6},
		-- can't occlude if x,y are nested
		{pos1 = XY4b},
		{pos2 = XY4b},
		{pos3 = XY4b},
		{pos4 = XY4b},
		{pos5 = XY4b},
		{pos6 = XY4b},

		-- 0x0e
		{monster1hi = 'uint8_t:1'},
		{monster2hi = 'uint8_t:1'},
		{monster3hi = 'uint8_t:1'},
		{monster4hi = 'uint8_t:1'},
		{monster5hi = 'uint8_t:1'},
		{monster6hi = 'uint8_t:1'},
		{unused_e_6 = 'uint8_t:1'},
		{unused_e_7 = 'uint8_t:1'},
	},
	metatable = function(mt)
		local oldFieldToString = mt.fieldToString

		-- index 1-6
		mt.getMonsterIndex = function(self, i)
			return self['monster'..i] | (self['monster'..i..'hi'] << 8)
		end

		-- index 1-6
		mt.getMonsterPos = function(self, i)
			return self['pos'..i]
		end

		-- index 1-6
		mt.getMonsterActive = function(self, i)
			return self['active'..i] ~= 0
		end

		-- index 1-6
		mt.getMonsterInfo = function(self, i)
			return {
				monster = self:getMonsterIndex(i),
				pos = self:getMonsterPos(i),
				active = self:getMonsterActive(i),
			}
		end

		-- index 1-6
		-- is it a pointer into an array of 6? or just one single value?
		mt.getFormationSize = function(self, i)
			local offset = gameC.formationSizeOffsets[self.formationSize]
			local addr = 0x020000 + offset
			local formationSize = ffi.cast(ptrType(FormationSize), rom + addr)
			return formationSize[i-1]
		end

		-- __tostring?
		mt.getDesc = function(self)
			local monsterCounts = {}
			for k=1,6 do
				if self:getMonsterActive(k) then
					local monsterIndex = self:getMonsterIndex(k)
					local key = '#'..monsterIndex
					if monsterIndex < game.numMonsters then
						key = key ..':'..tostring(game.monsterNames[monsterIndex])
					end
					monsterCounts[key] = (monsterCounts[key] or 0) + 1
				end
			end
			return table.keys(monsterCounts):sort():mapi(function(key)
				local count = monsterCounts[key]
				if count == 1 then return key end
				return key..' x'..count
			end):concat', '
		end

		-- get a table of all active monsters' indexes
		mt.getMonsters = function(self)
			local m = table()
			for i=1,6 do
				if self:getMonsterActive(i) then
					m:insert(self:getMonsterIndex(i))
				end
			end
			return m
		end

--[=[
		mt.fieldToString = function(self, key, ctype)
			if key:match'^monster%dhi$' then return nil end
			if key:match'^active%d$' then return nil end

			local i = key:match'^monster(%d)$'
			if i then
				if self['active'..i] == 0 then return nil end
				local v = self[key]
				if self['monster'..i..'hi'] ~= 0 then v = v + 0x100 end
				return '"'..gameC.monsterNames[v]..'"'
			end

			local i = key:match'^pos(%d)$'
			if i then
				if self['active'..i] == 0 then return nil end
			end

			-- is this how this works?
			if key == 'formationSize' then
				local v = self[key]
				local offset = gameC.formationSizeOffsets[v]
				local formationSize = ffi.cast(ptrType((FormationSize), rom + 0x020000 + offset)
				return tolua(range(1,6):mapi(function(i)
					if self['active'..i] ~= 0 then
						return tostring(formationSize[i-1])
					end
				end))
			end

			return oldFieldToString(self, key, ctype)
		end
--]=]
	end,
}
assert.eq(ffi.sizeof(Formation), 0xf)

local formationIntroNames = {
	'none',	-- 0
	'smoke',
	'dropdown',
	'from left',
	'splash from below',
	'float down',
	'splash from below (sand?)',
	'from left (fast?)',
	'fade in (top-bottom)',
	'fade in (bottom-top)',
	'fade in (wavey)',
	'fade in (slicey)',
	'none',
	'blink in',
	'stay below screen',
	'slowly fall, play Dancing Mad',
}

local formationMusicNames = {
	'regular',
	'boss',
	'atmaweapon',
	'returners theme',
	'minecart',
	'dancing mad',
	'no change',
	'no change',
}

local Formation2 = ff6struct{
	ctypeOnly = true,
	fields = {
		-- 0:
		{intro = 'uint8_t:4'},	-- how the monsters enter
		{noNormal = 'uint8_t:1'},
		{noBack = 'uint8_t:1'},
		{noPincer = 'uint8_t:1'},
		{noSide = 'uint8_t:1'},
		-- 1:
		{unknown_1_0 = 'uint8_t:1'},
		{noFanFare = 'uint8_t:1'},
		{noJokerDoom = 'uint8_t:1'},
		{noLeap = 'uint8_t:1'},
		{unknown_1_4 = 'uint8_t:1'},
		{unknown_1_5 = 'uint8_t:1'},
		{unknown_1_6 = 'uint8_t:1'},
		{hasBattleChars = 'uint8_t:1'},
		-- 2:
		{battleChars = uint8_t},	-- index into game.battleChars
		-- 3:
		{cantRun = 'uint8_t:1'},
		{notOnVeldt = 'uint8_t:1'},
		{noPreEmptiveAttack = 'uint8_t:1'},
		{music = 'uint8_t:3'},
		{unknown_3_6 = 'uint8_t:1'},
		{continuousMusic = 'uint8_t:1'},
	},
	metatable = function(mt)
		local oldFieldToString = mt.fieldToString
		mt.fieldToString = function(self, key, ctype)
			if key == 'intro' then
				return '"'..formationIntroNames[self[key]+1]..'"'
			end
			if key == 'music' then
				return '"'..formationMusicNames[self[key]+1]..'"'
			end
			return oldFieldToString(self, key, ctype)
		end
	end,
}
assert.eq(ffi.sizeof(Formation2), 4)

local BattleCharacter = struct{
	ctypeOnly = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,
	packed = true,

	fields = {
		-- TODO union.
		-- 0xff = none, otherwise 0x40 = enemy, 0x80 = hidden
		{name='character', type='uint8_t:6'},
		{name='enemy', type='uint8_t:1'},
		{name='hidden', type='uint8_t:1'},

		{name='graphics', type=uint8_t},	-- same as npcs?
		{name='monster', type=uint8_t},		-- + 0x100 into the monster list to find what monster it is
		{name='pos', type=XY8b},
	},
}
assert.eq(ffi.sizeof(BattleCharacter), 5)

-- referenced by Formation2.hasBattleChars && .battleChars
local BattleCharacters = struct{
	ctypeOnly = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,
	packed = true,

	fields = {
		-- 0:
		{name='hideName', type='uint8_t:1'},
		{name='unknown_0_1', type='uint8_t:1'},
		{name='unknown_0_2', type='uint8_t:1'},
		{name='unknown_0_3', type='uint8_t:1'},
		{name='unknown_0_4', type='uint8_t:1'},
		{name='unknown_0_5', type='uint8_t:1'},
		{name='unknown_0_6', type='uint8_t:1'},
		{name='hideParty', type='uint8_t:1'},
		-- 1:
		{name='background', type=uint8_t},
		-- 2:
		-- unlike Formation, BattleCharacters doesn't necessarily have something here.  in fact, idk why this is flagged.
		{name='valid1', type='uint8_t:1'},
		{name='valid2', type='uint8_t:1'},
		{name='valid3', type='uint8_t:1'},
		{name='valid4', type='uint8_t:1'},
		{name='valid5', type='uint8_t:1'},
		{name='valid6', type='uint8_t:1'},
		{name='unknown_2_6', type='uint8_t:1'},
		{name='unknown_2_7', type='uint8_t:1'},
		-- 3:
		{name='song', type=uint8_t},
		-- 4-23:
		{name='chars', type=arrayType(BattleCharacter, 4)},
	},
}
assert.eq(ffi.sizeof(BattleCharacters), 24)

local MonsterRandomBattleEntry = ff6struct{
	ctypeOnly = true,
	fields = {
		{formation = 'uint16_t:15'},			-- only 10 bits are used, since thats all you need to index numFormations = 0x240
		{chooseFromNextFour = 'uint16_t:1'},	-- only set for random battle #0x70: Behemoth, Ninja x2, {Brainpain x2, Misfit, Apokrypohs}, Dragon
	},
}
assert.eq(ffi.sizeof(MonsterRandomBattleEntry), 2)

local MonsterRandomBattleEntry2 = createVec{
	ctypeOnly = true,
	ctype = MonsterRandomBattleEntry,
	dim = 2,
}

local MonsterRandomBattleEntry4 = createVec{
	ctypeOnly = true,
	ctype = MonsterRandomBattleEntry,
	dim = 4,
}

local terrainTypes = {'grass', 'forest', 'desert', 'dirt'}
local WorldSectorRandomBattlesPerTerrain = ff6struct{
	ctypeOnly = true,
	fields = {
		-- fields match terrainTypes
		-- each is a ref to monsterRandomBattles[]
		{grass = uint8_t},
		{forest = uint8_t},
		{desert = uint8_t},
		{dirt = uint8_t},
	},
}

local encounterRateNames = {'normal', 'low', 'high', 'none'}
local WorldSectorRandomBattleEncounterRates = ff6struct{
	ctypeOnly = true,
	fields = {
		-- fields match terrainTypes
		-- indexes are into encounterRateNames[]
		{grass = 'uint8_t:2'},
		{forest = 'uint8_t:2'},
		{desert = 'uint8_t:2'},
		{dirt = 'uint8_t:2'},
	},
}
assert.eq(ffi.sizeof(WorldSectorRandomBattleEncounterRates), 1)

-- the first 'numMonsters' overlaps
-- then there's 32 more
-- the first 27 of those are espers
-- the last 5 are unknown/unused
-- TODO there are 0x19f of these, not 0x180 ...
-- ... same with the monster stat table?
local MonsterSprite = struct{
	ctypeOnly = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,
	packed = true,
	fields = {
		{name='offset', type='uint16_t:15'},	-- 0.0 - 1.6
		{name='_3bpp', type='uint16_t:1'},		-- 1.7
		{name='palHi', type='uint8_t:7'},		-- 2.0 - 2.6
		{name='tile16', type='uint8_t:1'},		-- 2.7
		{name='palLo', type=uint8_t},			-- 3.0 - 3.7
		{name='tileMaskIndex', type=uint8_t},	-- 4.0 - 4.7
	},
	metatable = function(mt)
		mt.typeToString = fieldsToHex
		function mt:getPaletteIndex()
			return self.palLo | (self.palHi << 8)
		end
	end,
}
assert.eq(ffi.sizeof(MonsterSprite), 5)

---------------- ITEMS ----------------

local numItems = 0x100

local ItemRef = reftype{
	ctypeOnly = true,
	getter = function(i)
		if i == 0xff then return nil end
		return gameC.itemNames[i]
	end,
	getterSkipNone = true,
}

local itemUseAbilityNames = {
	'nothing',	-- 00
	'magicite',
	'superball',
	'smoke bomb',
	'elixer, megalixer',
	'warp stone',
	'dried meat',
}

local itemSpecialAbilityNames = {
	'nothing',	-- 00
	'randomally steals',
	'transforms at level up, grows as HP increases',
	'randomally dispatches an enemy',
	'double damage to humans',
	'absorbs damage as HP',
	'absorbs damage as MP',
	'uses MP for mortal blow',
	'whatever a hawk eye does ???',
	'dice - what dice do',
	'gains power as HP decreases',
	'randomally casts wind slash',
	'heals person',
	'randomally dices up an enemy',
	'uses MP for mortal blow, may break',
	'uses MP for mortal blow',
}

local Item = ff6struct{
	ctypeOnly = true,
	fields = {
		-- 0x00:
		{type = 'uint8_t:4'},		-- not the same as 'itemTypeNames'
		{throwable = 'uint8_t:1'},
		{useInBattle = 'uint8_t:1'},
		{useInMenu = 'uint8_t:1'},
		{unused_0_7 = 'uint8_t:1'},		-- only here for the ptr union size calc in struct.lua
		-- 0x01:
		{equip = EquipFlags},
		-- 0x03:
		{spellLearn = SpellLearn},
		-- 0x05:
		{reduceRandomBattles = 'uint8_t:1'},	-- charm bangle
		{preventRandomBattles = 'uint8_t:1'},	-- moogle charm
		{unused_5_2 = 'uint8_t:3'},
		{sprintWhileWalking = 'uint8_t:1'},		-- sprint shoes
		{unused_5_6 = 'uint8_t:1'},
		{recoverHPWhileWalking = 'uint8_t:1'},	-- tintinabar
		-- 0x06:
		{immuneToEffect1 = Effect1},
		-- 0x07:
		{immuneToEffect2 = Effect2},
		-- 0x08:
		{givesEffect3 = Effect3},
		-- 0x09:
		{raisePhysDamage = 'uint8_t:1'},
		{raiseMagicDamage = 'uint8_t:1'},
		{raiseHPByQuarter = 'uint8_t:1'},
		{raiseHPByHalf = 'uint8_t:1'},
		{raiseHPByEighth = 'uint8_t:1'},
		{raiseMagicDefense = 'uint8_t:1'},
		{raiseMPByHalf = 'uint8_t:1'},
		{raiseMPByEighth = 'uint8_t:1'},
		-- 0x0a:
		{raisePreEmptiveAttackRate = 'uint8_t:1'},
		{preventBackAttack = 'uint8_t:1'},
		{changeFightToJump = 'uint8_t:1'},
		{changeMagicToXMagic = 'uint8_t:1'},
		{changeSketchToControl = 'uint8_t:1'},
		{changeSlotToGPRain = 'uint8_t:1'},
		{changeStealToCapture = 'uint8_t:1'},
		{changeJumpToXJump = 'uint8_t:1'},
		-- 0x0b:
		{raiseStealRate = 'uint8_t:1'},
		{unused_b_1 = 'uint8_t:1'},
		{raiseSketchRate = 'uint8_t:1'},
		{raiseControlRate = 'uint8_t:1'},
		{alwaysHit = 'uint8_t:1'},				-- sniper sight
		{spellsCostHalf = 'uint8_t:1'},
		{spellsCostsOne = 'uint8_t:1'},
		{raiseVigorByHalf = 'uint8_t:1'},
		-- 0x0c:
		{changeFightToXFight = 'uint8_t:1'},
		{randomlyCounterAttacks = 'uint8_t:1'},
		{randomlyEvadesAttacks = 'uint8_t:1'},
		{holdOneWeaponWithTwoHands = 'uint8_t:1'},
		{holdTwoWeaponsAtOnce = 'uint8_t:1'},
		{canEquipMeritAwardCompat = 'uint8_t:1'},
		{protectsPartyMembersNearFatal = 'uint8_t:1'},
		{unused_c_7 = 'uint8_t:1'},
		-- 0x0d:
		{castShellWhenNearFatal = 'uint8_t:1'},
		{castSafeWhenNearFatal = 'uint8_t:1'},
		{castReflectWhenNearFatal = 'uint8_t:1'},	-- not used
		{doubleExpGained = 'uint8_t:1'},		-- exp egg
		{gainAllGoldPossible = 'uint8_t:1'},			-- cat hood
		{unused_d_5 = 'uint8_t:2'},
		{undead = 'uint8_t:1'},
		-- 0x0e:
		{targeting = Targeting},	-- Targeting for Tool, what about others?
		-- 0x0f:
		-- TODO UNION
		{element_weaponDamage_equipHalfDamage = Element},
		-- 0x10:
		{vigor = 'uint8_t:4'},
		{speed = 'uint8_t:4'},
		-- 0x11:
		{stamina = 'uint8_t:4'},
		{magicPower = 'uint8_t:4'},
		-- 0x12:
		{casts = 'uint8_t:6'},		-- should be SpellRef, but it looks like you can't use structs with bitfields
		{castsOnAttack = 'uint8_t:1'},
		{castsOnItemUse = 'uint8_t:1'},	-- "destroy if used"
		-- TODO for itemtype-items, this is 'attributesRemoved'
		-- 0x13:
		{protectFromMortalMagicAttacks = 'uint8_t:1'},	-- memento ring
		{swordTech = 'uint8_t:1'},
		{unused_13_2 = 'uint8_t:1'},
		{restoresHP = 'uint8_t:1'},
		{restoresMP = 'uint8_t:1'},
		{sameDamageFromBackRow = 'uint8_t:1'},	-- for Item this is "remove attributes instead of give"
		{twoHands = 'uint8_t:1'},
		{runic = 'uint8_t:1'},
		-- 0x14:
		-- TODO UNION
		{battlePower_defense = uint8_t},
		-- 0x15:
		{hitChance_magicDefense = uint8_t},	-- for Item this is Effect1 attributes given/removed
		-- 0x16:
		{elementsAbsorb = Element},
		-- 0x17:
		{elementsImmune = Element},
		-- 0x18:
		{elementsWeak = Element},
		-- 0x19:
		{givesEffect2 = Effect2},
		-- 0x1a:
		{evade = 'uint8_t:4'},
		{magicBlock = 'uint8_t:4'},	-- 0..5 => 0..5, 6..10 => -1..-5
		-- 0x1b:
		-- item type: item ability
		-- non-item type: evade:4, special ability:4
		{itemUseAbility = 'uint8_t:4'},
		{itemSpecialAbility = 'uint8_t:4'},
		-- 0x1c:
		-- sell price is half of buy price
		{price = uint16_t},
	},
	metatable = function(mt)
		local oldFieldToString = mt.fieldToString
		mt.fieldToString = function(self, name, ctype)
			if name == 'casts' then
				local i = self[name]
				if i == 0xff then return nil end
				return '"'..getSpellName(i)..'"'
			elseif name == 'itemUseAbility' then
				local s = itemUseAbilityNames[self[name]+1]
				return s and '"'..s..'"' or tostring(self[name])
			elseif name == 'itemSpecialAbility' then
				local s = itemSpecialAbilityNames[self[name]+1]
				return s and '"'..s..'"' or tostring(self[name])
			end
			return oldFieldToString(self, name, ctype)
		end
	end,
}
assert.eq(ffi.offsetof(Item, 'type'), 0)
assert.eq(ffi.offsetof(Item, 'spellLearn'), 3)
assert.eq(ffi.offsetof(Item, 'raiseStealRate'), 0x0b)
assert.eq(ffi.offsetof(Item, 'changeFightToXFight'), 0x0c)
assert.eq(ffi.sizeof(Item), 0x1e)

local ItemColosseumInfo = ff6struct{
	ctypeOnly = true,
	fields = {
		{monster = MonsterRef},
		{unknown = uint8_t},	-- always 64.  worth experimenting to see if bit 0 here is for the monster ref?
		{itemWon = ItemRef},
		{hideName = uint8_t},	-- 0 = no, 255 = yes
	},
}
assert.eq(ffi.sizeof(ItemColosseumInfo), 4)

local RareItemName = Str13
local numRareItems = 20

---------------- MONSTERS ----------------

local monsterSpecialAttackDescs = table()
for i=1,8 do
	monsterSpecialAttackDescs:insert('inflict '..Effect1.options[i])
end
for i=1,8 do
	monsterSpecialAttackDescs:insert('inflict '..Effect2.options[i])
end
for i=1,8 do
	monsterSpecialAttackDescs:insert('inflict '..Effect3.options[i])
end
for i=1,8 do
	monsterSpecialAttackDescs:insert('inflict '..Effect4.options[i])
end
assert.len(monsterSpecialAttackDescs, 32)
for i=32,47 do
	monsterSpecialAttackDescs:insert(((i-32)/2+1.5)..'x damage')
end
assert.len(monsterSpecialAttackDescs, 48)
monsterSpecialAttackDescs:insert'drain HP'
monsterSpecialAttackDescs:insert'drain MP'
-- just reflect, or all effects?
monsterSpecialAttackDescs:insert'remove reflect'
-- and value 63 is used by SkullDrgn...
monsterSpecialAttackDescs[64] = 'skull dragon'

local Monster = ff6struct{
	ctypeOnly = true,
	fields = {
		-- 0x00:
		{speed = uint8_t},		-- rpglegion says speed
		-- 0x01:
		{battlePower = uint8_t},	-- rpglegion says battle power
		-- 0x02:
		{hitChance = uint8_t},
		-- 0x03:
		{evade = uint8_t},
		-- 0x04:
		{magicBlock = uint8_t},
		-- 0x05:
		{defense = uint8_t},
		-- 0x06:
		{magicDefense = uint8_t},
		-- 0x07:
		{magicPower = uint8_t},
		-- 0x08:
		{hp = uint16_t},
		-- 0x0a:
		{mp = uint16_t},
		-- 0x0c:
		{exp = uint16_t},
		-- 0x0e:
		{gold = uint16_t},
		-- 0x10:
		{level = uint8_t},
		-- 0x11:
		{metamorphSet = 'uint8_t:5'},		-- TODO metamorphSetRef_t ?
		{metamorphResist = 'uint8_t:3'},
		-- 0x12:
		{livesByMp = 'uint8_t:1'},
		{unused_12_1 = 'uint8_t:1'},
		{hideName = 'uint8_t:1'},
		{unused_12_3 = 'uint8_t:1'},
		{human = 'uint8_t:1'},
		{unused_12_5 = 'uint8_t:1'},
		{critHitIfImp = 'uint8_t:1'},
		{undead = 'uint8_t:1'},
		-- 0x13:
		{hardToRun = 'uint8_t:1'},
		{attackFirst = 'uint8_t:1'},
		{cantSuplex = 'uint8_t:1'},
		{cantRun = 'uint8_t:1'},
		{cantScan = 'uint8_t:1'},
		{cantSketch = 'uint8_t:1'},
		{specialEvent = 'uint8_t:1'},
		{cantControl = 'uint8_t:1'},
		-- 0x14:
		{immuneToEffect1 = Effect1},
		-- 0x15:
		{immuneToEffect2 = Effect2},
		-- 0x16:
		{elementsHalfDamage = Element},
		-- 0x17:
		{elementsAbsorb = Element},
		-- 0x18:
		{elementsNoEffect = Element},
		-- 0x19:
		{elementsWeak = Element},
		-- 0x1a:
		{fightAnimation = uint8_t},
		-- 0x1b:
		{hasEffect1 = Effect1},
		-- 0x1c:
		{hasEffect2 = Effect2},
		-- 0x1d:
		{hasEffect3 = Effect3},
		-- 0x1e:
		-- for some reason I thought this byte was Effect4 ...
		{unused_1e_0 = 'uint8_t:1'},
		{Speck = 'uint8_t:1'},
		{unused_1e_2 = 'uint8_t:5'},
		{Paranha = 'uint8_t:1'},
		-- 0x1f:
		{specialAttack = 'uint8_t:6'},
		{specialAttackDealsNoDamage = 'uint8_t:1'},
		{specialAttackCantMiss = 'uint8_t:1'},
	},
	metatable = function(mt)
		local oldFieldToString = mt.fieldToString
		mt.fieldToString = function(self, name, ctype)
			if name == 'specialAttack' then
				local s = monsterSpecialAttackDescs[self[name]+1]
				return s and '"'..s..'"' or tostring(self[name])
			end
			return oldFieldToString(self, name, ctype)
		end
	end,
}
assert.eq(ffi.sizeof(Monster), 0x20)

local MonsterItem = ff6struct{
	ctypeOnly = true,
	fields = {
		{rareSteal = ItemRef},
		{commonSteal = ItemRef},
		{rareReceive = ItemRef},
		{commonReceive = ItemRef},
	},
}

local SpellRef2 = createVec{
	ctypeOnly = true,
	ctype = SpellRef,
	dim = 2,
}
assert.eq(ffi.sizeof(SpellRef2), 2)

local SpellRef4 = createVec{
	ctypeOnly = true,
	ctype = SpellRef,
	dim = 4,
}
assert.eq(ffi.sizeof(SpellRef4), 4)

local ItemRef4 = createVec{
	ctypeOnly = true,
	ctype = ItemRef,
	dim = 4,
}
assert.eq(ffi.sizeof(ItemRef4), 4)

---------------- CHARACTERS ----------------

local numLevels = 98

local MenuName = Str7

local MenuNameRef = reftype{
	ctypeOnly = true,
	getter = function(i)
		if i < 0 or i >= countof(gameC.menuNames) then return end
		return gameC.menuNames[i]
	end,
}

local MenuNameRef4 = createVec{
	ctypeOnly = true,
	dim = 4,
	ctype = MenuNameRef,
}

local ItemRef2 = createVec{
	ctypeOnly = true,
	ctype = ItemRef,
	dim = 2,
}

local Character = ff6struct{
	ctypeOnly = true,
	fields = {
		{hp = uint8_t},
		{mp = uint8_t},
		{menu = MenuNameRef4},
		{vigor = uint8_t},
		{speed = uint8_t},
		{stamina = uint8_t},
		{magicPower = uint8_t},
		{battlePower = uint8_t},	-- note: equipping nothing gives +10 to battle power
		{defense = uint8_t},
		{magicDefense = uint8_t},
		{evade = uint8_t},
		{magicBlock = uint8_t},
		-- or should these all be an itemref6_t?
		{lhand = ItemRef},
		{rhand = ItemRef},
		{head = ItemRef},
		{body = ItemRef},
		{relic = ItemRef2},
		{level = uint8_t},
	},
}
assert.eq(ffi.sizeof(Character), 22)

local numCharacters = 0x40	-- allegedly...

local numMogDances = 8

local numSwordTechs = 8

local numBlitzes = 8

local numLores = 24

-- number of sprited playable characters
local numCharacterSprites = 165

-- these are shared between playable and non-playable and map
local numCharacterPalettes = 0x20

local CharHiAndSize = ff6struct{
	ctypeOnly = true,
	fields = {
		{hi = uint8_t},
		{size = uint8_t},	-- in bytes
	},
}
assert.eq(ffi.sizeof(CharHiAndSize), 2)

---------------- MAP ----------------

local shopTypes = {
	'(none)',
	'weapon',
	'armor',
	'item',
	'relic',
	'vendor',
}

local shopPriceTypes = {
	'(none)',
	'2x',
	'1.5x',
	'0.5x with Sabin or Edgar',
}

local ShopInfo = ff6struct{
	ctypeOnly = true,

	fields = {
		{shopType = 'uint8_t:4'},
		{priceType = 'uint8_t:4'},
	},

	metatable = function(mt)
		local oldFieldToString = mt.fieldToString
		-- too bad C can't do bitfield-structs ...
		mt.fieldToString = function(self, name, ctype)
			if name == 'shopType' then
				local v = self[name]
				if v == 0 then return nil end
				local s = shopTypes[v+1]
				return s and '"'..s..'"' or tostring(self[name])
			elseif name == 'priceType' then
				local v = self[name]
				if v == 0 then return nil end
				local s = shopPriceTypes[v+1]
				return s and '"'..s..'"' or tostring(self[name])
			end
			return oldFieldToString(self, name, ctype)
		end
	end,
}

local ItemRef8 = createVec{
	ctypeOnly = true,
	ctype = ItemRef,
	dim = 8,
}

local Shop = ff6struct{
	ctypeOnly = true,
	fields = {
		{shopinfo = ShopInfo},
		{items = ItemRef8},
	}
}
assert.eq(ffi.sizeof(Shop), 9)

local numMapNames = 448	-- 146 entries are used, the rest are 0xffff

local numBattleDialogs = 0x100
local numBattleDialog2s = 0x100
local numBattleMessages = 0x100

local numPositionedText = 5	-- might actually be lower


local MapColorMath = ff6struct{
	ctypeOnly = true,
	fields = {
		{cm = 'uint8_t:6'},	-- which layers to apply colormath (blending) to.  0=layer1, 1=layer2, 2=layer3, 3=layer4, 4=sprites, 5=back area
		{half = 'uint8_t:1'},
		{subtract = 'uint8_t:1'},
		{main = uint8_t},	-- which main buffer layers to render
		{sub = uint8_t},	-- which sub-buffer layers to render
	},
}
assert.eq(ffi.sizeof(MapColorMath), 3)

local MapScroll = struct{
	ctypeOnly = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,
	packed = true,
	fields = {
		{name='layer23vels', type=arrayType(XY8sb, 2)},			-- 0-1, 2-3
		{name='layer23parallax', type=arrayType(XY8b, 2)},		-- 4-5, 6-7
	},
}
assert.eq(ffi.sizeof(MapScroll), 8)

local MapNameRef = reftype{
	ctypeOnly = true,
	getter = function(i)
		if i < 0 or i >= #game.mapNames then return end
		return game.mapNames[i]
	end,
}

local Map = struct{
	ctypeOnly = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,
	packed = true,
	fields = {
		{name='name', type=MapNameRef},							-- 0
		{name='allowXZone', type='uint8_t:1'},					-- 1.0 ... is this ever set? maybe it is "disableXZone" ?
		{name='allowWarp', type='uint8_t:1'},					-- 1.1
		{name='wavyLayer3', type='uint8_t:1'},					-- 1.2
		{name='wavyLayer2', type='uint8_t:1'},					-- 1.3
		{name='wavyLayer1', type='uint8_t:1'},					-- 1.4
		{name='enableSpotlights', type='uint8_t:1'},			-- 1.5
		{name='unknown_1_6', type='uint8_t:1'},					-- 1.6
		{name='showTimer', type='uint8_t:1'},					-- 1.7
		{name='battleBG', type='uint8_t:7'},					-- 2.0-6
		{name='layer3Priority', type='uint8_t:1'},				-- 2.7
		{name='unknown_3', type=uint8_t},						-- 3
		{name='tileProps', type=uint8_t},						-- 4		mapTilePropsOffsets[]

		{name='attacks', type='uint8_t:7'},						-- 5.0-6
		{name='enableBattles', type='uint8_t:1'},				-- 5.7
		{name='windowMask', type='uint8_t:2'},					-- 6.0-6.1: 0=default, 1=imperial camp, 2=ebot's rock, 3=kefka's tower spotlight
		{name='unknown_6_2', type='uint8_t:6'},					-- 6.2-6.7

		-- I can't just put these fields into the base struct... it says "NYI: packed bit fields"
		-- but if I nest them as an anonymous struct ... works fine
		{type = struct{
			union = true,
			anonymous = true,
			tostringFields = true,
			tostringOmitFalse = true,
			tostringOmitNil = true,
			tostringOmitEmpty = true,
			packed = true,
			fields = {

				{type = struct{
					anonymous = true,
					tostringFields = true,
					tostringOmitFalse = true,
					tostringOmitNil = true,
					tostringOmitEmpty = true,
					fields = {
						{name='gfx1', type='uint32_t:7'},				-- 7.0-7.6
						{name='gfx2', type='uint32_t:7'},				-- 7.7-8.5
						{name='gfx3', type='uint32_t:7'},				-- 8.6-9.4
						{name='gfx4', type='uint32_t:7'},				-- 9.5-a.3
						{name='unionpadding_a_4', type='uint32_t:4', no_iter=true},	-- a.4-a.7
					},
					metatable = function(mt)
						mt.typeToString = fieldsToHex
					end,
				}},

				{type = struct{
					anonymous = true,
					tostringFields = true,
					tostringOmitFalse = true,
					tostringOmitNil = true,
					tostringOmitEmpty = true,
					packed = true,
					fields = {
						{name='unionpadding_7_0', type=uint16_t, no_iter=true},			-- 7.0-8.7

						{type = struct{
							anonymous = true,
							tostringFields = true,
							tostringOmitFalse = true,
							tostringOmitNil = true,
							tostringOmitEmpty = true,
							fields = {

								{name='unionpadding_9_0', type='uint32_t:12', no_iter=true},	-- 9.0-a.3
								{name='gfxLayer3', type='uint32_t:6'},			-- a.4-b.1
								{name='tileset1', type='uint32_t:7'},			-- b.2-c.0		mapTilesets[]
								{name='tileset2', type='uint32_t:7'},			-- c.1-d.7

							},
						}},
					},
					metatable = function(mt)
						mt.typeToString = fieldsToHex
					end,
				}},

			},
		}},

		{
			type = struct{
				anonymous = true,
				tostringFields = true,
				tostringOmitFalse = true,
				tostringOmitNil = true,
				tostringOmitEmpty = true,
				fields = {
					{name='layout1', type='uint32_t:10'},		-- 0xd.0-9		mapLayouts[]
					{name='layout2', type='uint32_t:10'},		-- 0xd.10-19
					{name='layout3', type='uint32_t:10'},		-- 0xd.20-29
					{name='unknown_d_30', type='uint32_t:2'},	-- 0xd.30-31
				},
				metatable = function(mt)
					mt.typeToString = fieldsToHex
				end,
			},
		},
		{name='mapOverlayProperties', type=uint8_t},			-- 0x11			index into mapOverlayPropsOfs ... layer 4?
		{name='layer2Pos', type=XY8sb},							-- 0x12
		{name='layer3Pos', type=XY8sb},							-- 0x14
		{name='scroll', type=uint8_t},							-- 0x16			index into mapScrolls
		{name='layer2HeightLog2Minus4', type='uint8_t:2'},		-- 0x17.2-3
		{name='layer2WidthLog2Minus4', type='uint8_t:2'},		-- 0x17.0-1
		{name='layer1HeightLog2Minus4', type='uint8_t:2'},		-- 0x17.4-5	layer1Height = 1 << (layer1HeightLog2Minus4 + 4)
		{name='layer1WidthLog2Minus4', type='uint8_t:2'},		-- 0x17.6-7	layer1Width = 1 << (layer1WidthLog2Minus4 + 4)
		{name='unknown_18_0', type='uint8_t:4'},				-- 0x18.0-3
		{name='layer3HeightLog2Minus4', type='uint8_t:2'},		-- 0x18.6-7
		{name='layer3WidthLog2Minus4', type='uint8_t:2'},		-- 0x18.4-5
		{name='palette', type=uint8_t},							-- 0x19
		{name='palAnim', type=uint8_t},							-- 0x1a 	index into game.mapPalAnim[map.palAnim<<1]
		{name='animatedLayers1And2', type='uint8_t:5'},			-- 0x1b.0-4
		{name='animatedLayer3', type='uint8_t:3'},				-- 0x1b.5-7	index into game.mapAnimGraphicsLayer3Ofs
		{name='music', type=uint8_t},							-- 0x1c
		{name='unknown_1d', type=uint8_t},						-- 0x1d
		-- map 21, size is {44,52}, tiles are defined up to {46,54} ... why is it 2 less?
		{name='size', type=XY8b},								-- 0x1e
		{name='colorMath', type=uint8_t},						-- 0x20
	},
	metatable = function(mt)
		mt.typeToString = fieldsToHex
	end,
}
assert.eq(ffi.sizeof(Map), 0x21)

local MapTileProps = ff6struct{
	ctypeOnly = true,
	fields = {
		{zLevel = 'uint16_t:3'},				-- 0.0-0.2 = 0=none 1=upstairs 2=downstairs 3=upstairs & downstairs 4=bridge
		{topSpritePriority = 'uint16_t:1'},		-- 0.3
		{bottomSpritePriority = 'uint16_t:1'},	-- 0.4
		{door = 'uint16_t:1'},					-- 0.5
		{stairsUpRight = 'uint16_t:1'},			-- 0.6
		{stairsUpLeft = 'uint16_t:1'},			-- 0.7
		{passableRight = 'uint16_t:1'},			-- 1.0
		{passableLeft = 'uint16_t:1'},			-- 1.1
		{passableDown = 'uint16_t:1'},			-- 1.2
		{passableUp = 'uint16_t:1'},			-- 1.3
		{unknown_1_4 = 'uint16_t:1'},			-- 1.4
		{unknown_1_5 = 'uint16_t:1'},			-- 1.5
		{ladder = 'uint16_t:1'},				-- 1.6
		{passableNPC = 'uint16_t:1'},			-- 1.7
	},
}
assert.eq(ffi.sizeof(MapTileProps), 2)

local uint16_4_t = createVec{
	ctypeOnly = true,
	ctype = uint16_t,
	dim = 4,
}

local MapAnimProps = ff6struct{
	ctypeOnly = true,
	fields = {
		{speed = uint16_t},		-- 0-1
		{frames = uint16_4_t},	-- 2-9
	},
}
assert.eq(ffi.sizeof(MapAnimProps), 0xa)

local uint16_8_t = createVec{
	ctypeOnly = true,
	ctype = uint16_t,
	dim = 8,
}

local MapAnimPropsLayer3 = ff6struct{
	ctypeOnly = true,
	fields = {
		{speed = uint16_t},		-- 0-1
		{size = uint16_t},		-- 2-3
		{frames = uint16_8_t},	-- 4-0x13
	},
}
assert.eq(ffi.sizeof(MapAnimPropsLayer3), 0x14)

local MapPalAnim = ff6struct{
	ctypeOnly = true,
	fields = {
		-- inc this many colors before resetting animation
		-- numFrames is 1 for type=1 cycle anim, does "reset" for those really mean "increment" ? but then why separate numFrames and frameCounter?
		-- numFrames makes more sense for ROM pal anim where it needs to track what index it is
		{numFrames = 'uint8_t:4'},

		{type = 'uint8_t:4'},			-- 0=none, 1=cycle, 2=custom, 3=pulse, 8=disabled
		{frameDelay = uint8_t},			-- inc this many frames before advancing color
		{firstColor_x2 = uint8_t},		-- firstColor_x2 = firstColor<<1
		{numColors_x2_1 = uint8_t},		-- numColors_x2_1 = (numColors-1)<<1

		-- type == 2, all Doma castle:
		-- $26f200 - $26f300 = rom-palette info for mapPalAnim[6] (ofs 0, numColors=16, numFrames=8) ... 8*16*2 = 256
		-- $26f300 - $26f380 = rom-palette info for mapPalAnim[10] (ofs +0x100, numColors=16, numFrames=4) ... 4*16*2 = 128
		-- $26f380 - $26f400 = rom-palette info for mapPalAnim[11] (ofs +0x180, numColors=8, numFrames=4) ... 4*8*2 = 64
		{customOffset = uint16_t},		-- offset into game.mapPalAnimCustomData[]
	},
}
assert.eq(ffi.sizeof(MapPalAnim), 6)
--[[
there's 20 of these in a row. 2 per 10
the 10 are:
	River
	Lava/Cyan's Dream
	Imperial Camp
	Beach
	Doma Castle
	Waterfall
	Narshe
	Kefka's Tower
	Darill's Tomb
--]]



local mapTilesetOfsAddr = 0x1fba00

local Treasure = ff6struct{
	ctypeOnly = true,
	fields = {
		{pos = XY8b},					-- 0-1
		{flag = 'uint16_t:9'},			-- 2.0-3.0	= bitflag into game state data
		{unused_2_1 = 'uint16_t:1'},	-- 3.1		= does this bit go in 'flag' too? like in NPC .flag is 10 bits...
		{unused_2_2 = 'uint16_t:1'},	-- 3.2
		{empty = 'uint16_t:1'},			-- 3.3		= set iff type == 0 i.e. empty
		{unused_2_4 = 'uint16_t:1'},	-- 3.4
		{type = 'uint16_t:3'},			-- 3.5-3.7	= 0=empty, 1=monster, 2=item, 4=gp
		-- depends on 'type':
		-- ... union plz.
		{battleOrItemOrGP = uint8_t},	-- GP is x100
	},
	metatable = function(mt)
		mt.__tostring = function(self)
			local contents
			-- why do they even need the .empty extra flag for?
			if self.type == 0 then
				contents = 'empty=true'
			elseif self.type == 1 then
				local formationIndex = game.monsterEventBattles[self.battleOrItemOrGP].s[0].formation
				local formation = formationIndex >= 0 and formationIndex < game.countof(game.formations) and game.formations + formationIndex
				contents = 'monsterBattle="'..(
					formation and formation:getDesc() or 'nil'
				)..'"'
			elseif self.type == 2 then
				contents = 'item="'..tostring(gameC.itemNames[self.battleOrItemOrGP])..'"'
			elseif self.type == 4 then
				contents = 'GP='..(self.battleOrItemOrGP * 100)
			else
				contents = 'unknownType='..self.type
			end
			return '{'
				..'pos='..self.pos
				..', flag='..self.flag
				..', '..contents
				..'}'
		end
	end,
}
assert.eq(ffi.sizeof(Treasure), 5)

--[[
NPC types: normal, special, animated
separate structures or separate anonymous unions? thanks to bitfield alignment there would be lots of matching identical names, welp, the compiler can pick and it won't matter.
looking at everything8215/ff6/src/event/npc_prop.asm ...

"Special" just means "use vram"
... but how to determine vram versus scriptAddr?


struct NPCNormal {
	// not-special-specific:
	uint32_t scriptAddr:18;			-- 0.0-2.1

	// shared in common
	uint16_t palette:3;				-- 2.2-2.4
	uint16_t scrollingLayer:1;		-- 2.5
	uint16_t flag:10;				-- 2.6-3.7
	uint8_t x:7;					-- 4.0-4.6

	// not-special-specific:
	uint8_t showRider:1;			-- 4.7

	// shared in common
	uint8_t y:6;					-- 5.0-5.5
	uint8_t speed:2;				-- 5.6-5.7
	uint8_t graphics;				-- 6.0-6.7
	uint8_t movement:4;				-- 7.0-7.3
	uint8_t spritePriority:2;		-- 7.4-7.5

	// normal-specific:
	uint8_t vehicle:2;				-- 7.6-7.7
	uint8_t dir:2;					-- 8.0-8.1
	uint8_t dontTurnToPlayer:1;		-- 8.2

	// shared in common
	uint8_t layerPriority:2;		-- 8.3-8.4

	// special-specific
	uint8_t unknown_8_5:3;			-- 8.5-8.7
};

struct NPCAnimated {
	// not-special-specific:
	uint32_t scriptAddr:18;			-- 0.0-2.1

	// shared in common
	uint16_t palette:3;				-- 2.2-2.4
	uint16_t scrollingLayer:1;		-- 2.5
	uint16_t flag:10;				-- 2.6-3.7
	uint8_t x:7;					-- 4.0-4.6

	// not-special-specific:
	uint8_t showRider:1;			-- 4.7

	// shared in common
	uint8_t y:6;					-- 5.0-5.5
	uint8_t speed:2;				-- 5.6-5.7
	uint8_t graphics;				-- 6.0-6.7
	uint8_t movement:4;				-- 7.0-7.3
	uint8_t spritePriority:2;		-- 7.4-7.5

	// animated-specific
	uint8_t animSpeed:2;		-- 7.6-7.7
	uint8_t animType:2;		-- 8.0-8.1
	uint8_t unused_8_2:1;			-- 8.2

	// shared in common
	uint8_t layerPriority:2;		-- 8.3-8.4

	// animation-specific:
	uint8_t animationFrame:3;		-- 8.5-8.7
};

struct NPCSpecialGraphics {
	// special-specific:
	uint8_t vramAddr:7;				-- 0.0-0.6
	uint8_t hflip:1;				-- 0.7
	uint8_t masterNPC:5;			-- 1.0-1.4
	uint8_t masterOffset:3;			-- 1.5-1.7
	uint16_t masterOffsetAxis :1;	-- 2.0 = 0=x, 1=y
	uint16_t isSlave:1;				-- 2.1

	// shared in common
	uint16_t palette:3;				-- 2.2-2.4
	uint16_t scrollingLayer:1;		-- 2.5
	uint16_t flag:10;				-- 2.6-3.7
	uint8_t x:7;					-- 4.0-4.6

	// special-specific:
	//  everything8215's npc_prop.asm calls this "is_special", but if it is also used to store "showRider" then we need another condition
	uint8_t alwaysTrue:1;			-- 4.7

	// shared in common
	uint8_t y:6;					-- 5.0-5.5
	uint8_t speed:2;				-- 5.6-5.7
	uint8_t graphics;				-- 6.0-6.7
	uint8_t movement:4;				-- 7.0-7.3
	uint8_t spritePriority:2;		-- 7.4-7.5

	// special-specific:
	uint8_t isSpecial:2;			-- 7.6-7.7 ... or is this isNotSpecial ?

	// can't tell if this is shared in common with special and animated but not normal .. or if it is just animation specific
	uint8_t animType:2;		-- 8.0-8.1

	// special-specific:
	uint8_t is32x32:1;				-- 8.2

	// shared in common
	uint8_t layerPriority:2;		-- 8.3-8.4

	// special-specific
	uint8_t unknown_8_5:3;			-- 8.5-8.7
};

--]]



local NPC = struct{
	ctypeOnly = true,
	packed = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,
	metatable = function(mt)
		mt.typeToString = fieldsToHex

		mt.getScriptAddr = function(self)
			-- this seems to be the biggest correlator ...
			if self.showRider_or_specialGraphics ~= 0
			-- and i guess this too?
			and self.vehicle_or_animSpeed == 0
			then
				return
			end

			-- ... or does that determine vehicle vs event opcodes?
			return self.script + ffi.offsetof(Game, 'eventScript')
		end

		mt.__tostring = function(self)
			local s = table()
			s:insert'{'
			local sep = ''
			local function addField(field, name)
				name = name or field
				s:insert(sep)
				s:insert(name)
				s:insert'='
				s:insert(tostring(self[field]))
				sep = ', '
			end
			local vehicle = self.vehicle_or_animSpeed
			local specialNPC = self.showRider_or_specialGraphics
			local specialAndNotVehicle = specialNPC ~= 0 and vehicle == 0
			if specialAndNotVehicle then
				addField'vramAddr' -- 0.0-0.6
				addField'hflip'	-- 0.7
				if self.isSlave ~= 0 then
					addField'masterNPC' -- 1.0-1.4
					addField'masterOffset' -- 1.5-1.7
					addField'masterOffsetAxis' -- 2.0
					addField'isSlave'	-- 2.1
				end
			else
				s:insert(('script=0x%06x'):format(self.script + ffi.offsetof(Game, 'eventScript')))	--  0.0-2.1
				sep = ', '
			end

			addField'palette' -- 2.2-2.4
			addField'scrollingLayer' -- 2.5
			addField'flag' -- 2.6-3.7
			addField'x' -- 4.0-4.6

			if specialAndNotVehicle then
				addField('showRider_or_specialGraphics', 'specialGraphics')	-- 4.7
			else
				if vehicle ~= 0 then
					addField('showRider_or_specialGraphics', 'showRider')	-- 4.7
				end
			end
			addField'y' -- 5.0-5.5
			addField'speed' -- 5.6-5.7
			addField'graphics' -- 6.0-6.7
			addField'movement' -- 7.0-7.3
			addField'spritePriority' -- 7.4-7.5
			if self.animation ~= 0 then
				addField('vehicle_or_animSpeed', 'animSpeed') -- 7.6-7.7
				addField('dir_or_animType', 'animType') -- 8.0-8.1
			else
				if not specialAndNotVehicle then
					addField('vehicle_or_animSpeed', 'vehicle') -- 7.6-7.7
				end
				addField('dir_or_animType', 'dir') -- 8.0-8.1
			end
			if specialAndNotVehicle then
				addField('specialGFXSize_or_talkDoesntTurn', 'is32x32') -- 8.2
			else
				addField('specialGFXSize_or_talkDoesntTurn', 'talkDoesntTurn') -- 8.2
			end
			addField'layerPriority' -- 8.3-8.4
			addField'animation' -- 8.5-8.7
			s:insert'}'
			return s:concat()
		end
	end,

	fields = {
		{type=struct{
			union = true,
			anonymous = true,
			packed = true,
			tostringFields = true,
			tostringOmitFalse = true,
			tostringOmitNil = true,
			tostringOmitEmpty = true,
			metatable = function(mt)
				mt.typeToString = fieldsToHex
			end,

			fields = {
				{type=struct{
					anonymous = true,
					packed = true,
					tostringFields = true,
					tostringOmitFalse = true,
					tostringOmitNil = true,
					tostringOmitEmpty = true,
					metatable = function(mt)
						mt.typeToString = fieldsToHex
					end,
					fields = {
						-- invalid when vehicle == 0 && specialGraphics != 0
						-- offset 0xa0000 (game.eventScript)
						{name='script', type='uint32_t:18'},				-- 0.0-2.1

						{name='palette', type='uint32_t:3'},				-- 2.2-2.4
						{name='scrollingLayer', type='uint32_t:1'},			-- 2.5 = 0=layer1, 1=layer2
						{name='flag', type='uint32_t:10'},					-- 2.6-3.7
					},
				}},

				-- valid when vehicle == 0 || specialGraphics != 0
				{type=struct{
					anonymous = true,
					packed = true,
					tostringFields = true,
					tostringOmitFalse = true,
					tostringOmitNil = true,
					tostringOmitEmpty = true,
					metatable = function(mt)
						mt.typeToString = fieldsToHex
					end,
					fields = {
						{name='vramAddr', type='uint8_t:7'},								-- 0.0-0.6
						{name='hflip', type='uint8_t:1'},									-- 0.7
						{name='masterNPC', type='uint8_t:5'},								-- 1.0-1.4
						{name='masterOffset', type='uint8_t:3'},							-- 1.5-1.7
						{name='masterOffsetAxis', type='uint16_t:1'},						-- 2.0 = 0=x, 1=y
						{name='isSlave', type='uint16_t:1'},								-- 2.1
						-- I have a feeling that, with specialGFX, there are more bits assigned to palette
						-- or there's some reason special GFX's palettes all appear wrong
						{name='palette_duplicate', type='uint16_t:3', no_iter=true},		-- 2.2-2.4
						{name='scrollingLayer_duplicate', type='uint16_t:1', no_iter=true},	-- 2.5 = 0=layer1, 1=layer2
						{name='flag_duplicate', type='uint16_t:10', no_iter=true},			-- 2.6-3.7
					},
				}},
			},
		}},

		{name='x', type='uint8_t:7'},								-- 4.0-4.6

-- is "specialGraphic" the same as animation==2 i.e. special?
		-- "specialGraphics" if vehicle == 0 and specialGraphics != 0 then ...
		-- wait, isn't that a circular condition?
		-- otherwise "showRider"
		{name='showRider_or_specialGraphics', type='uint8_t:1'},	-- 4.7

		{name='y', type='uint8_t:6'},								-- 5.0-5.5
		{name='speed', type='uint8_t:2'},							-- 5.6-5.7 = slow to fast
		{name='graphics', type=uint8_t},							-- 6
		{name='movement', type='uint8_t:4'},						-- 7.0-7.3 = 0=none, 1=script, 2=user, 3=random
		{name='spritePriority', type='uint8_t:2'},					-- 7.4-7.5 = 0=normal 1=high 2=low 3=low

		-- "animSpeed" when animation != 0
		-- "vehicle" when animation == 0
		{name='vehicle_or_animSpeed', type='uint8_t:2'},				-- 7.6-7.7 = 0=none 1=chocobo 2=magitek 3=raft

		-- "dir" when animation == 0
		-- "animType" otherwise
		{name='dir_or_animType', type='uint8_t:2'},				-- 8.0-8.1 direction = {up, right, down, left}, type = {one frame, flip horz, two frames, four frames}

		-- "specialGFXSize" when vehicle == 0 && specialGraphics != 0
		-- otherwise "talkDoesntTurn"
		{name='specialGFXSize_or_talkDoesntTurn', type='uint8_t:1'},			-- 8.2.  size: 0=16x16, 1=32x32

		{name='layerPriority', type='uint8_t:2'},					-- 8.3-8.4 0=default 1=top sprite only 2=foreground 3=background

		{name='animation', type='uint8_t:3'},						-- 8.5-8.7
	},
}
assert.eq(ffi.sizeof(NPC), 9)


--[=[
-- this is in Door, maybe in BigDoor, but also in the
local MapDest = ff6struct{
	ctypeOnly = true,
	fields = {
		-- also last 4 bytes of Door:
		{mapIndex = 'uint16_t:9'},		-- 0.0-1.0: maps[]
		{setParentMap = 'uint16_t:1'},	-- 1.1
		{zLevel = 'uint16_t:1'},		-- 1.2
		{showDestName = 'uint16_t:1'},	-- 1.3
		{destFacingDir = 'uint16_t:2'},	-- 1.4-1.5
		{unknown_3_6 = 'uint16_t:2'},	-- 1.6-1.7
		{dest = XY8b},				-- 2-3
	}
}
assert.eq(ffi.sizeof(MapDest), 4)

-- this is the event script cmd for changing maps
local ChangeMapEvent = ff6struct{
	ctypeOnly = true,
	fields = {
		{anonymous=true, type=MapDest},	-- 0.0-4.0

		{vehicle = 'uint8_t:2'},		-- 4.0-4.1
		{unknown_4_2 = 'uint8_t:3'},	-- 4.2-4.4
		{noSizeUpdate = 'uint8_t:1'},	-- 4.5
		{manualFadeIn = 'uint8_t:1'},	-- 4.6
		{enableMapEvent = 'uint8_t:1'},	-- 4.7
	},
}
assert.eq(ffi.sizeof(ChangeMapEvent), 5)
--]=]

local Door = ff6struct{
	ctypeOnly = true,
	fields = {
		{pos = XY8b},					-- 0-1

		-- TODO also MapDest ... anonymous inline?
		{mapIndex = 'uint16_t:9'},		-- 2.0-3.0: maps[]
		{setParentMap = 'uint16_t:1'},	-- 3.1
		{zLevel = 'uint16_t:1'},		-- 3.2 ... TODO "zUpper", to match script.lua's setMap ?
		{showDestName = 'uint16_t:1'},	-- 3.3
		{destFacingDir = 'uint16_t:2'},	-- 3.4-3.5
		{unknown_3_6 = 'uint16_t:2'},	-- 3.6-3.7
		{dest = XY8b},					-- 4-5
	},
}
assert.eq(ffi.sizeof(Door), 6)

local BigDoor = struct{
	ctypeOnly = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,
	packed = true,
	fields = {
		{name='pos', type=XY8b},					-- 0-1
		{name='length', type='uint8_t:7'},			-- 2.0-2.6
		{name='vertical', type='uint8_t:1'},		-- 2.7

		-- TODO everything below is also MapDest ... anonymous inline?
		{
			type = struct{
				anonymous = true,
				tostringFields = true,
				tostringOmitFalse = true,
				tostringOmitNil = true,
				tostringOmitEmpty = true,
				fields = {
					{name='mapIndex', type='uint16_t:9'},		-- 3.0-4.0: maps[]
					{name='setParentMap', type='uint16_t:1'},	-- 3.1
					{name='zLevel', type='uint16_t:1'},			-- 3.2 -- TODO "zUpper" ?
					{name='showDestName', type='uint16_t:1'},	-- 3.3
					{name='destFacingDir', type='uint16_t:2'},	-- 3.4-3.5
					{name='unknown_3_6', type='uint16_t:2'},	-- 3.6-3.7
				},
				metatable = function(mt)
					mt.typeToString = fieldsToHex
				end,
			},
		},
		{name='dest', type=XY8b},					-- 4-5
	},
	metatable = function(mt)
		mt.typeToString = fieldsToHex
	end,
}
assert.eq(ffi.sizeof(BigDoor), 7)

local TouchTrigger = ff6struct{
	ctypeOnly = true,
	fields = {
		{pos = XY8b},
		{script = uint24_t},
	},
	metatable = function(mt)
		mt.getScriptAddr = function(self)
			return self.script:value() + ffi.offsetof(Game, 'eventScript')
		end
	end,
}
assert.eq(ffi.sizeof(TouchTrigger), 5)

local WorldTileProps = ff6struct{
	ctypeOnly = true,
	fields = {
		{blocksChocobo = 'uint16_t:1'},		-- 0.0
		{airshipCantLand = 'uint16_t:1'},	-- 0.1
		{airshipShadow = 'uint16_t:2'},		-- 0.2-3 ... aka elevation?
		{blocksWalking = 'uint16_t:1'},		-- 0.4
		{bottomHalfSemiTransparent = 'uint16_t:1'},	-- 0.5
		{enemyEncounters = 'uint16_t:1'},	-- 0.6
		{unknown_0_7 = 'uint16_t:1'},		-- 0.7
		-- now I can't tell from the ascii art, but its either 1 unused and 3 for background, or its 4 for background ...
		-- https://web.archive.org/web/20250429144337/https://www.ff6hacking.com/wiki/doku.php?id=ff3:ff3us:doc:asm:fmt:world_map_tile_properties
		-- there's 56 total
		-- https://www.spriters-resource.com/snes/ff6/asset/54685/
		-- so ... 6 bits?
		{battleBG = 'uint16_t:4'},			-- 1.0-1.3 aka 0.8-0.11
		{unknown_0_12 = 'uint16_t:1'},		-- 1.4 aka 0.12
		{veldt = 'uint16_t:1'},				-- 1.5 aka 0.13
		{phoenixCave = 'uint16_t:1'},		-- 1.6 aka 0.14
		{kefkasTower = 'uint16_t:1'},		-- 1.7 aka 0.15
	},
}
assert.eq(ffi.sizeof(WorldTileProps), 2)

local BattleBgProps = struct{
	ctypeOnly = true,
	packed = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,
	metatable = function(mt)
		mt.typeToString = fieldsToHex
	end,
	fields = {
		{
			type = struct{
				anonymous = true,
				union = true,
				fields = {
					{
						name = 'graphics1combined',		-- if this is 0xff then graphics1 is invalid.
						type = uint8_t
					},
					{
						type = struct{
							anonymous = true,
							fields = {
								{name='graphics1', type='uint8_t:7'},				-- 0.0-0.6 \_ combined, 0xff = none
								{name='graphics1doubleSized', type='uint8_t:1'},	-- 0.7     /
							},
						},
					},
				},
			},
		},
		{name='graphics2', type=uint8_t},					-- 1: 0xff = none.
		{name='graphics3', type=uint8_t},					-- 2: 0xff = none.
		{name='layout1', type=uint8_t},						-- 3: battleBgLayout[]
		{name='layout2', type=uint8_t},						-- 4:
		{name='palette', type='uint8_t:7'},					-- 5.0-5.6
		{name='wavy', type='uint8_t:1'},					-- 5.7
	},
}
assert.eq(ffi.sizeof(BattleBgProps), 6)

---------------- SRAM ----------------

local CharacterSave = struct{
	ctypeOnly = true,
	packed = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,
	fields = {
		{name='character', type=uint8_t},	-- CharacterNameRef?
		{name='sprite', type=uint8_t},		-- spriteIndex used with getSpriteFrameImage
		{name='name', type=CharacterName},
		{name='level', type=uint8_t},
-- [[ "NYI: packed bit fields" unless I nest them in an anonymous struct.  wonder why.
		{
			type = struct{
				anonymous = true,
				tostringFields = true,
				tostringOmitFalse = true,
				tostringOmitNil = true,
				tostringOmitEmpty = true,
				fields = {
					{name='hp', type=uint16_t},
					{name='hpMax', type='uint16_t:14'},
					{name='hpBoost', type='uint16_t:2'},	-- boost is: 0 = none, 1 = +25%, 2 = +50%, 3 = +12.5%
					{name='mp', type=uint16_t},
					{name='mpMax', type='uint16_t:14'},
					{name='mpBoost', type='uint16_t:2'},
				},
				metatable = function(mt)
					mt.typeToString = fieldsToHex
				end,
			},
		},
--]]
		{name='exp', type=uint24_t},
		{name='effect1', type=Effect1},
		{name='effect4', type=Effect4},			-- only float and interceptor (last two) are used
		--[[
		{name='menus', type=MenuNameRef4},
		--]]
		-- [[ MenuNameRef returns nil for oob, and I think it does this because the struct serialization tests for nil and skips the field entirely, but the underlying vector concats without tostring or test, so..
		{name='menu1', type=MenuNameRef},
		{name='menu2', type=MenuNameRef},
		{name='menu4', type=MenuNameRef},
		{name='menu5', type=MenuNameRef},
		--]]
		{name='vigor', type=uint8_t},
		{name='speed', type=uint8_t},
		{name='stamina', type=uint8_t},
		{name='magicPower', type=uint8_t},
		{name='esper', type=EsperRef},
		{name='rhand', type=ItemRef},
		{name='lhand', type=ItemRef},
		{name='head', type=ItemRef},
		{name='body', type=ItemRef},
		{name='relic', type=ItemRef2},
	},
}
assert.eq(ffi.sizeof(CharacterSave), 0x25)

local CharacterSave16 = createVec{
	ctypeOnly = true,
	ctype = CharacterSave,
	dim = 0x10,
}

local Str12 = makefixedstr(12)

-- why just the first 4 names tho?
local Str12_4 = createVec{
	ctypeOnly = true,
	ctype = Str12,
	dim = 4,
}

local Roster = ff6struct{
	ctypeOnly = true,
	fields = {
		{party = 'uint8_t:3'},
		{place = 'uint8_t:2'},
		{row = 'uint8_t:1'},
		{available = 'uint8_t:1'},
		{leader = 'uint8_t:1'},		-- 'visible' in some notes ...
	},
}
local Roster16 = createVec{
	ctypeOnly = true,
	ctype = Roster,
	dim = 16,
}

-- save slots mirror RAM at [$1600,$2000)
-- https://www.ff6hacking.com/wiki/doku.php?id=ff3:ff3us:doc:asm:ram:field_ram
local SaveSlot = struct{
	ctypeOnly = true,
	packed = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,

	fields = {
		{name='characters', type=CharacterSave16},							-- 0x000 - 0x250
		{name='roster', type=Roster16},										-- 0x250 - 0x260
		{name='gold', type=uint24_t},										-- 0x260 - 0x263
		{name='time', type=uint24_t},										-- 0x263 - 0x266	-- in 30hz increments?
		{name='steps', type=uint24_t},										-- 0x266 - 0x269
		{name='itemTypes', type=arrayType(ItemRef, 256)},					-- 0x269 - 0x369
		{name='itemCounts', type=arrayType(uint8_t, 256)},					-- 0x369 - 0x469
		{name='esperFlags', type=arrayType(uint8_t, 4)},					-- 0x469 - 0x46d
		{name='activeParty', type=uint8_t},									-- 0x46d - 0x46e	-- for when you are in multi-party mode, like phoenix cave / kefka's tower
		{name='spellsLearned', type=arrayType(uint8_t, 12 * 54)},			-- 0x46e - 0x6f6 ... spell learned[12][54]
		{name='morphCounter', type=uint8_t},								-- 0x6f6 - 0x6f7
		{name='swdtechFlags', type=arrayType(uint8_t, 1)},					-- 0x6f7 - 0x6f8	-- wait, in-rom it is 12 bytes per swdtech (right?)
		{name='swdtechNames', type=Str12_4},								-- 0x6f6 - 0x728
		{name='blitzFlags', type=arrayType(uint8_t, 1)},					-- 0x728 - 0x729
		{name='loreFlags', type=arrayType(uint8_t, 3)},						-- 0x729 - 0x72c
		{name='rageFlags', type=arrayType(uint8_t, 32)},					-- 0x72c - 0x74c
		{name='danceFlags', type=arrayType(uint8_t, 1)},					-- 0x74c - 0x74d
		{name='battleSpeed', type='uint8_t:3'},								-- 0x74d - ...
		{name='activeOrWait', type='uint8_t:1'},							--         ...
		{name='messageSpeed', type='uint8_t:3'},							--         ...
		{name='windowOrShort', type='uint8_t:1'},							--         ... - 0x74e
		{name='wallpaper', type='uint8_t:4'},								-- 0x74e - ...
		{name='reequipOrEmpty', type='uint8_t:1'},							--         ...
		{name='monoOrStereo', type='uint8_t:1'},							--         ...
		{name='cursorMemory', type='uint8_t:1'},							--         ...
		{name='activeOrWait', type='uint8_t:1'},							--         ... - 0x74f
		{name='controller2CharacterFlags', type=uint8_t},					-- 0x74f - 0x750 -- bits 0-3 = characters 0-3
		{name='buttonB', type='uint8_t:4'},									-- 0x750 - ...		<- for all button-remapping, values are: 0=start, 1=A, 2=B, 3=X, 4=Y, 5=L, 6=R, 7=select
		{name='buttonA', type='uint8_t:4'},									--         ... - 0x751
		{name='buttonY', type='uint8_t:4'},									-- 0x751 - ...
		{name='buttonX', type='uint8_t:4'},									--         ... - 0x752
		{name='buttonR', type='uint8_t:4'},									-- 0x752 - ...
		{name='buttonL', type='uint8_t:4'},									--         ... - 0x753
		{name='buttonSelect', type='uint8_t:4'},							-- 0x753 - ...
		{name='buttonStart', type='uint8_t:4'},								--         ... - 0x754
		{name='spellOrderIndex', type='uint8_t:3'},							-- 0x754 - ...
		{name='fontWindowPalette', type='uint8_t:3'},						--         ...
		{name='customButtonConfig', type='uint8_t:1'},						--         ...
		{name='controller2Enabled', type='uint8_t:1'},						--         ... - 0x755
		{name='fontColor', type=RGBA5551},									-- 0x755 - 0x757
		{name='windowPalette', type=Palette7_8},							-- 0x757 - 0x7c7
		{name='numSaves', type=uint16_t},									-- 0x7c7 - 0x7c9

		-- 0x7c9 = 'battle variables'
		-- with doom gate's hp at 0x7d3-0x7d4 = byte 10-11 = bits 80-95
		-- cursed shield counter at 0x7d5 = byte 12 = bits 96-103
		-- so wrt the battle flags, the first 4 byte are cut off battle flags (locals), and the last 12 are also cut off, and the rest is saved here.
		{name='battleVars', type=arrayType(uint8_t, 20)},					-- 0x7c9 - 0x7dd
		{name='battleFormationFlags', type=arrayType(uint8_t, 0x40)},		-- 0x7dd - 0x81d = flags of what formations you've encountered, so they can show up on the veldt (fun fact, if all monsters in a formation are >= 256 such that Gau cannot rage them then their formation's bit just won't set, even if you encounter it).

		{name='unknown_81d', type=arrayType(uint8_t, -(0x81d - 0x840))},	-- 0x81d - 0x840 = 35 bytes ...

		{name='treasureFlags', type=arrayType(uint8_t, 0x40)},				-- 0x840 - 0x870 = 512=0x200 treasure flags /8 = 0x40 bytes.  but the last 128 are all 1's.  here: https://www.ff6hacking.com/wiki/doku.php?id=ff3:ff3us:doc:asm:ram:field_ram&s[]=%2Asram%2A#fffsave_ram
		{name='eventFlags', type=arrayType(uint8_t, 0x60)},					-- 0x880 - 0x8e0 = 768=0x300 flags /8 = 0x60 bytes. everything8215's "mapSwitches", or this page's "event bits": https://www.ff6hacking.com/wiki/doku.php?id=ff3:ff3us:doc:asm:ram:field_ram&s[]=%2Asram%2A#fffsave_ram
		{name='npcFlags', type=arrayType(uint8_t, 0x80)},					-- 0x8e0 - 0x960 = 1024=0x400 flags /8 = 0x80 bytes.

		{name='worldPos', type=XY8b},										-- 0x960 - 0x962 - this is last pos on the overworld map
		{name='airshipPos', type=XY8b},										-- 0x962 - 0x964 - this is where the airship is

		{name='map', type='uint16_t:9'},									-- 0x964 - ... = current map index
		{name='setDestAsParent', type='uint8_t:1'},
		{name='zLevel', type='uint8_t:1'},
		{name='showMapName', type='uint8_t:1'},
		{name='direction', type='uint8_t:2'},								-- how is this different from 0x968 'facingDir'?
		{name='unused_765_6', type='uint8_t:2'},							--         ... - 0x966

		-- last town xy you were before ... entering a door?  before entering a door to sleep? idk
		-- when the map is not 0-1 then this holds the party's location in the non-overworld map
		{name='bg1scrollPos', type=XY8b},									-- 0x966 - 0x968 - this is save pos within non-overworld stages.  not sure if this is overworld pos as well ...
		{name='facingDir', type=uint8_t},									-- 0x968 - 0x969 - ff6hacking says only parent-facing-dir if flag 0x80 is set, but we already have direction at 0x960 and parentFacingDir at 0x9d2 ...
		{name='parentMap', type=uint16_t},									-- 0x969 - 0x96b - ff6hacking doesnt say if it is just an index or if it flags above like 0x964 'map' ...
		{name='parentMapPos', type=XY8b},									-- 0x96b - 0x96d - this is the last town that you exited to get to the overworld map
		{name='npcWalkingRNGSeed', type=uint8_t},							-- 0x96d - 0x96e
		{name='dangerCounterForRandomBattles', type=uint16_t},				-- 0x96e - 0x970
		{name='savedCharacterPaletteIndexes', type=arrayType(uint8_t, 16)},	-- 0x970 - 0x980
		{name='currentSong', type=uint8_t},									-- 0x980 - 0x981
		{name='savedObjectMapIndexes', type=arrayType(uint8_t, 32)},		-- 0x981 - 0x9a1
		{name='stepCounterRNGSeedForRandomEncounters', type=uint8_t},		-- 0x9a1 - 0x9a2
		{name='battleCounterRNGSeedForFormation', type=uint8_t},			-- 0x9a2 - 0x9a3
		{name='rngSalt1', type=uint8_t},									-- 0x9a3 - 0x9a4
		{name='rngSalt2', type=uint8_t},									-- 0x9a4 - 0x9a5
		{name='veldtBattleGroup', type=uint8_t},							-- 0x9a5 - 0x9a6
		{name='curCharObjDataPtr', type=uint16_t},							-- 0x9a6 - 0x9a8
		{name='savedTimerData', type=arrayType(uint8_t, 24)},				-- 0x9a8 - 0x9c0
		{name='mapPos', type=XY8b},											-- 0x9c0 - 0x9c2 - current-map-position.  this is also save pos within non-overworld maps...
		{name='eventVars', type=arrayType(uint16_t, 8)},					-- 0x9c2 - 0x9d2 , [0]= narshe security / emperor's banquet, [1]= narshe security, [6]= number of dragons left, [7]= cid's health
		{name='parentFacingDir', type=uint8_t},								-- 0x9d2 - 0x9d3 ... this is the 3rd facing-direction variable ...
		{name='charSavePos', type=arrayType(XY8b, 16)},						-- 0x9d3 - 0x9f3
		{name='partyZLevels', type=arrayType(uint8_t, 4)},					-- 0x9f3 - 0x9f7

		{name='unknown_9f7', type=arrayType(uint8_t, -(0x9f7 - 0x9fe))},	-- 0x9f7 - 0x9fe = 8 bytes

		{name='checksum', type=uint16_t},									-- 0x9fe - 0xa00	-- byte sum of everything in this except the checksum
	},
}
assert.eq(ffi.offsetof(SaveSlot, 'treasureFlags'), 0x840)
assert.eq(ffi.offsetof(SaveSlot, 'bg1scrollPos'), 0x966)
assert.eq(ffi.offsetof(SaveSlot, 'parentMapPos'), 0x96b)
assert.eq(ffi.offsetof(SaveSlot, 'savedCharacterPaletteIndexes'), 0x970)
assert.eq(ffi.offsetof(SaveSlot, 'stepCounterRNGSeedForRandomEncounters'), 0x9a1)
assert.eq(ffi.offsetof(SaveSlot, 'rngSalt1'), 0x9a3)
assert.eq(ffi.sizeof(SaveSlot), 0xa00)

-- arrayType doesn't give you tostring support so
local SaveSlot3 = createVec{
	ctypeOnly = true,
	ctype = SaveSlot,
	dim = 3,
}

local SRAM = struct{
	ctypeOnly = true,
	packed = true,
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,

	fields = {
		{name='saves', type=SaveSlot3},										-- 0x0000 - 0x1e00

		{name='unknown_1e00', type=arrayType(uint8_t, -(0x1e00 - 0x1ff0))},	-- 0x1e00 - 0x1ff0

		{name='mostRecentSaveSlot', type=uint8_t},							-- 0x1ff0 - 0x1ff1
		{name='randomNumberSeed', type=uint8_t},							-- 0x1ff1 - 0x1ff2

		{name='unknown_1ff2', type=arrayType(uint8_t, -(0x1ff2 - 0x1ff8))},	-- 0x1ff2 - 0x1ff8

		{name='tailsig', type=arrayType(uint8_t, 8)},						-- 0x1ff8 - 0x2000 .. 1b e4 1b e4 1b e4 1b e4
	},
}
assert.eq(ffi.sizeof(SRAM), 0x2000)



---------------- GAME ----------------

-- TODO while putting the entire ROM into a single C struct seems clever,
-- ... doing so is very rigid and with lots of redundancies.
-- the MemoryMap system of super-metroid-randomizer is better:
--  https://github.com/thenumbernine/super-metroid-randomizer-lua
Game = struct{
	ctypeOnly = true,
	packed = true,
	notostring = true,	-- too big to serialize
	tostringFields = true,
	tostringOmitFalse = true,
	tostringOmitNil = true,
	tostringOmitEmpty = true,

	metatable = function(m)
		-- default output to hex
		m.__index.typeToString = {
			uint8_t = function(value)
				return ('0x%02x'):format(value)
			end,
			uint16_t = function(value)
				return ('0x%04x'):format(value)
			end,
			uint32_t = function(value)
				return ('0x%08x'):format(value)
			end,
		}
	end,

	fields = {
		{name = 'unknown_000000', type = arrayType(uint8_t, -(0x000000 - 0x004567))},							-- 0x000000 - 0x004567

		{name = 'waveTable', type = arrayType(int16_t, 8*12)},													-- 0x004567 - 0x004627	-- int16_t[12][8] ... first 8 tables-of-8 are layers 12, next 4 are layers 3

		{name = 'unknown_004627', type = arrayType(uint8_t, -(0x004627 - 0x0051ba))},							-- 0x004627 - 0x0051ba

		{name = 'characterMenuImageOffsets', type = arrayType(uint16_t, 16)},									-- 0x0051ba - 0x0051da
		{name = 'characterMenuImageTileLayout', type = arrayType(uint8_t, 25)},									-- 0x0051da - 0x0051f3

		{name = 'unknown_0051f3', type = arrayType(uint8_t, -(0x0051f3 - 0x008df2))}, 							-- 0x0051f3 - 0x008df2

		{name = 'palAnimPulseData', type = arrayType(uint8_t, 18)},												-- 0x008df2 - 0x008e04

		{name = 'unknown_008e04', type = arrayType(uint8_t, -(0x008e04 - 0x0091d5))}, 							-- 0x008e04 - 0x0091d5

		{name = 'mapAnimPropOfs', type = arrayType(uint16_t, 0x15)},											-- 0x0091d5 - 0x0091ff = map animation properties pointer table (+0x0091ff) (only 10 used)
		{name = 'mapAnimProps', type = arrayType(MapAnimProps, 144)},											-- 0x0091ff - 0x00979f = map animation properties [144] @ 10 bytes each
		{name = 'mapAnimPropsLayer3Ofs', type = arrayType(uint16_t, 7)},										-- 0x00979f - 0x0097ad = map animation properties layer 3 pointer table (+0x0097ad) (only 6 used)
		{name = 'mapAnimPropsLayer3', type = arrayType(MapAnimPropsLayer3, 6)},									-- 0x0097ad - 0x009825 = map animation properties layer 3 [6]
		{name = 'mapPalAnim', type = arrayType(MapPalAnim, 20)},												-- 0x009825 - 0x00989d = map palette animation

		{name = 'unknown_00989d', type = arrayType(uint8_t, -(0x00989d - 0x00ce3a))},							-- 0x00989d - 0x00ce3a
		-- 0x00c27f-0x00c28f = something to do with battle background? -rpglegion

		-- animation frames. stand, walk, etc
		-- 41 frames for characters 0 through 21
		-- 9 frames for characters 22 through 31
		-- 1 frames for characters 63 through ...
		-- then 87 and on its a different frame table ...
		-- there's gotta be frame data somewhere ...
		{name = 'characterFrameTileOffsets', type = arrayType(uint16_t, 58 * 6)},								-- 0x00ce3a - 0x00d0f2 = offset of map character sprite parts, interleaved row-major, 2x3.  41 are used for main characters.  found in everything8215/ff6/notes/ff3u.asm
		{name = 'characterSpriteOffsetLo', type = arrayType(uint16_t, numCharacterSprites)},					-- 0x00d0f2 - 0x00d23c = pointer to map character graphics (2 bytes each)
		{name = 'characterSpriteOffsetHiAndSize', type = arrayType(CharHiAndSize, numCharacterSprites)},		-- 0x00d23c - 0x00d386 = = bank pointer & # bytes to copy for map char gfx (2 bytes each)

		-- 0x00dfa0 - 0x00e0a0 = 'DTE table' -rgplegion
		{name = 'unknown_00d386', type = arrayType(uint8_t, -(0x00d386 - 0x00e0a0))},							-- 0x00d386 - 0x00e0a0
		{name = 'initNPCFlags', type = arrayType(uint8_t, 0x80)}, 												-- 0x00e0a0 - 0x00e120 = initial NPC flags

		{name = 'unknown_00e120', type = arrayType(uint8_t, -(0x00e120 - 0x00f4a0))},							-- 0x00e120 - 0x00f4a0

		{name = 'mapOverlayPropsOfs', type = arrayType(uint16_t, 48)},											-- 0x00f4a0 - 0x00f500 offset into mapOverlayPropsCompressed
		{name = 'mapOverlayPropsCompressed', type = arrayType(uint8_t, -(0x00f500 - 0x00fd00))},				-- 0x00f500 - 0x00fd00

		{name = 'unknown_00fd00', type = arrayType(uint8_t, -(0x00fd00 - 0x00fe00))},							-- 0x00fd00 - 0x00fe00

		{name = 'mapColorMath', type = arrayType(MapColorMath, 19)},											-- 0x00fe00 - 0x00fe39
		{name = 'padding_00fe39', type = arrayType(uint8_t, 7)},												-- 0x00fe39 - 0x00fe40 = ff's

		-- everything8215 says "length 21 max 32"
		-- fwiw there's also an entry at 25 and 27, with ff's solid around them
		-- and the ff's continue up until size 46 ... but who knows what the asm refrences
		{name = 'mapScrolls', type = arrayType(MapScroll, 21)},													-- 0x00fe40 - 0x00fee8

		{name = 'unknown_00fee8', type = arrayType(uint8_t, -(0x00fee8 - 0x02ce2b))},							-- 0x00fee8 - 0x02ce2b

		-- battle character palette assignment (1 byte each)
		{name = 'characterPaletteIndexes', type = arrayType(uint8_t, 24)},										-- 0x02ce2b - 0x02ce43

		{name = 'unknown_02ce43', type = arrayType(uint8_t, -(0x02ce43 - 0x02d01a))},							-- 0x02ce43 - 0x02d01a

		{name = 'formationSizeOffsets', type = arrayType(uint16_t, numFormationSizeOffsets)},					-- 0x02d01a - 0x02d034 = offset by +0x020000 into formationSize[]
		{name = 'formationSizes', type = arrayType(FormationSize, 48)},											-- 0x02d034 - 0x02d0f4

		-- 0x036f00 - ? = menu portrait palette assignment (1 byte each)
		-- 0x036f1b - ? = pointer to menu portrait graphics (2 bytes each)
		{name = 'unknown_02d0f4', type = arrayType(uint8_t, -(0x02d0f4 - 0x03c00e))},							-- 0x02d0f4 - 0x03c00e

		{name = 'positionedTextOffsets', type = arrayType(uint16_t, numPositionedText)},						-- 0x03c00e - 0x03c018

		{name = 'unknown_03c018', type = arrayType(uint8_t, -(0x03c018 - 0x03c2fc))},							-- 0x03c018 - 0x03c2fc

		{name = 'positionedTextBase', type = arrayType(uint8_t, -(0x03c2fc - 0x03c406))},						-- 0x03c2fc - 0x03c406

		-- 0x03c326 - 0x03c406 = more positioned text (N items, var length) ... where are the offsets for this?
		-- "P}BUY  SELL  EXITA:}GPAr GPAz}Owned:Az Equipped:AP Bat PwrAP DefenseAl â¦Af{Hi! Can I help you?Af{Help yourself!Af{How many?Af{Whatcha got?Af{How many?Af{Bye!          Af{You need more GP!Af{Too many!       Af{One's plenty! A"
		{name = 'unknown_03c406', type = arrayType(uint8_t, -(0x03c406 - 0x040000))},							-- 0x03c406 - 0x040000

		{name = 'touchTriggerOfs', type = arrayType(uint16_t, (0x040342 - 0x040000)/2)},						-- 0x040000 - 0x040342 = offset by +0x040000
		{name = 'touchTriggers', type = arrayType(TouchTrigger, 0x48f)},										-- 0x040342 - 0x041a0d = map event triggers (5 bytes each)

		{name = 'padding_041a0d', type = arrayType(uint8_t, -(0x041a0d - 0x041a10))},							-- 0x041a0d - 0x041a10

		{name = 'npcOfs', type = arrayType(uint16_t, -(0x041a10 - 0x041d52)/2)},								-- 0x041a10 - 0x041d52 = npc offsets (+0x041a10)
		{name = 'npcs', type = arrayType(NPC, 0x891)},															-- 0x041d52 - 0x046a6b = npc data
		{name = 'unused_046a6b', type = arrayType(uint8_t, -(0x046a6b - 0x046ac0))},							-- 0x046a6b - 0x046ac0 = unused
		{name = 'spells', type = arrayType(Spell, 0x100)},														-- 0x046ac0 - 0x0478c0
		{name = 'characterNames', type = arrayType(CharacterName, numCharacters)},								-- 0x0478c0 - 0x047a40
		{name = 'blitzData', type = arrayType(Raw12, numBlitzes)},												-- 0x047a40 - 0x047aa0
		{name = 'gauInitialRages', type = arrayType(uint8_t, -(0x047aa0 - 0x047ac0))},							-- 0x047aa0 - 0x047ac0 .. TODO? index into what?
		{name = 'shops', type = arrayType(Shop, 0x80)},															-- 0x047ac0 - 0x047f40
		{name = 'metamorphSets', type = arrayType(ItemRef4, 0x1a)},												-- 0x047f40 - 0x047fa8
		{name = 'padding_047fa8', type = arrayType(uint8_t, 0x18)},												-- 0x047fa8 - 0x047fc0 = 00's.  just like font intro is.  is this just 24 more bytes of font data?
		{name = 'font', type = arrayType(uint8_t, 0x10 * 0x100)},												-- 0x047fc0 - 0x048fc0 -- font graphics (8x8x2bpp, 16 bytes each, 0x00-0xff) ... the first half is blank
		{name = 'font16_widths', type = arrayType(uint8_t, 0x80)},												-- 0x048fc0 - 0x049040 -- font character cell widths (0x00-0x7f)

		{name = 'unknown_049040', type = arrayType(uint8_t, -(0x049040 - 0x0490c0))},							-- 0x049040 - 0x0490c0.  mostly filled with '0c's.  mostly.  so is the data after it, and a bit before, so maybe it goes with this?

		{name = 'font16_20_to_7f', type = arrayType(uint8_t, 22 * (0x7f - 0x20 + 1))},							-- 0x0490c0 - 0x049900 (or 0x04a4c0) -- font graphics data (16x11x1, 22 bytes each, 0x20-0x7f)

		-- 0x049bc0-0x049bd0 = 16 bytes of something
		-- 0x04ba00-0x04c007 = Ending Font (compressed)
		-- 0x04c008-0x04f476 = Ending BG Graphics and Tile Formation (compressed)
		-- 0x04f477-0x04f6fa = Ending Sprite Graphics (compressed)
		-- 0x04f6fb-0x04ffff = Ending Sprite Graphics (compressed)
		{name = 'unknown_049900', type = arrayType(uint8_t, -(0x049900 - 0x050010))},							-- 0x049900 - 0x050010

		{name = 'spcSrcAddrs', type = arrayType(uint16_t, numSPCBlocks)},										-- 0x050010 - 0x05001c	-- +0x050000
		{name = 'spcDstAddrs', type = arrayType(uint16_t, numSPCBlocks)},										-- 0x05001c - 0x050028

		{name = 'unknown_050028', type = arrayType(uint8_t, -(0x050028 - 0x05070e))},							-- 0x050028 - 0x05070e

		{name = 'spcMainCode', type = arrayType(uint8_t, -(0x05070e - 0x051ec7))},								-- 0x05070e - 0x051ec7 -- main SPC code loop, first 2 bytes are length
		{name = 'sfxBRRDataLen', type = uint16_t},																-- 0x051ec7 - 0x052019
		{name = 'sfxBRRData', type = arrayType(uint8_t, -(0x051ec9 - 0x052016))},								-- 0x051ec9 - 0x052016 = first 2 bytes are length.
		{name = 'sfxBRRLoopStartsLen', type = uint16_t},														-- 0x052016 - 0x052018
		{name = 'sfxBRRLoopStarts', type = arrayType(arrayType(uint16_t, 2), numSFXBRRs)},						-- 0x052018 - 0x052038 = uint16_t[8][l/r]
		{name = 'sfxBRRADSRsLen', type = uint16_t},																-- 0x052038 - 0x05203a
		{name = 'sfxBRRADSRs', type = arrayType(uint16_t, numSFXBRRs)},											-- 0x05203a - 0x05204a
		{name = 'sfxBRRFreqMultsLen', type = uint16_t},															-- 0x05204a - 0x05204c
		{name = 'sfxBRRFreqMults', type = arrayType(uint16_t, numSFXBRRs)},										-- 0x05204c - 0x05205c
		{name = 'sfxOfsLen', type = uint16_t},																	-- 0x05205c - 0x05205e
		{name = 'sfxOfs', type = arrayType(arrayType(uint16_t, 2), 256)},										-- 0x05205e - 0x05245e = sfxData + sfxOfs[i][l/r] - 0x3000.  descriptions listed in everything8215/src/sound/sfx.inc
		{name = 'sfxData', type = arrayType(uint8_t, -(0x05245e - 0x053c5f))},									-- 0x05245e - 0x053c5f
		{name = 'instrumentBRRAddrs', type = arrayType(uint24_t, numInstrumentBRRs)},							-- 0x053c5f - 0x053d1c -- BRR sample pointers for song instruments (x63, 3 bytes each)
		{name = 'instrumentBRRLoopStartOfs', type = arrayType(uint16_t, numInstrumentBRRs)},					-- 0x053d1c - 0x053d9a -- loop start pointers (x63, 2 bytes each)
		{name = 'instrumentBRRFreqMults', type = arrayType(uint16_t, numInstrumentBRRs)},						-- 0x053d9a - 0x053e18 -- pitch multipliers (x63, 2 bytes each)
		{name = 'instrumentBRRADSRs', type = arrayType(uint16_t, numInstrumentBRRs)},							-- 0x053e18 - 0x053e96 -- ADSR data (x63, 2 bytes each)
		{name = 'songAddrs', type = arrayType(uint24_t, numSongs)},												-- 0x053e96 - 0x053f95
		{name = 'songInstruments', type = arrayType(arrayType(uint16_t, 16), numSongs)},						-- 0x053f95 - 0x054a35 - 1-based indexes of which 'brrSamples' to use
		{name = 'instrumentBRRData', type = arrayType(uint8_t, -(0x054a35 - 0x085c7a))},						-- 0x054a35 - 0x085c7a -- BRR samples (does divide evenly by 3195 x63...)
		{name = 'songData', type = arrayType(uint8_t, -(0x085c7a - 0x09fe00))},									-- 0x085c7a - 0x09fe00

		{name = 'theEndGraphics2', type = arrayType(uint8_t, -(0x09fe00 - 0x09ff00))},							-- 0x09fe00 - 0x09ff00 = 4bpp
		{name = 'theEndPalette', type = Palette16_8},															-- 0x09ff00 - 0x0a0000
		{name = 'eventScript', type = arrayType(uint8_t, -(0x0a0000 - 0x0ce600))},								-- 0x0a0000 - 0x0ce600
		{name = 'dialogIndexForBankInc', type = uint16_t},														-- 0x0ce600 - 0x0ce602 = dialogs past this index need an additional 0x10000 added to their offset
		{name = 'dialogOffsets', type = arrayType(uint16_t, -(0x0ce602 - 0x0d0000) / 2)},						-- 0x0ce602 - 0x0d0000
		{name = 'dialogBase', type = arrayType(uint8_t, -(0x0d0000 - 0x0ef100))},								-- 0x0d0000 - 0x0ef100 ... hmm, there are dangling npc-event-scripts from 0x0d2000 to 0x0de302 ... in the middle of dialogBase
		{name = 'mapNameBase', type = arrayType(uint8_t, -(0x0ef100 - 0x0ef600))},								-- 0x0ef100 - 0x0ef600

		-- 0x0ef600 - 0x0ef648 looks like offsets into something
		-- 0x0ef648 - 0x0ef678 looks like arbitrary values
		-- 0x0ef678 - 0x0efb60 is mostly '06' repeated
		{name = 'unknown_0ef600', type = arrayType(uint8_t, -(0x0ef600 - 0x0efb60))},							-- 0x0ef600 - 0x0efb60

		{name = 'rareItemDescOffsets', type = arrayType(uint16_t, numRareItems)},								-- 0x0efb60 - 0x0efb88
		{name = 'padding_0efb88', type = arrayType(uint8_t, 0x18)},												-- 0x0efb88 - 0x0efba0 -- all 'ff' repeated ... enough for 12 extra offsets ... there are 20 rare items ... 20+12=32
		{name = 'rareItemNames', type = arrayType(RareItemName, numRareItems)},									-- 0x0efba0 - 0x0efca4 -- rare item names are 13 chars
		{name = 'padding_0efca4', type = arrayType(uint8_t, 0xc)},												-- 0x0efca4 - 0x0efcb0 -- all 'ff' repeated, for 12 bytes, not quite 1 more name
		{name = 'rareItemDescBase', type = arrayType(uint8_t, -(0x0efcb0 - 0x0f0000))},							-- 0x0efcb0 - 0x0f0000
		{name = 'monsters', type = arrayType(Monster, numMonsters)},											-- 0x0f0000 - 0x0f3000
		{name = 'monsterItems', type = arrayType(MonsterItem, numMonsters)},									-- 0x0f3000 - 0x0f3600

		-- 0x0f3600 - 0x0f37c0 is mostly zeroes
		-- 0x0f37c0 - 0x0f3940 is something
		{name = 'unknown_0f3600', type = arrayType(uint8_t, -(0x0f3600 - 0x0f3940))},							-- 0x0f3600 - 0x0f3940

		{name = 'esperDescBase', type = arrayType(uint8_t, -(0x0f3940 - 0x0f3c40))},							-- 0x0f3940 - 0x0f3c40
		{name = 'swordTechNames', type = arrayType(SwordTechName, numSwordTechs)},								-- 0x0f3c40 - 0x0f3ca0
		{name = 'padding_0f3ca0', type = arrayType(uint8_t, 0x60)},												-- 0x0f3ca0 - 0x0f3d00 -- all 'ff' repeated
		{name = 'monsterSpells', type = arrayType(SpellRef4, numMonsters)},										-- 0x0f3d00 - 0x0f4300
		{name = 'monsterSketches', type = arrayType(SpellRef2, numMonsters)},									-- 0x0f4300 - 0x0f4600
		{name = 'monsterRages', type = arrayType(SpellRef2, 0x100)},											-- 0x0f4600 - 0x0f4800
		{name = 'monsterRandomBattles', type = arrayType(MonsterRandomBattleEntry4, 0x100)},					-- 0x0f4800 - 0x0f5000
		{name = 'monsterEventBattles', type = arrayType(MonsterRandomBattleEntry2, 0x100)},						-- 0x0f5000 - 0x0f5400
		{name = 'worldSectorRandomBattlesPerTerrain', type = arrayType(WorldSectorRandomBattlesPerTerrain, 0x80)},-- 0x0f5400 - 0x0f5600 = [world][sectorx][sectory]  ... 64 sectors (32x32 chunks of 256x256 world map) per WoB, 64 for WoR
		{name = 'mapRandomBattleOptions', type = arrayType(uint8_t, 0x200)},									-- 0x0f5600 - 0x0f5800 = one per map, index into monsterRandomBattles
		{name = 'worldSectorRandomBattleEncounterRatesPerTerrain', type = arrayType(WorldSectorRandomBattleEncounterRates, 0x80)},	-- 0x0f5800 - 0x0f5880 = 2 bits used ... 64 sectors per WoB, 64 per WoR ... 8 items per sector, 2bpp each ( https://www.ff6hacking.com/wiki/doku.php?id=ff3:ff3us:doc:asm:rom_map )
		{name = 'mapBattleProbability', type = arrayType(uint8_t, 0x80)},										-- 0x0f5880 - 0x0f5900 = 2 bits used
		{name = 'formation2s', type = arrayType(Formation2, numFormations)},									-- 0x0f5900 - 0x0f6200
		{name = 'formations', type = arrayType(Formation, numFormations)},										-- 0x0f6200 - 0x0f83c0
		{name = 'padding_0f83c0', type = arrayType(uint8_t, -(0x0f83c0 - 0x0f8400))},							-- 0x0f83c0 - 0x0f8400 - all 'ff' repeated.  probably 4 last empty formations + padding
		{name = 'monsterScriptOfs', type = arrayType(uint16_t, numMonsters)},									-- 0x0f8400 - 0x0f8700
		{name = 'monsterScriptData', type = arrayType(uint8_t, -(0x0f8700 - 0x0fc050))},						-- 0x0f8700 - 0x0fc050
		{name = 'monsterNames', type = arrayType(MonsterName, numMonsters)},									-- 0x0fc050 - 0x0fcf50
		{name = 'monsterNameThing', type = arrayType(uint8_t, numMonsters)},									-- 0x0fcf50 - 0x0fd0d0
		{name = 'monsterAttackNames', type = arrayType(MonsterName, numMonsters)},								-- 0x0fd0d0 - 0x0fdfd0
		{name = 'padding_0fdfd0', type = arrayType(uint8_t, 0x10)},												-- 0x0fdfd0 - 0x0fdfe0 = 'ff's
		{name = 'monsterDialogOffsets', type = arrayType(uint16_t, numBattleDialogs)},							-- 0x0fdfe0 - 0x0fe1e0
		{name = 'monsterDialogBase', type = arrayType(uint8_t, -(0x0fe1e0 - 0x0ff450))},						-- 0x0fe1e0 - 0x0ff450

		{name = 'unknown_0ff450', type = arrayType(uint8_t, -(0x0ff450 - 0x0ffc00))},							-- 0x0ff450 - 0x0ffc00

		{name = 'blitzDescBase', type = arrayType(uint8_t, -(0x0ffc00 - 0x0ffd00))},							-- 0x0ffc00 - 0x0ffd00
		{name = 'swordTechDescBase', type = arrayType(uint8_t, -(0x0ffd00 - 0x0ffe00))},						-- 0x0ffd00 - 0xfffe00

		{name = 'unknown_0ffe00', type = arrayType(uint8_t, -(0x0ffe00 - 0x0ffe40))},							-- 0x0ffe00 - 0x0ffe40

		{name = 'esperDescOffsets', type = arrayType(uint16_t, numEspers)},										-- 0x0ffe40 - 0x0ffe76
		{name = 'padding_0ffe76', type = arrayType(uint8_t, 0xa)},												-- 0x0ffe76 - 0x0ffe80 = 026d repeated, probably the final offset.

		{name = 'unknown_0ffe80', type = arrayType(uint8_t, -(0x0ffe80 - 0x0ffeae))},							-- 0x0ffe76 - 0x0ffeae

		{name = 'esperBonusDescs', type = arrayType(EsperBonusDesc, numEsperBonuses)},							-- 0x0ffeae - 0x0fff47
		{name = 'padding_0fff47', type = arrayType(uint8_t, 87)},												-- 0x0fff47 - 0x0fff9e = 'ff's
		{name = 'blitzDescOffsets', type = arrayType(uint16_t, numBlitzes)},									-- 0x0fff9e - 0x0fffae
		{name = 'swordTechDescOffsets', type = arrayType(uint16_t, numSwordTechs)},								-- 0x0fffae - 0x0fffbe

		{name = 'padding_0fffbe', type = arrayType(uint8_t, -(0x0fffbe - 0x100000))},							-- 0x0fffbe - 0x100000

		{name = 'battleAnimScriptData', type = arrayType(uint8_t, -(0x100000 - 0x107fb2))},						-- 0x100000 - 0x107fb2 <- indexed into with battleAnimScriptOffsets[i]
		{name = 'battleAnims', type = arrayType(BattleAnim, 444)},												-- 0x107fb2 - 0x1097fa aka everything8215/ff6/src/data/attack_anim_prop.asm but he only has 0-405
		{name = 'padding_1097fa', type = arrayType(uint8_t, -(0x1097fa - 0x109800))},							-- 0x1097fa - 0x109800 = 'ff's, just like the end of battleAnims

		{name = 'battleEventScriptOfs', type = arrayType(uint16_t, 33)},										-- 0x109800 - 0x109842 = relative to 0x100000, within battleEventScripts[]
		{name = 'battleEventScripts', type = arrayType(uint8_t, -(0x109842 - 0x10d000))},						-- 0x109842 - 0x10d000

		{name = 'battleDialogOffsets', type = arrayType(uint16_t, numBattleDialog2s)},							-- 0x10d000 - 0x10d200
		{name = 'battleDialogBase', type = arrayType(uint8_t, -(0x10d200 - 0x10fd00))},							-- 0x10d200 - 0x10fd00

		{name = 'battleChars', type = arrayType(BattleCharacters, 32)},											-- 0x10fd00 - 0x110000

		{name = 'itemBattleAnimOfs', type = arrayType(uint16_t, 32)},											-- 0x110000 - 0x110040
		{name = 'itemJumpThrow', type = arrayType(uint8_t, 257)},												-- 0x110040 - 0x110141

		{name = 'battleAnimFrame16x16Tiles', type = arrayType(BattleAnim16x16Tile, 0x74cb)},					-- 0x110141 - 0x11ead7 ... 2 bytes each ... pointers from battleAnimFrame16x16TileOffsets offset by 0x110000 but point into here
		{name = 'padding_11ead7', type = uint8_t},																-- 0x11ead7 - 0x11ead8 -- 'ff'
		{name = 'battleAnimScriptOffsets', type = arrayType(uint16_t, 660)},									-- 0x11ead8 - 0x11f000 ... uint16 offsets +0x100000 ... maybe there are only 650 of these to match with `countof(battleAnimEffects)`?
		{name = 'battleMessageBase', type = arrayType(uint8_t, -(0x11f000 - 0x11f7a0))},						-- 0x11f000 - 0x11f7a0
		{name = 'battleMessageOffsets', type = arrayType(uint16_t, numBattleMessages)},							-- 0x11f7a0 - 0x11f9a0
		{name = 'unused_11f9a0', type = arrayType(uint8_t, -(0x11f9a0 - 0x11f9ab))},							-- 0x11f9a0 - 0x11f9ab
		{name = 'mogDanceBackgrounds', type = arrayType(uint8_t, numMogDances)},								-- 0x11f9ab - 0x11f9b3
		{name = 'unused_11f9b3', type = uint16_t},																-- 0x11f9b3 - 0x11f9b5
		{name = 'esperMenuOrder', type = arrayType(uint8_t, numEspers)},										-- 0x11f9b5 - 0x11f9d0
		{name = 'unused_11f9d0', type = arrayType(uint8_t, -(0x11f9d0 - 0x11fa00))},							-- 0x11f9d0 - 0x11fa00
		{name = 'mapStartEvents', type = arrayType(uint24_t, 0x200)},											-- 0x11fa00 - 0x120000
		{name = 'battleAnimGraphicsSets3bpp', type = arrayType(BattleAnim8x8Tile, 0x20 * 0x180)},				-- 0x120000 - 0x126000 - holds the 'graphicSet' uint16 offsets from BattleAnimEffect * (0x20 entries == 0x40 bytes)
		{name = 'battleAnimPalettes', type = arrayType(Palette8, 0xf0)},										-- 0x126000 - 0x126f00
		{name = 'itemTypeNames', type = arrayType(Str7, 0x20)},													-- 0x126f00 - 0x126fe0
		{name = 'padding_126fe0', type = arrayType(uint8_t, 0x20)},												-- 0x126fe0 - 0x127000 = 'ff's
		{name = 'monsterSprites', type = arrayType(MonsterSprite, 0x1a0)},										-- 0x127000 - 0x127820
		{name = 'monsterPalettes', type = arrayType(Palette8, 0x300)},											-- 0x127820 - 0x12a820
		{name = 'monsterSpriteTileMask8Ofs', type = uint16_t},													-- 0x12a820 - 0x12a822
		{name = 'monsterSpriteTileMask16Ofs', type = uint16_t},													-- 0x12a822 - 0x12a824
		{name = 'monsterSpriteTileMaskData', type = arrayType(uint8_t, 0x12b300 - 0x12a824 )},					-- 0x12a824 - 0x12b300
		{name = 'itemNames', type = arrayType(Str13, numItems)},												-- 0x12b300 - 0x12c000
		{name = 'battleAnimGraphicsSets2bpp', type = arrayType(BattleAnim8x8Tile, 0x20 * 0xb0)},				-- 0x12c000 - 0x12ec00	-- should be 2bpp battle animation 16x16-tile-info referenced by .graphicSet
		{name = 'WoBPalettes', type = Palette16_8},																-- 0x12ec00 - 0x12ed00
		{name = 'WoRPalettes', type = Palette16_8},																-- 0x12ed00 - 0x12ee00
		{name = 'blackjackPalette', type = Palette16_8},														-- 0x12ee00 - 0x12ef00
		{name = 'falconPalette', type = Palette16_8},															-- 0x12ef00 - 0x12f000

		{name = 'unknown_12f000', type = arrayType(uint8_t, -(0x12f000 - 0x130000))},							-- 0x12f000 - 0x130000

		{name = 'battleAnimGraphics3bpp', type = arrayType(uint8_t, -(0x130000 - 0x14c998))},					-- 0x130000 - 0x14c998 ... 3bpp, so 4881 (= 3 x 1627 ?) tiles
		{name = 'padding_14c998', type = arrayType(uint8_t, -(0x14c998 - 0x14ca00))},							-- 0x14c998 - 0x14ca00 = 'ff's

		{name = 'unknown_14ca00', type = arrayType(uint8_t, -(0x14ca00 - 0x14d000))},							-- 0x14ca00 - 0x14d000

		{name = 'battleAnimEffects', type = arrayType(BattleAnimEffect, 650)},									-- 0x14d000 - 0x14df3c
		{name = 'battleAnimFrame16x16TileOffsets', type = arrayType(uint16_t, 4194)},							-- 0x14df3c - 0x150000	-- +0x110000 ... really just 2949 that are valid.  each is a uint16_t, add to 0x110000 to get the start of the variable-length BattleAnim16x16Tile list into battleAnimFrame16x16Tiles

		-- 4bpp, same as menu graphics? where is the tile layout info?
		{name = 'fieldSpriteGraphics', type = arrayType(uint8_t, -(0x150000 - 0x185000))},						-- 0x150000 - 0x185000 = character images, 0x16a0 bytes each
		-- separate?
		--{name = 'vehicleGraphics', type = arrayType(uint8_t, -(0x183000 - 0x185000))},
		-- 4bpp means 32 bytes per 8x8 tile ...
		-- 0x183000 - 0x185000 has 256 8x8 tiles = 64 16x16 tiles
		-- 0x150000 - 0x185000 has 6784 8x8 tiles = 1696 16x16 tiles

		{name = 'items', type = arrayType(Item, numItems)},														-- 0x185000 - 0x186e00
		{name = 'espers', type = arrayType(Esper, numEspers)},													-- 0x186e00 - 0x186f29
		{name = 'padding_186f29', type = arrayType(uint8_t, -(0x186f29 - 0x187000))},							-- 0x186f29 - 0x187000 = 'ff's
		{name = 'battleAnimGraphics2bpp', type = arrayType(uint8_t, -(0x187000 - 0x18c9a0))},					-- 0x187000 - 0x18c9a0	-- 2bpp, so 1434 tiles
		{name = 'spellDescBase', type = arrayType(uint8_t, -(0x18c9a0 - 0x18cea0))},							-- 0x18c9a0 - 0x18cea0
		{name = 'menuNames', type = arrayType(MenuName, 0x20)},													-- 0x18cea0 - 0x18cf80
		{name = 'spellDescOffsets', type = arrayType(uint16_t, 54)},											-- 0x18cf80 - 0x18cfec
		{name = 'padding_18cfec', type = arrayType(uint8_t, -(0x18cfec - 0x18d000))},							-- 0x18cfec - 0x18d000 = 'ff's

		{name = 'unknown_18d000', type = arrayType(uint8_t, -(0x18d000 - 0x18e6ba))},							-- 0x18d000 - 0x18e6ba

		{name = 'SerpentTrenchPalettesCompressed', type = arrayType(uint8_t, -(0x18e6ba - 0x18e800))},			-- 0x18e6ba - 0x18e800

		-- 18e800 = something
		-- 18f000 = something
		{name = 'unknown_18e800', type = arrayType(uint8_t, -(0x18e800 - 0x19a800))},							-- 0x18e800 - 0x19a800

		{name = 'mapTilePropsCompressed', type = arrayType(uint8_t, -(0x19a800 - 0x19cd10))},					-- 0x19a800 - 0x19cd10 = map tile properties (compressed)
		{name = 'mapTilePropsOffsets', type = arrayType(uint16_t, 0x2a)},										-- 0x19cd10 - 0x19cd60 = offsets to map tile properties (+0x19a800) into mapTilePropsCompressed ... 0x40 but only 0x29 point to valid compressed data
		{name = 'unused_19cd62', type = arrayType(uint16_t, 0x16)},												-- 0x19cd60 - 0x19cd90
		{name = 'mapLayoutOffsets', type = arrayType(uint24_t, 0x160)},											-- 0x19cd90 - 0x19d1b0 = offsets to map data (352 items), (+0x19d1b0)
		{name = 'mapLayoutsCompressed', type = arrayType(uint8_t, -(0x19d1b0 - 0x1e0000))},						-- 0x19d1b0 - 0x1e0000 = map data (compressed)
		{name = 'mapTilesetsCompressed', type = arrayType(uint8_t, -(0x1e0000 - 0x1fb400))},					-- 0x1e0000 - 0x1fb400 = map tile formation (compressed)
		{name = 'formationMPs', type = arrayType(uint8_t, 0x200)},												-- 0x1fb400 - 0x1fb600
		{name = 'itemColosseumInfos', type = arrayType(ItemColosseumInfo, numItems)},							-- 0x1fb600 - 0x1fba00
		{name = 'mapTilesetOffsets', type = arrayType(uint24_t, 0x4b)},											-- 0x1fba00 - 0x1fbaff -- 24bit, offset by +0x1e0000, points into mapTilesetsCompressed ... last points to invalid data so I cut it off.
		{name = 'padding_1fbaff', type = arrayType(uint8_t, 31)},												-- 0x1fbaff - 0x1fbb00
		{name = 'doorsOfs', type = arrayType(uint16_t, 0x201)},													-- 0x1fbb00 - 0x1fbf02 -- offset by +0x1fbb00
		{name = 'doors', type = arrayType(Door, 0x469)},														-- 0x1fbf02 - 0x1fd978 = Door[] (only 415 used?)
		{name = 'padding_1fd978', type = arrayType(uint8_t, 136)},												-- 0x1fd978 - 0x1fda00 = 'ff's
		{name = 'mapTileGraphicsOffsets', type = arrayType(uint24_t, 0x52)},									-- 0x1fda00 - 0x1fdaf6 = town tile graphics pointers (+0x1fdb00), points into mapTileGraphics
		{name = 'padding_1fdaf6', type = arrayType(uint8_t, 10)},												-- 0x1fdaf6 - 0x1fdb00
		{name = 'mapTileGraphics', type = arrayType(uint8_t, -(0x1fdb00 - 0x25f400))},							-- 0x1fdb00 - 0x25f400 = map tile graphics for layers 1&2, 4bpp
		{name = 'unknown_25f400', type = arrayType(uint8_t, -(0x25f400 - 0x260000))},							-- 0x25f400 - 0x260000 -- there's one battle bg in here
		{name = 'mapAnimGraphics', type = arrayType(uint8_t, -(0x260000 - 0x268000))},							-- 0x260000 - 0x268000 = 4bpp
		{name = 'characterPalettes', type = arrayType(Palette16, numCharacterPalettes)},						-- 0x268000 - 0x268400
		{name = 'mapNameOffsets', type = arrayType(uint16_t, numMapNames)},										-- 0x268400 - 0x268780
		{name = 'mapTileGraphicsLayer3', type = arrayType(uint8_t, -(0x268780 - 0x26cd60))},					-- 0x268780 - 0x26cd60  map tile graphics for layer 3, 2bpp
		{name = 'mapTileGraphicsLayer3Offsets', type = arrayType(uint24_t, 18)},								-- 0x26cd60 - 0x26cd96 = offset, +0x268780 .. there's 19, but only 18 point to valid compressed data ...
		{name = 'padding_26cd96', type = arrayType(uint8_t, 10)},												-- 0x26cd96 - 0x26cda0
		{name = 'mapAnimGraphicsLayer3Ofs', type = arrayType(uint24_t, 10)},									-- 0x26cda0 - 0x26cdbe = offset, +0x26cdc0 to mapAnimGraphicsLayer3.  has values [0]=0 thru [6]=0x23d8 (which is the end of mapAnimGraphicsLayer3), so there's 6 entries
		{name = 'padding_26cdbe', type = arrayType(uint8_t, 2)},												-- 0x26cdbe - 0x26cdc0
		{name = 'mapAnimGraphicsLayer3', type = arrayType(uint8_t, -(0x26cdc0 - 0x26f198))},					-- 0x26cdc0 - 0x26f198 = 2bpp, compressed
		{name = 'padding_26f198', type = arrayType(uint8_t, -(0x26f198 - 0x26f200))},							-- 0x26f198 - 0x26f200 = FF's, probably tail filler of mapAnimGraphicsLayer3
		{name = 'mapPalAnimCustomData', type = arrayType(uint8_t, -(0x26f200 - 0x26f4a0))},						-- 0x26f200 - 0x26f4a0.  filled from 0x26f200 - 0x26f440, then FF's from 0x0026f440 - 0x26f4a0
		{name = 'hpIncPerLevelUp', type = arrayType(uint8_t, numLevels)},										-- 0x26f4a0 - 0x26f502
		{name = 'mpIncPerLevelUp', type = arrayType(uint8_t, numLevels)},										-- 0x26f502 - 0x26f564
		{name = 'stragoInitialLores', type = arrayType(uint8_t, 3)},											-- 0x26f564 - 0x26f567 ... hmm TODO?
		{name = 'spellNames_0to53', type = arrayType(Str7, 54)}, 												-- 0x26f567 - 0x26f6e1
		{name = 'esperNames', type = arrayType(Str8, 27)},                             							-- 0x26f6e1 - 0x26f7b9
		{name = 'spellNames_81to255', type = arrayType(Str10, 175)},											-- 0x26f7b9 - 0x26fe8f
		{name = 'esperAttackNames', type = arrayType(Str10, numEspers)},										-- 0x26fe8f - 0x26ff9d
		{name = 'mogDanceNames', type = arrayType(MogDanceName, numMogDances)},									-- 0x26ff9d - 0x26fffd
		{name = 'padding_26fffd', type = arrayType(uint8_t, 3)},												-- 0x26fffd - 0x270000
		{name = 'battleBgProps', type = arrayType(BattleBgProps, 56)},											-- 0x270000 - 0x270150 = 56*6
		{name = 'battleBgPalettes', type = arrayType(RGBA5551, 0xa80)},											-- 0x270150 - 0x271650 ... everything's says 56 or 96? max index is 0x34 = 52
		{name = 'battleBgGfxAddrs', type = arrayType(uint24_t, 0xa8)},											-- 0x271650 - 0x271848 = 75 used, the rest are 0's, most points into battleBgGfxCompressed
		{name = 'battleBgLayoutOffsets', type = arrayType(uint16_t, 0x70)},										-- 0x271848 - 0x271928 = +0x270000 .  49 are valid. invalid contain 0x1928.  points into battleBgLayoutCompressed
		{name = 'battleBgLayoutCompressed', type = arrayType(uint8_t, -(0x271928 - 0x27a9e7))},					-- 0x271928 - 0x27a9e7 = 32x32x4bpp
		{name = 'battleBgGfxCompressed', type = arrayType(uint8_t, -(0x27a9e7 - 0x296300))},					-- 0x27a9e7 - 0x296300 = 4bpp
		{name = 'theEndGraphics1', type = arrayType(uint8_t, -(0x296300 - 0x297000))},							-- 0x296300 - 0x297000 = 4bpp
		{name = 'monsterSpriteData', type = arrayType(uint8_t, -(0x297000 - 0x2ce3c0))},						-- 0x297000 - 0x2ce3c0 = monster graphics
		{name = 'naturalMagic', type = arrayType(SpellAndLevel, 32)},											-- 0x2ce3c0 - 0x2ce400 (first 16 are Terra, second 16 are Celes)
		{name = 'weaponAnims', type = arrayType(WeaponAnim, 93)},												-- 0x2ce400 - 0x2ce6e8
		{name = 'monsterAttackAnims', type = arrayType(WeaponAnim, 128-93)},									-- 0x2ce6e8 - 0x2ce800
		{name = 'monsterSpriteAlign', type = arrayType(uint8_t, 256)},											-- 0x2ce800 - 0x2ce900 = enum { ceiling, ground, floating, buried, flying }

		-- 2ce900 = "ruin_cutscene" gfx compressed
		{name = 'unknown_2ce900', type = arrayType(uint8_t, -(0x2ce900 - 0x2d0000))},							-- 0x2ce900 - 0x2d0000

		{name = 'menuImages', type = arrayType(uint8_t, -(0x2d0000 - 0x2d0e00))},								-- 0x2d0000 - 0x2d0e00 = menu images 0x200 = bg pattern, 0x180 = borders, so 0x380 total ... x8 per menu scheme

		{name = 'unknown_2d0e00', type = arrayType(uint8_t, -(0x2d0e00 - 0x2d1c00))},							-- 0x2d0e00 - 0x2d1c00

		{name = 'menuWindowPalettes', type = Palette16_8},														-- 0x2d1c00 - 0x2d1d00 = menu window palettes, x8, 16 colors each, 2 bytes per color
		-- TODO struct multi dim arrays ...
		--{name = 'characterMenuImages', type = 'uint8_t['..numMenuChars..'][5][5][8][4]'},						-- 0x2d1d00 - 0x2d5860 = character menu images [char][tx][ty][col][row] @ 4bpp
		{name = 'characterMenuImages', type = arrayType(uint8_t, numMenuChars * 5 * 5 * 8 * 4)},				-- 0x2d1d00 - 0x2d5860 = character menu images [char][tx][ty][col][row] @ 4bpp
		{name = 'menuPortraitPalette', type = arrayType(Palette16, numMenuChars)},								-- 0x2d5860 - 0x2d5ac0 = menu portrait palettes (16 colors each)
		{name = 'handCursorGraphics', type = arrayType(uint8_t, -(0x2d5ac0 - 0x2d62c0))},						-- 0x2d5ac0 - 0x2d62c0 ? = hand cursor graphics
		{name = 'battleWhitePalette', type = Palette4},															-- 0x2d62c0 - 0x2d62c8 = battle standard (white) text palette, 4 colors
		{name = 'battleGrayPalette', type = Palette4},															-- 0x2d62c8 - 0x2d62d0 = battle disabled (grey) text palette, 4 colors
		{name = 'battleYellowPalette', type = Palette4},														-- 0x2d62d0 - 0x2d62d8 = battle active (yellow) text palette, 4 colors
		{name = 'battleBluePalette', type = Palette4},															-- 0x2d62d8 - 0x2d62e0 = battle blue text palette, 4 colors
		{name = 'battleEmptyPalette', type = Palette4},															-- 0x2d62e0 - 0x2d62e8 = empty color palette, 4 colors
		{name = 'battleGrayPalette', type = Palette4},															-- 0x2d62e8 - 0x2d62f0 = battle gauge (grey) text palette, 4 colors
		{name = 'battleGreenPalette', type = Palette4},															-- 0x2d62f0 - 0x2d62f8 = battle green text palette, 4 colors
		{name = 'battleRedPalette', type = Palette4},															-- 0x2d62f8 - 0x2d6300 = battle red text palette, 4 colors
		{name = 'battleMenuPalettes', type = Palette16_8},														-- 0x2d6300 - 0x2d6400 = battle/menu character sprite palettes, 8 palettes, 16 colors each
		{name = 'itemDescBase', type = arrayType(uint8_t, -(0x2d6400 - 0x2d77a0))},								-- 0x2d6400 - 0x2d77a0
		{name = 'loreDescBase', type = arrayType(uint8_t, -(0x2d77a0 - 0x2d7a70))},								-- 0x2d77a0 - 0x2d7a70
		{name = 'loreDescOffsets', type = arrayType(uint16_t, numLores)},										-- 0x2d7a70 - 0x2d7aa0
		{name = 'itemDescOffsets', type = arrayType(uint16_t, numItems)},										-- 0x2d7aa0 - 0x2d7ca0
		{name = 'characters', type = arrayType(Character, numCharacters)},										-- 0x2d7ca0 - 0x2d8220
		{name = 'expForLevelUp', type = arrayType(uint16_t, 106)},												-- 0x2d8220 - 0x2d82f4
		{name = 'treasureOfs', type = arrayType(uint16_t, 0x1a0)},												-- 0x2d82f4 - 0x2d8634 	-- offset +0x2d8634 into treasures
		{name = 'treasures', type = arrayType(Treasure, 0x11e)},												-- 0x2d8634 - 0x2d8bca
		{name = 'padding_2d8bca', type = arrayType(uint8_t, -(0x2d8bca - 0x2d8e5b))},							-- 0x2d8bca - 0x2d8e5b = 'ff's
		{name = 'battleBgDance', type = arrayType(uint8_t, 0x40)},												-- 0x2d8e5b - 0x2d8e9b
		{name = 'padding_2d8e9b', type = arrayType(uint8_t, -(0x2d8e9b - 0x2d8f00))},							-- 0x2d8e9b - 0x2d8f00 = 'ff's
		{name = 'maps', type = arrayType(Map, 0x19f)},															-- 0x2d8f00 - 0x2dc47f
		{name = 'padding_2dc47f', type = arrayType(uint8_t, 1)},												-- 0x2dc47f - 0x2df480
		{name = 'mapPalettes', type = arrayType(Palette16_8, 48)},												-- 0x2dc480 - 0x2df480 = map palettes (48 elements, 16x8 colors each)
		{name = 'bigDoorsOfs', type = arrayType(uint16_t, 0x201)},												-- 0x2df480 - 0x2df882
		{name = 'bigDoors', type = arrayType(BigDoor, 0x98)},													-- 0x2df882 - 0x2dfcaa
		{name = 'padding_2dfcaa', type = arrayType(uint8_t, -(0x2dfcaa - 0x2dfe00))},							-- 0x2dfcaa - 0x2dfe00 = 'ff's
		{name = 'longEsperBonusDescBase', type = arrayType(uint8_t, -(0x2dfe00 - 0x2dffd0))},					-- 0x2dfe00 - 0x2dffd0
		{name = 'longEsperBonusDescOffsets', type = arrayType(uint16_t, numEsperBonuses)},						-- 0x2dffd0 - 0x2dfff2

		-- 0x2e3fc4 - 0x2e4842 = world code
		-- 0x2e4842 - 0x2e4851 = Sprites used for various positions of map character
		-- 0x2e4851 - 0x2e573e = more world code
		{name = 'unknown_2dfff2', type = arrayType(uint8_t, -(0x2dfff2 - 0x2e573e))},							-- 0x2dfff2 - 0x2e573e

		-- offset table for world animation, uint16_t[0x6c]
		{name = 'worldAnimSpriteOfs', type = arrayType(uint16_t, 0x6c)},										-- 0x2e573e - 0x2e5816
		-- first byte = # tiles, then 4 bytes of {x,y,tile,tileflags} (some have more tiles than #tiles)
		-- has things like: chocobo anim, blackjack, falcon, ship, serpent trench flashign arrows, map character walking, bird, flying morphed terra
		{name = 'worldAnimSpriteData', type = arrayType(uint8_t, -(0x2e5816 - 0x2e6bec))},						-- 0x2e5816 - 0x2e6bec

		-- 0x6bec - 0x7084 = world control code
		-- 0x7084 - 0x76fb = vehicle event code
		-- 0x76fb - 0x78fb = vehicle event cmd table
		-- 0x78fb - 0x8189 = world event cmd code
		-- 0x8189 - 0x8389 = world event cmd table
		-- 0x8389 - 0x8399 = some song tables
		-- 0x8399 - 0x94d3 = world code
		{name = 'unknown_2e6bec', type = arrayType(uint8_t, -(0x2e6bec - 0x2e9b14))},							-- 0x2e6bec - 0x2e9b14

		{name = 'WoBTileProps', type = arrayType(WorldTileProps, 0x100)},										-- 0x2e9b14 - 0x2e9d14
		{name = 'WoRTileProps', type = arrayType(WorldTileProps, 0x100)},										-- 0x2e9d14 - 0x2e9f14

		{name = 'unknown_2e9f14', type = arrayType(uint8_t, -(0x2e9f14 - 0x2eb269))},							-- 0x2e9f14 - 0x2eb269 = looks like more world tile props.

		{name = 'vehicleEventAddrs', type = arrayType(uint24_t, 7)},											-- 0x2eb269 - 0x2eb27e

		{name = 'unknown_2eb27e', type = arrayType(uint8_t, -(0x2eb27e - 0x2eb290))},							-- 0x2eb27e - 0x2eb290

		-- TODO lz compressed 4bpp
		{name = 'worldBackdropTiles', type = arrayType(uint8_t, -(0x2eb290 - 0x2ec295))},						-- 0x2eb290 - 0x2ec295

		-- TODO scr
		{name = 'worldBackdropCompressed', type = arrayType(uint8_t, -(0x2ec295 - 0x2ec702))},					-- 0x2ec295 - 0x2ec702

		-- TODO lz compressed 4bpp
		{name = 'airship1Compressed', type = arrayType(uint8_t, -(0x2ec702 - 0x2ed434))},						-- 0x2ec702 - 0x2ed434

		{name = 'WoBLayoutCompressed', type = arrayType(uint8_t, -(0x2ed434 - 0x2f114f))},						-- 0x2ed434 - 0x2f114f     World of Balance Map Data (compressed)
		{name = 'WoBGfxDataCompressed', type = arrayType(uint8_t, -(0x2f114f - 0x2f3250))},						-- 0x2f114f - 0x2f3250     World of Balance Tile Graphics (compressed)

		-- TODO lz compressed .cgx
		{name = 'magitekTrainCompressed', type = arrayType(uint8_t, -(0x2f3250 - 0x2f4846))},					-- 0x2f3250 - 0x2f4846

		-- TODO
		{name = 'magitekTrainPalette', type = arrayType(Palette16, 16)},											-- 0x2f4846 - 0x2f4a46

		{name = 'WoRGfxDataCompressed', type = arrayType(uint8_t, -(0x2f4a46 - 0x2f6a56))},						-- 0x2f4a46 - 0x2f6a56
		{name = 'WoRLayoutCompressed', type = arrayType(uint8_t, -(0x2f6a56 - 0x2f9d17))},						-- 0x2f6a56 - 0x2f9d17
		{name = 'SerpentTrenchLayoutCompressed', type = arrayType(uint8_t, -(0x2f9d17 - 0x2fb631))},			-- 0x2f9d17 - 0x2fb631
		{name = 'SerpentTrenchGfxDataCompressed', type = arrayType(uint8_t, -(0x2fb631 - 0x2fc624))},			-- 0x2fb631 - 0x2fc624

		-- TODO lz compressed 4bpp
		{name = 'worldChocobo1Compressed', type = arrayType(uint8_t, -(0x2fc624 - 0x2fce77))},					-- 0x2fc624 - 0x2fce77

		-- TODO
		{name = 'vectorApproachPalette', type = Palette16},														-- 0x2fce77 - 0x2fce97
		{name = 'worldMorphedTerraPalette', type = Palette16},													-- 0x2fce97 - 0x2fceb7

		-- TODO lz compressed 4bpp
		{name = 'worldAnimSpritesCompressed', type = arrayType(uint8_t, -(0x2fceb7 - 0x2fcfb9))},				-- 0x2fceb7 - 0x2fcfb9
		{name = 'worldMiscSpritesCompressed', type = arrayType(uint8_t, -(0x2fcfb9 - 0x2fdc4c))},				-- 0x2fcfb9 - 0x2fdc4c
		{name = 'worldChocobo2Compressed', type = arrayType(uint8_t, -(0x2fdc4c - 0x2fe49b))},					-- 0x2fdc4c - 0x2fe49b
		{name = 'WoBMinimapCompressed', type = arrayType(uint8_t, -(0x2fe49b - 0x2fe8b3))},						-- 0x2fe49b - 0x2fe8b3
		{name = 'WoRMinimapCompressed', type = arrayType(uint8_t, -(0x2fe8b3 - 0x2fed26))},						-- 0x2fe8b3 - 0x2fed26
		{name = 'airship2Compressed', type = arrayType(uint8_t, -(0x2fed26 - 0x2ffac8))},						-- 0x2fed26 - 0x2ffac8

		-- TODO
		{name = 'endingAirshipPalette', type = Palette16_8},														-- 0x2ffac8 - 0x2ffbc8

		{name = 'all_ff', type = arrayType(uint8_t, -(0x2ffbc8 - 0x2ffef1))},									-- 0x2ffbc8 - 0x2ffef1

		{name = 'somethingAtTheEnd', type = arrayType(uint8_t, -(0x2ffef1 - 0x300000))},						-- 0x2ffef1 - 0x300000
	},
}

local function assertOffset(name, addr)
	assert.eq(ffi.offsetof(Game, name), addr, name)
end

assertOffset('characterFrameTileOffsets', 0x00ce3a)
assertOffset('characterSpriteOffsetLo', 0x00d0f2)
assertOffset('characterSpriteOffsetHiAndSize', 0x00d23c)
assertOffset('characterPaletteIndexes', 0x02ce2b)
assertOffset('formationSizeOffsets', 0x02d01a)
assertOffset('formationSizes', 0x02d034)
assertOffset('positionedTextOffsets', 0x03c00e)
assertOffset('positionedTextBase', 0x03c2fc)
assertOffset('spells', 0x046ac0)
assertOffset('characterNames', 0x0478c0)
assertOffset('shops', 0x047ac0)
assertOffset('metamorphSets', 0x047f40)
assertOffset('font', 0x047fc0)
assertOffset('font16_widths', 0x048fc0)
assertOffset('font16_20_to_7f', 0x0490c0)
assertOffset('spcMainCode', 0x05070e)
assertOffset('instrumentBRRAddrs', 0x053c5f)
assertOffset('instrumentBRRLoopStartOfs', 0x053d1c)
assertOffset('instrumentBRRFreqMults', 0x053d9a)
assertOffset('instrumentBRRADSRs', 0x053e18)
assertOffset('songAddrs', 0x053e96)
assertOffset('songInstruments', 0x053f95)
assertOffset('instrumentBRRData', 0x054a35)
assertOffset('dialogOffsets', 0x0ce602)
assertOffset('dialogBase', 0x0d0000)
assertOffset('mapNameBase', 0x0ef100)
assertOffset('rareItemDescOffsets', 0x0efb60)
assertOffset('rareItemNames', 0x0efba0)
assertOffset('rareItemDescBase', 0x0efcb0)
assertOffset('monsters', 0x0f0000)
assertOffset('monsterItems', 0x0f3000)
assertOffset('esperDescBase', 0x0f3940)
assertOffset('swordTechNames', 0x0f3c40)
assertOffset('monsterSpells', 0x0f3d00)
assertOffset('monsterSketches', 0x0f4300)
assertOffset('monsterRages', 0x0f4600)
assertOffset('monsterNames', 0x0fc050)
assertOffset('monsterAttackNames', 0x0fd0d0)
assertOffset('blitzDescBase', 0x0ffc00)
assertOffset('swordTechDescBase', 0x0ffd00)
assertOffset('esperDescOffsets', 0x0ffe40)
assertOffset('esperBonusDescs', 0x0ffeae)
assertOffset('blitzDescOffsets', 0x0fff9e)
assertOffset('swordTechDescOffsets', 0x0fffae)
assertOffset('battleAnimScriptData', 0x100000)
assertOffset('battleAnims', 0x107fb2)
assertOffset('battleDialogOffsets', 0x10d000)
assertOffset('battleAnimFrame16x16Tiles', 0x110141)
assertOffset('battleMessageOffsets', 0x11f7a0)
assertOffset('mogDanceBackgrounds', 0x11f9ab)
assertOffset('esperMenuOrder', 0x11f9b5)
assertOffset('mapStartEvents', 0x11fa00)
assertOffset('battleAnimGraphicsSets3bpp', 0x120000)
assertOffset('battleAnimPalettes', 0x126000)
assertOffset('itemTypeNames', 0x126f00)
assertOffset('monsterSprites', 0x127000)
assertOffset('monsterPalettes', 0x127820)
assertOffset('itemNames', 0x12b300)
assertOffset('WoBPalettes', 0x12ec00)
assertOffset('WoRPalettes', 0x12ed00)
assertOffset('blackjackPalette', 0x12ee00)
assertOffset('falconPalette', 0x12ef00)
assertOffset('items', 0x185000)
assertOffset('espers', 0x186e00)
assertOffset('spellDescBase', 0x18c9a0)
assertOffset('menuNames', 0x018cea0)
assertOffset('spellDescOffsets', 0x18cf80)
assertOffset('formationMPs', 0x1fb400)
assertOffset('itemColosseumInfos', 0x1fb600)
assertOffset('mapTilesetOffsets', mapTilesetOfsAddr)
assertOffset('characterPalettes', 0x268000)
assertOffset('mapNameOffsets', 0x268400)
assertOffset('mapAnimGraphicsLayer3Ofs', 0x26cda0)
assertOffset('mapAnimGraphicsLayer3', 0x26cdc0)
assertOffset('hpIncPerLevelUp', 0x26f4a0)
assertOffset('mpIncPerLevelUp', 0x26f502)
assertOffset('spellNames_0to53', 0x26f567)
assertOffset('esperAttackNames', 0x26fe8f)
assertOffset('mogDanceNames', 0x26ff9d)
assertOffset('monsterSpriteData', 0x297000)
assertOffset('menuImages', 0x2d0000)
assertOffset('menuWindowPalettes', 0x2d1c00)
assertOffset('characterMenuImages', 0x2d1d00)
assertOffset('itemDescBase', 0x2d6400)
assertOffset('loreDescBase', 0x2d77a0)
assertOffset('loreDescOffsets', 0x2d7a70)
assertOffset('itemDescOffsets', 0x2d7aa0)
assertOffset('characters', 0x2d7ca0)
--assertOffset('expForLevelUp', expForLevelUpAddr)
assertOffset('longEsperBonusDescBase', 0x2dfe00)
assertOffset('longEsperBonusDescOffsets', 0x2dffd0)
assertOffset('SerpentTrenchGfxDataCompressed', 0x2fb631)

assert.eq(ffi.sizeof(Game), 0x300000)

gameC = ffi.cast(ptrType(Game), rom)

game = setmetatable({}, {
	__index = gameC,
})

game.rom = rom
game.romvec = romvec
game.romsize = romsize

game.numEsperBonuses = numEsperBonuses
game.numEspers = numEspers
game.numMenuSpells = numMenuSpells
game.numMonsters = numMonsters
game.numItems = numItems
game.numRareItems = numRareItems
game.numLevels = numLevels
game.numCharacters = numCharacters
game.numCharacterSprites = numCharacterSprites
game.numCharacterPalettes = numCharacterPalettes
game.numMogDances = numMogDances
game.numSwordTechs = numSwordTechs
game.numBlitzes = numBlitzes
game.numLores = numLores
game.numMapNames = numMapNames
game.numBattleDialogs = numBattleDialogs
game.numBattleDialog2s = numBattleDialog2s
game.numBattleMessages = numBattleMessages
game.numFormations = numFormations
game.numFormationSizeOffsets = numFormationSizeOffsets
game.numPositionedText = numPositionedText
game.numInstrumentBRRs = numInstrumentBRRs
game.numSongs = numSongs
game.numSPCBlocks = numSPCBlocks
game.numSFXBRRs = numSFXBRRs
game.numMenuChars = numMenuChars

game.findu8 = findu8
game.gamezstr = gamezstr
game.compzstr = compzstr
game.gamestr = gamestr
game.compstr = compstr
game.getSpellName = getSpellName
game.getSpellDesc = getSpellDesc
game.getEsperName = getEsperName

game.countof = countof

timer('require ff6.decompress', function()
game.decompress = require 'ff6.decompress'
end)

game.itemForName = {}
for i=0,numItems-1 do
	local name = tostring(gameC.itemNames[i])
	--if i < 231 then name = name:sub(2) end
	game.itemForName[name] = i
end

game.spellForName = {}
for i=0,numItems-1 do
	local name = getSpellName(i)
	--if i < 54 then name = name:sub(2) end
	game.spellForName[name] = i
end

game.mapNames = StringList{
	name = 'map names',
	data = gameC.mapNameBase,
	offsets = gameC.mapNameOffsets,
	compressed = true,
}



game.dialog = StringList{
	name = 'dialog',
	data = gameC.dialogBase,
	offsets = gameC.dialogOffsets,
	compressed = true,
	extra = function(index, offset)
		if index >= gameC.dialogIndexForBankInc then
			return offset + 0x10000
		end
	end,
}

game.monsterDialog = StringList{
	name = 'monster dialog',
	data = gameC.monsterDialogBase,
	offsets = gameC.monsterDialogOffsets,
	addrBase = rom + 0x0f0000,
}

-- these are in-battle dialogs
game.battleDialog = StringList{
	name = 'battle dialog',
	data = gameC.battleDialogBase,
	offsets = gameC.battleDialogOffsets,
	addrBase = rom + 0x100000,
}

game.battleMessages = StringList{
	name = 'battle message',
	data = gameC.battleMessageBase,
	offsets = gameC.battleMessageOffsets,
	addrBase = rom + 0x110000,
}

game.positionedText = StringList{
	name = 'positioned text',
	data = gameC.positionedTextBase,
	offsets = gameC.positionedTextOffsets,
	addrBase = rom + 0x030000,
}


game.uint24_t = uint24_t
game.XY4b = XY4b
game.XY8sb = XY8sb
game.XY8b = XY8b
game.RGBA5551 = RGBA5551
game.Palette4 = Palette4
game.Palette8 = Palette8
game.Palette16 = Palette16
game.Palette16_8 = Palette16_8
game.EquipFlags = EquipFlags
game.Effect1 = Effect1
game.Effect2 = Effect2
game.Effect3 = Effect3
game.Effect4 = Effect4
game.Element = Element
game.Targeting = Targeting
game.Spell = Spell
game.SpellLearn = SpellLearn
game.SpellRef = SpellRef
game.SpellRef2 = SpellRef2
game.SpellRef4 = SpellRef4
game.Esper = Esper
game.EsperBonusDesc = EsperBonusDesc
game.EsperBonus = EsperBonus
game.EsperRef = EsperRef
game.FormationSize = FormationSize
game.Item = Item
game.ItemRef = ItemRef
game.ItemRef2 = ItemRef2
game.ItemRef4 = ItemRef4
game.ItemRef8 = ItemRef8
game.ItemColosseumInfo = ItemColosseumInfo
game.itemUseAbilityNames = itemUseAbilityNames
game.itemSpecialAbilityNames = itemSpecialAbilityNames
game.RareItemName = RareItemName
game.MonsterSprite = MonsterSprite
game.MonsterName = MonsterName
game.MonsterRef = MonsterRef
game.Monster = Monster
game.MonsterItem = MonsterItem
game.Formation = Formation
game.Formation2 = Formation2
game.BattleCharacters = BattleCharacters
game.MenuName = MenuName
game.MenuNameRef = MenuNameRef
game.MenuNameRef4 = MenuNameRef4
game.CharacterName = CharacterName
game.Character = Character
game.SwordTechName = SwordTechName
game.CharHiAndSize = CharHiAndSize
game.shopTypes = shopTypes
game.shopPriceTypes = shopPriceTypes
game.ShopInfo = ShopInfo
game.Shop = Shop
game.Map = Map
game.MapTileProps = MapTileProps
game.MapAnimProps = MapAnimProps
game.MapAnimPropsLayer3 = MapAnimPropsLayer3
game.MapPalAnim = MapPalAnim
game.NPC = NPC
game.Door = Door
game.BigDoor = BigDoor
game.TouchTrigger = TouchTrigger
game.WorldTileProps = WorldTileProps
game.BattleBgProps = BattleBgProps
game.Treasure = Treasure
game.BattleAnim = BattleAnim
game.BattleAnimEffect = BattleAnimEffect
game.BattleAnim16x16Tile = BattleAnim16x16Tile
game.BattleAnim8x8Tile = BattleAnim8x8Tile
game.terrainTypes = terrainTypes
game.encounterRateNames = encounterRateNames
game.WorldSectorRandomBattlesPerTerrain = WorldSectorRandomBattlesPerTerrain
game.WorldSectorRandomBattleEncounterRates = WorldSectorRandomBattleEncounterRates
game.Game = Game

game.CharacterSave = CharacterSave
game.CharacterSave16 = CharacterSave16
game.SaveSlot = SaveSlot
game.SRAM = SRAM

game.monsterSpecialAttackDescs = monsterSpecialAttackDescs

timer('require ff6.maps', function()
require 'ff6.maps'(game)
end)

-- do some initial loading ...
timer('require ff6.script', function()
require 'ff6.script'(game)
end)

-- setup functions for extracting audio
timer('require ff6.sound', function()
require 'ff6.sound'(game)
end)

-- another file for this or nah?
function game.getMenuCharImage(charIndex)
	if charIndex < 0 or charIndex >= numMenuChars then return end

	local Image = require 'image'
	local makePalette = require 'ff6.graphics'.makePalette
	local tileWidth = require 'ff6.graphics'.tileWidth
	local tileHeight = require 'ff6.graphics'.tileHeight
	local readTile = require 'ff6.graphics'.readTile

	local bpp = 4
	local tilesWide = 5
	local tilesHigh = 5

	local baseptr
	if charIndex < 16 then
		baseptr = rom + 0x2d0000 + game.characterMenuImageOffsets[charIndex]
	else
		baseptr = game.characterMenuImages + charIndex * (tilesWide * tilesHigh * 8 * bpp)
	end

	local im = Image(tileWidth*tilesWide, tileHeight*tilesHigh, 1, uint8_t):clear()
	local tileIndex = 0
	for ty=0,tilesHigh-1 do
		for tx=0,tilesWide-1 do
			local ptr = baseptr + game.characterMenuImageTileLayout[tileIndex] * 8 * bpp
			readTile(im, tx*tileWidth, ty*tileHeight, ptr, bpp)
			tileIndex = tileIndex + 1
		end
	end
	im.palette = makePalette(game, game.menuPortraitPalette + charIndex, 4, 16)
	return im
end

game.characterPaletteCache = {}
function game.getCharPal(i)
	if i < 0 or i >= game.countof(gameC.characterPalettes) then return end

	local entry = game.characterPaletteCache[i]
	if not entry then
		local makePalette = require 'ff6.graphics'.makePalette
		entry = makePalette(game, game.characterPalettes + i, 4, 16)
		game.characterPaletteCache[i] = entry
	end
	return entry
end

timer('require ff6.sprites', function()
require 'ff6.sprites'(game)
end)
--]]

--[[ 0xd1600
					-- Game Genie code:
rom[0xd1614] = 0x97	-- B5FF-8F79
rom[0xd1618] = 0xc1	-- AFFF-8479
rom[0xd1619] = 0x8f -- 6EFF-8459
					-- wait I used +0xC00000 ... didn't seem to work ... whats the correct offset for ROM GG codes?
local uint8_t_p = ffi.typeof'uint8_t*'
print(compzstr(ffi.cast(uint8_t_p, rom+0xd1600)))
--[=[
test = table{0x2a, 0x24, 0x25, 0x2a, 0x20, 0x61, 0x7f, 0x20, 0x85, 0x46, 0x67, 0x83, 0x87, 0x3e, 0x63, 0x86, 0x32, 0x20, 0x2d, 0x23,
	0x97,--0x92,	-- 14: " o"
	0x94, 			-- 15: "n "
	0x46, 			-- 16: "m"
	0x52, 			-- 17: "y"
	0xc1,--0xa1,	-- 18: " b"
	0x8f,--0xf2,	-- 19: "oo"
	0x4d,			-- 1a: "t"
	0x4c,			-- 1b: "s"
	0x5e			-- 1c: "!"
}:mapi(function(ch) return string.char(ch) end):concat()
print(#test)
for i=0,#test-1 do
	print(number.hex(i), ('%q'):format(compstr(ffi.cast(uint8_t_p, test)+i, 1)))
end
print()
--]=]
os.exit()
--]]

--[[ why are most event battles matching, but some not?
print'event battles'
for i=0,0xff do
	print(i,
		game.monsterEventBattles[i].s[0] == game.monsterEventBattles[i].s[1],
		game.formations[game.monsterEventBattles[i].s[0].formation]:getDesc(),
		game.formations[game.monsterEventBattles[i].s[1].formation]:getDesc()
	)
end
os.exit()
--]]

--[[ dump all compressed dialog:
do
	print('all dialog strings decompressed:')
	local ptr = game.dialogBase
	local pend = ptr + ffi.sizeof(game.dialogBase)
	for i=0,(pend-ptr)-1,32 do
		io.write(('%06x: '):format(
			i + ffi.offsetof(Game, 'dialogBase')
		))
		for j=0,31 do
			io.write(('%02x '):format(ptr[i+j]))
		end
		print((compstr(ptr + i, 32):gsub('[\r\n]', ' ')))
	end
	os.exit()
end
--]]
--[[
for i=0,#game.dialog-1 do
	local s = game.dialog[i]
	print(i, (s and s:gsub('[\r\n]', ' ')))
end
os.exit()
--]]

return game

end
