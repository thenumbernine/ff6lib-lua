local ffi = require 'ffi'
local path = require 'ext.path'
local class = require 'ext.class'
local sdl = require 'sdl'
local sdlAssertNonNull = require 'sdl.assert'.nonnull
local ig = require 'imgui'


local intptr_t = ffi.typeof'intptr_t'


local OpenControl = class()
local SaveControl = class()

local hasLiteThread, LiteThread = pcall(require, 'thread.lite')
-- emscripten doesn't even implement SDL_ShowOpenFileDialog, probably because it requires multithreading and all browser multithreading is retarded, because just about all the browser programming platform is retarded.
-- so if we can't find thread then don't allow SDL file open/save
if not hasLiteThread then

	function OpenControl:save() end
	function OpenControl:check() end

	function SaveControl:save() end
	function SaveControl:check() end

else
	local Semaphore = require 'thread.semaphore'

	--[[
	args:
		name = menu name
	returns:
		function to call for showing the ig button and sdl popup
		function to call to fwd to callback with open name
	--]]
	function OpenControl:init(window)
		self.window = window
		-- how to let the app know when SDL tells the sub-lua-state when it wants to open a file ...
		-- such a mess just to avoid the lua panic bad callback errors
		self.sem = Semaphore()

		-- I had these as object-scope fields that only were allocated once i needed them
		-- but i kept getting panic errors upon save
		-- so here they are at global scope

		self.liteThread = LiteThread{
			init = function(thread)
				thread.lua[[
-- set required modules as globals
ffi = require 'ffi'
Semaphore = require 'thread.semaphore'
require 'sdl'	-- load SDL_DialogFileCallback
sdlAssertNonNull = require 'sdl.assert'.nonnull
]]
				thread.lua([[
local semOpenID = ffi.cast('void*', ...)
sem = Semaphore:wrap(semOpenID)
]], ffi.cast(intptr_t, self.sem.id+0))
				end,
				threadFuncTypeName = 'SDL_DialogFileCallback',
				code = [[
local userdata, filelist, filter = ...
xpcall(function()
	sdlAssertNonNull(filelist)	-- error
	if filelist[0] == nil then return end	-- no file picked

	-- set a global for the app to read
	_G.callbackFilename  = ffi.string(filelist[0])

	-- tell the app to open the ROM
	sem:post()

end, function(err)
	print(err..'\n'..debug.traceback())
end)
]],
		}
	end

	-- putting 'name' here instead of upon creation so imgui can keep pretending to be immediate-mode...
	function OpenControl:show(name)
		if not ig.igButton(name) then return end

		sdl.SDL_ShowOpenFileDialog(
			self.liteThread.funcptr,	-- callback
			nil,				-- userdata
			self.window,		-- window
			nil,				-- filters
			0,					-- nfilters
			path:cwd().path,	-- default_location
			0					-- allow_many
		)
	end
	function OpenControl:check(callback)
		if not self.sem:trywait() then return end
		local fn = self.liteThread.lua.global.callbackFilename
		callback(fn)
	end


	function SaveControl:init(window)
		self.window = window

		self.sem = Semaphore()

		-- do callbacks in a separate state to stop panic bad callbacks
		self.liteThread = LiteThread{
			init = function(thread)
				thread.lua[[
-- set required modules as globals
ffi = require 'ffi'
Semaphore = require 'thread.semaphore'
require 'sdl'	-- load SDL_DialogFileCallback
sdlAssertNonNull = require 'sdl.assert'.nonnull
]]
				thread.lua([[
local semOpenID = ffi.cast('void*', ...)
sem = Semaphore:wrap(semOpenID)
]], ffi.cast(intptr_t, self.sem.id+0))
				end,
				threadFuncTypeName = 'SDL_DialogFileCallback',
				code = [[
local userdata, filelist, filter = ...
xpcall(function()
	sdlAssertNonNull(filelist)	-- error
	if filelist[0] == nil then return end	-- no file picked
	local fn = ffi.string(filelist[0])

	_G.callbackFilename = ffi.string(filelist[0])
	sem:post()

end, function(err)
	print(err..'\n'..debug.traceback())
end)
]],
		}

		-- now we can use liteThread.funcptr
		-- be sure to set liteThread's _G.app

		function SaveControl:show(name)
			if not ig.igButton(name) then return end

			sdl.SDL_ShowSaveFileDialog(
				--_G.sdlSaveFileDialogClosure,	-- callback
				self.liteThread.funcptr,
				nil,							-- userdata
				self.window,					-- window
				nil,							-- filters
				0,								-- nfilters
				path:cwd().path					-- default_location
			)
		end
		function SaveControl:check(callback)
			if not self.sem:trywait() then return end
			local fn = self.liteThread.lua.global.callbackFilename
			callback(fn)
		end
	end
end

return {
	OpenControl = OpenControl,
	SaveControl = SaveControl,
}
