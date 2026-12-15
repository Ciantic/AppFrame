module

public import AppFrame.Repository.Authorization
public import AppFrame.Repository.Queryable.Api
public import AppFrame.Repository.Insertable.Api
public import AppFrame.Repository.Patchable.Api
public import AppFrame.Repository.Mergeable.Api
public import AppFrame.Repository.Deleteable.Api

namespace AppFrame.Repository.Api

export AppFrame.Repository.Queryable.Api (queryRoute publicQueryRoute)
export AppFrame.Repository.Insertable.Api (insertRoute publicInsertRoute)
export AppFrame.Repository.Patchable.Api (patchRoute publicPatchRoute)
export AppFrame.Repository.Mergeable.Api (mergeRoute publicMergeRoute)
export AppFrame.Repository.Deleteable.Api (deleteRoute publicDeleteRoute)

end AppFrame.Repository.Api
