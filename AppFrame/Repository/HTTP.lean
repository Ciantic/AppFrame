module

public import AppFrame.Repository.Authorization
public import AppFrame.Repository.Queryable.HTTP
public import AppFrame.Repository.Insertable.HTTP
public import AppFrame.Repository.Patchable.HTTP
public import AppFrame.Repository.Mergeable.HTTP
public import AppFrame.Repository.Deleteable.HTTP

namespace AppFrame.Repository.HTTP

export AppFrame.Repository.Queryable.HTTP (queryRoute publicQueryRoute)
export AppFrame.Repository.Insertable.HTTP (insertRoute publicInsertRoute)
export AppFrame.Repository.Patchable.HTTP (patchRoute publicPatchRoute)
export AppFrame.Repository.Mergeable.HTTP (mergeRoute publicMergeRoute)
export AppFrame.Repository.Deleteable.HTTP (deleteRoute publicDeleteRoute)

end AppFrame.Repository.HTTP